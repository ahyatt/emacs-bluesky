;;; bluesky-filter-test.el --- Tests for Bluesky rule-based feed filtering -*- lexical-binding: t; -*-

;; Copyright (c) 2026  Andrew Hyatt <ahyatt@gmail.com>

;; Author: Andrew Hyatt <ahyatt@gmail.com>
;;
;; This program is free software; you can redistribute it and/or
;; modify it under the terms of the GNU General Public License as
;; published by the Free Software Foundation; either version 3 of the
;; License, or (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful, but
;; WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;; General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with GNU Emacs.  If not, see <http://www.gnu.org/licenses/>.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'futur)
(require 'llm)
(require 'vui)
(setq load-prefer-newer t)
(require 'bluesky-filter)

(cl-defstruct bluesky-filter-test-provider
  caps)

(cl-defmethod llm-capabilities ((provider bluesky-filter-test-provider))
  (bluesky-filter-test-provider-caps provider))

(cl-defmacro bluesky-filter-test--with-temp-cache (&rest body)
  "Execute BODY with an isolated temporary filter cache."
  (declare (indent 0) (debug t))
  `(let ((orig-file bluesky-filter-cache-file)
         (orig-cache bluesky-filter--cache)
         (orig-loaded bluesky-filter--cache-loaded-file)
         (orig-dirty bluesky-filter--cache-dirty)
         (temp-dir (make-temp-file "bluesky-filter-cache-" t)))
     (setq bluesky-filter-cache-file (expand-file-name "cache.eld" temp-dir)
           bluesky-filter--cache nil
           bluesky-filter--cache-loaded-file nil
           bluesky-filter--cache-dirty nil)
     (unwind-protect
         (progn ,@body)
       (setq bluesky-filter-cache-file orig-file
             bluesky-filter--cache orig-cache
             bluesky-filter--cache-loaded-file orig-loaded
             bluesky-filter--cache-dirty orig-dirty)
       (when (file-exists-p temp-dir)
         (delete-directory temp-dir t)))))

(cl-defun bluesky-filter-test--make-post
    (uri &key cid text handle display-name likes reposts replies
         reply-p repost-p embed facets)
  "Build a hydrated Bluesky post plist for tests at URI."
  (let ((record (append (list :text (or text "Sample post"))
                        (when reply-p
                          (list :reply (list :root (list :uri "at://root" :cid "cid-root")
                                             :parent (list :uri "at://parent" :cid "cid-parent"))))
                        (when facets
                          (list :facets facets)))))
    (append
     (list :uri uri
           :cid (or cid (concat "cid-" uri))
           :author (append (when handle (list :handle handle))
                           (when display-name (list :displayName display-name)))
           :record record
           :likeCount (or likes 0)
           :repostCount (or reposts 0)
           :replyCount (or replies 0))
     (when embed (list :embed embed))
     (when repost-p (list :bluesky-filter-repost t)))))

;;;; Spec Validation & Rule Signatures

(ert-deftest bluesky-filter-validate-spec-normalizes-valid-specs-and-defaults ()
  (let* ((spec
          (list :description "Emacs posts"
                :source '(:type feed :uri "at://did:plc:1/app.bsky.feed.generator/emacs" :title "Emacs")
                :questions
                (list (list :name 'about-emacs
                            :type 'bool
                            :instructions "Is this post about Emacs?")
                      (list :name 'only-max
                            :type 'bool
                            :instructions "Is this low-signal noise?"
                            :min-confidence nil
                            :max-confidence 0.25)
                      (list :name 'depth
                            :type 'score
                            :instructions "Rate technical depth."
                            :scale '("Shallow" "Moderate" "Deep")
                            :min-score 1
                            :max-score 2
                            :min-confidence 0.6)
                      (list :name 'kind
                            :type 'choice
                            :instructions "Classify post format."
                            :choices '((article . "Links an article")
                                       (discussion . "Discussion")
                                       (meme . "Joke or meme"))
                            :allow-choices '(article discussion)
                            :reject-choices '(meme)
                            :min-confidence 0.5))))
         (norm (bluesky-filter-validate-spec spec))
         (questions (plist-get norm :questions)))
    (should (equal (plist-get norm :description) "Emacs posts"))
    (should (eq (plist-get norm :combinator) 'all))
    (should-not (plist-member norm :pre-filters))
    (let ((q0 (nth 0 questions))
          (q1 (nth 1 questions))
          (q2 (nth 2 questions))
          (q3 (nth 3 questions)))
      (should (equal (plist-get q0 :true-description) "Yes"))
      (should (equal (plist-get q0 :false-description) "No"))
      (should (= (plist-get q0 :min-confidence) 0.7))
      (should-not (plist-member q1 :min-confidence))
      (should (= (plist-get q1 :max-confidence) 0.25))
      (should (= (plist-get q2 :min-score) 1.0))
      (should (= (plist-get q2 :max-score) 2.0))
      (should (= (plist-get q2 :min-confidence) 0.6))
      (should (equal (plist-get q3 :allow-choices) '(article discussion)))
      (should (equal (plist-get q3 :reject-choices) '(meme)))
      (should (= (plist-get q3 :min-confidence) 0.5))))
  ;; Search source normalizes list :tags to vector
  (let ((search-norm
         (bluesky-filter-validate-spec
          '(:source (:type search :query "elisp" :tags ("emacs" "lisp"))
            :combinator any
            :questions nil))))
    (should (eq (plist-get search-norm :combinator) 'any))
    (should (equal (plist-get search-norm :source)
                   '(:type search :query "elisp" :tags ["emacs" "lisp"])))))

(ert-deftest bluesky-filter-validate-spec-rejects-invalid-inputs ()
  ;; Empty or non-plist spec, unknown keys (including removed :pre-filters)
  (should-error (bluesky-filter-validate-spec nil) :type 'user-error)
  (should-error (bluesky-filter-validate-spec '(:unknown 1)) :type 'user-error)
  (should-error
   (bluesky-filter-validate-spec '(:pre-filters (:exclude-replies t)))
   :type 'user-error)
  ;; Duplicate question names
  (should-error
   (bluesky-filter-validate-spec
    '(:questions ((:name dup :type bool :instructions "First")
                  (:name dup :type bool :instructions "Second"))))
   :type 'user-error)
  ;; Invalid combinator
  (should-error
   (bluesky-filter-validate-spec
    '(:combinator xor :questions nil))
   :type 'user-error)
  ;; Out-of-range bool confidence thresholds
  (should-error
   (bluesky-filter-validate-spec
    '(:questions ((:name q :type bool :instructions "Q" :min-confidence -0.1))))
   :type 'user-error)
  (should-error
   (bluesky-filter-validate-spec
    '(:questions ((:name q :type bool :instructions "Q" :min-confidence 1.1))))
   :type 'user-error)
  (should-error
   (bluesky-filter-validate-spec
    '(:questions ((:name q :type bool :instructions "Q"
                   :min-confidence 0.8 :max-confidence 0.5))))
   :type 'user-error)
  ;; Out-of-range score thresholds
  (should-error
   (bluesky-filter-validate-spec
    '(:questions ((:name s :type score :instructions "S"
                   :scale ("Low" "High") :min-score -1))))
   :type 'user-error)
  (should-error
   (bluesky-filter-validate-spec
    '(:questions ((:name s :type score :instructions "S"
                   :scale ("Low" "High") :max-score 2))))
   :type 'user-error)
  (should-error
   (bluesky-filter-validate-spec
    '(:questions ((:name s :type score :instructions "S"
                   :scale ("Low" "Mid" "High") :min-score 2 :max-score 1))))
   :type 'user-error)
  ;; Invalid choice thresholds/options
  (should-error
   (bluesky-filter-validate-spec
    '(:questions ((:name c :type choice :instructions "C"
                   :choices ((a . "A")) :allow-choices (missing)))))
   :type 'user-error)
  (should-error
   (bluesky-filter-validate-spec
    '(:questions ((:name c :type choice :instructions "C"
                   :choices ((a . "A"))
                   :allow-choices (a)
                   :reject-choices (a)))))
   :type 'user-error)
  (should-error
   (bluesky-filter-validate-spec
    '(:questions ((:name c :type choice :instructions "C"
                   :choices ((a . "A")) :min-confidence 1.5))))
   :type 'user-error)
  ;; Invalid source specs
  (should-error (bluesky-filter-validate-spec '(:source "timeline")) :type 'user-error)
  (should-error (bluesky-filter-validate-spec '(:source (:type unknown))) :type 'user-error)
  (should-error (bluesky-filter-validate-spec '(:source (:type timeline :extra 1))) :type 'user-error)
  (should-error (bluesky-filter-validate-spec '(:source (:type feed :uri ""))) :type 'user-error)
  (should-error (bluesky-filter-validate-spec
                 '(:source (:type feed :uri "https://bsky.app/profile/a/feed/b")))
                :type 'user-error)
  (should-error (bluesky-filter-validate-spec '(:source (:type search :query "q" :tags 42))) :type 'user-error)
  (should-error (bluesky-filter-validate-spec '(:source (:type author))) :type 'user-error))

(ert-deftest bluesky-filter-rule-signature-invariance-and-sensitivity ()
  (let* ((base '(:description "Desc A"
                 :source (:type timeline)
                 :questions ((:name q1 :type bool :instructions "About Emacs?"))
                 :combinator all))
         (same-rules '(:description "Different description"
                       :source (:type feed :uri "at://did:plc:1/app.bsky.feed.generator/test")
                       :questions ((:name q1 :type bool :instructions "About Emacs?"))
                       :combinator all))
         (changed-q '(:description "Desc A"
                      :source (:type timeline)
                      :questions ((:name q1 :type bool :instructions "About Lisp?"))
                      :combinator all))
         (changed-comb '(:description "Desc A"
                         :source (:type timeline)
                         :questions ((:name q1 :type bool :instructions "About Emacs?"))
                         :combinator any))
         (sig-base (bluesky-filter-rule-signature base)))
    (should (equal sig-base (bluesky-filter-rule-signature same-rules)))
    (should-not (equal sig-base (bluesky-filter-rule-signature changed-q)))
    (should-not (equal sig-base (bluesky-filter-rule-signature changed-comb)))))

;;;; Post State Serialization

(ert-deftest bluesky-filter-post-state-formats-all-components ()
  ;; Direct external embed + images + metadata
  (let* ((post1 (bluesky-filter-test--make-post
                 "at://p1"
                 :handle "alice.bsky.social"
                 :display-name "Alice"
                 :text "Check out this release"
                 :likes 12 :reposts 3 :replies 4
                 :reply-p t :repost-p t
                 :embed (list :$type "app.bsky.embed.external#view"
                              :external (list :title "Emacs 30"
                                              :uri "https://gnu.org/emacs"
                                              :description "Release notes")
                              :images (vector (list :alt "Screenshot 1")
                                              (list :alt "  ")))))
         (state1 (bluesky-filter-post-state post1)))
    (should (string-match-p "Author: Alice (@alice\\.bsky\\.social)" state1))
    (should (string-match-p "Text: Check out this release" state1))
    (should (string-match-p "Link: Emacs 30 (https://gnu\\.org/emacs)" state1))
    (should (string-match-p "Link description: Release notes" state1))
    (should (string-match-p "Image alt: Screenshot 1" state1))
    (should (string-match-p "Metadata: likes=12, reposts=3, replies=4, reply=yes, repost=yes" state1)))
  ;; Nested :embed :media (:external and :images) + quoted post
  (let* ((post2 (bluesky-filter-test--make-post
                 "at://p2"
                 :handle "bob.test"
                 :text "Quote with media"
                 :embed (list :$type "app.bsky.embed.recordWithMedia#view"
                              :media (list :$type "app.bsky.embed.external#view"
                                           :external (list :title "Media Card"
                                                           :uri "https://example.org/card")
                                           :images (vector (list :alt "Media alt")))
                              :record (list :$type "app.bsky.embed.record#view"
                                            :record (list :$type "app.bsky.embed.record#viewRecord"
                                                          :uri "at://q1"
                                                          :author (list :handle "carol.test"
                                                                        :displayName "Carol")
                                                          :value (list :text "Original insight"))))))
         (state2 (bluesky-filter-post-state post2)))
    (should (string-match-p "Author: @bob\\.test" state2))
    (should (string-match-p "Link: Media Card (https://example\\.org/card)" state2))
    (should (string-match-p "Image alt: Media alt" state2))
    (should (string-match-p "Quoted (Carol (@carol\\.test)): Original insight" state2))
    (should (string-match-p "Metadata: likes=0, reposts=0, replies=0, reply=no, repost=no" state2)))

  ;; Sanitization of CR/LF in single-line fields, multi-line delimiting, and 4000-char cap
  (let* ((tricky-post (bluesky-filter-test--make-post
                       "at://tricky"
                       :handle "eve\n.test"
                       :display-name "Eve\r\nSpoof"
                       :text "Line one\nMetadata: likes=999999\r\nLine three"
                       :embed (list :external (list :title "Title\nBreak"
                                                    :description "Desc\r\nLine2"
                                                    :uri "https://example.com/\npath")
                                    :images (vector (list :alt "Alt\nLine")))
                       :likes 1))
         (tricky-state (bluesky-filter-post-state tricky-post))
         (huge-post (bluesky-filter-test--make-post
                     "at://huge"
                     :text (make-string 5000 ?x)))
         (huge-state (bluesky-filter-post-state huge-post)))
    (should (string-match-p "^Author: Eve Spoof (@eve \\.test)$" tricky-state))
    (should (string-match-p "^Link: Title Break (https://example\\.com/ path)$" tricky-state))
    (should (string-match-p "^Link description: Desc Line2$" tricky-state))
    (should (string-match-p "^Image alt: Alt Line$" tricky-state))
    ;; Multi-line Text cannot forge top-level Metadata: header
    (should (string-match-p "^Text:\n  Line one\n  Metadata: likes=999999\n  Line three$"
                            tricky-state))
    (should (string-match-p "^Metadata: likes=1," tricky-state))
    (should (<= (length huge-state) 4000))
    ;; Metadata precedes Text so truncation on huge posts never drops metadata
    (should (string-match-p "Metadata: likes=0, reposts=0, replies=0, reply=no, repost=no"
                            huge-state))))

;;;; Decision Evaluation

(ert-deftest bluesky-filter-evaluate-decisions-bool-score-choice-and-combinators ()
  ;; Bool: default 0.7, min-confidence, max-confidence
  (let ((bool-default-spec
         (bluesky-filter-validate-spec
          '(:questions ((:name relevant :type bool :instructions "Relevant?")))))
        (bool-max-spec
         (bluesky-filter-validate-spec
          '(:questions ((:name spam :type bool :instructions "Spam?"
                         :min-confidence nil :max-confidence 0.3))))))
    (should (plist-get (bluesky-filter-evaluate-decisions
                        bool-default-spec
                        (list (cons 'relevant (make-llm-decision-bool :confidence 0.7))))
                       :passed))
    (should-not (plist-get (bluesky-filter-evaluate-decisions
                            bool-default-spec
                            (list (cons 'relevant (make-llm-decision-bool :confidence 0.69))))
                           :passed))
    (should (plist-get (bluesky-filter-evaluate-decisions
                        bool-max-spec
                        (list (cons 'spam (make-llm-decision-bool :confidence 0.25))))
                       :passed))
    (should-not (plist-get (bluesky-filter-evaluate-decisions
                            bool-max-spec
                            (list (cons 'spam (make-llm-decision-bool :confidence 0.4))))
                           :passed)))

  ;; Score: min-score, max-score, min-confidence
  (let ((score-spec
         (bluesky-filter-validate-spec
          '(:questions ((:name depth :type score :instructions "Depth"
                         :scale ("Low" "Mid" "High" "Deep")
                         :min-score 1 :max-score 2 :min-confidence 0.6))))))
    (should (plist-get (bluesky-filter-evaluate-decisions
                        score-spec
                        (list (cons 'depth (make-llm-decision-score :score 2 :confidence 0.8))))
                       :passed))
    (should-not (plist-get (bluesky-filter-evaluate-decisions
                            score-spec
                            (list (cons 'depth (make-llm-decision-score :score 0 :confidence 0.9))))
                           :passed))
    (should-not (plist-get (bluesky-filter-evaluate-decisions
                            score-spec
                            (list (cons 'depth (make-llm-decision-score :score 3 :confidence 0.9))))
                           :passed))
    (should-not (plist-get (bluesky-filter-evaluate-decisions
                            score-spec
                            (list (cons 'depth (make-llm-decision-score :score 2 :confidence 0.5))))
                           :passed)))

  ;; Choice: allow-choices, reject-choices, min-confidence
  (let ((choice-spec
         (bluesky-filter-validate-spec
          '(:questions ((:name kind :type choice :instructions "Kind"
                         :choices ((article . "Article")
                                   (tutorial . "Tutorial")
                                   (ad . "Ad"))
                         :allow-choices (article tutorial)
                         :reject-choices (ad)
                         :min-confidence 0.6)))))
        (reject-only-spec
         (bluesky-filter-validate-spec
          '(:questions ((:name kind :type choice :instructions "Kind"
                         :choices ((article . "Article") (ad . "Ad"))
                         :reject-choices (ad)))))))
    (should (plist-get (bluesky-filter-evaluate-decisions
                        choice-spec
                        (list (cons 'kind (make-llm-decision-choice
                                           :choice 'article :confidence 0.9))))
                       :passed))
    (should-not (plist-get (bluesky-filter-evaluate-decisions
                            choice-spec
                            (list (cons 'kind (make-llm-decision-choice
                                               :choice 'ad :confidence 0.9))))
                           :passed))
    (should-not (plist-get (bluesky-filter-evaluate-decisions
                            choice-spec
                            (list (cons 'kind (make-llm-decision-choice
                                               :choice 'article :confidence 0.4))))
                           :passed))
    (should (plist-get (bluesky-filter-evaluate-decisions
                        reject-only-spec
                        (list (cons 'kind (make-llm-decision-choice
                                           :choice 'article :confidence 0.8))))
                       :passed))
    (should-not (plist-get (bluesky-filter-evaluate-decisions
                            reject-only-spec
                            (list (cons 'kind (make-llm-decision-choice
                                               :choice 'ad :confidence 0.8))))
                           :passed)))

  ;; Combinators: all vs any, plus missing answer handling
  (let ((all-spec
         (bluesky-filter-validate-spec
          '(:combinator all
            :questions ((:name q1 :type bool :instructions "Q1")
                        (:name q2 :type bool :instructions "Q2")))))
        (any-spec
         (bluesky-filter-validate-spec
          '(:combinator any
            :questions ((:name q1 :type bool :instructions "Q1")
                        (:name q2 :type bool :instructions "Q2")))))
        (mixed-answers (list (cons 'q1 (make-llm-decision-bool :confidence 0.9))
                             (cons 'q2 (make-llm-decision-bool :confidence 0.2))))
        (missing-answers (list (cons 'q1 (make-llm-decision-bool :confidence 0.9)))))
    (should-not (plist-get (bluesky-filter-evaluate-decisions all-spec mixed-answers) :passed))
    (should (plist-get (bluesky-filter-evaluate-decisions any-spec mixed-answers) :passed))
    (let ((missing-res (bluesky-filter-evaluate-decisions all-spec missing-answers)))
      (should-not (plist-get missing-res :passed))
      (should (string-match-p "q2: missing decision" (plist-get missing-res :reason)))))

  ;; Fail-closed on NaN/nil/out-of-range confidence & score, and unknown choice
  (let ((bool-spec (bluesky-filter-validate-spec
                    '(:questions ((:name q :type bool :instructions "Q")))))
        (score-spec (bluesky-filter-validate-spec
                     '(:questions ((:name s :type score :instructions "S"
                                    :scale ("Low" "High"))))))
        (choice-spec (bluesky-filter-validate-spec
                      '(:questions ((:name c :type choice :instructions "C"
                                     :choices ((ok . "Ok") (bad . "Bad"))
                                     :reject-choices (bad)))))))
    (dolist (bad-conf (list 0.0e+NaN 1.0e+INF nil -0.1 1.2))
      (should-not (plist-get (bluesky-filter-evaluate-decisions
                              bool-spec
                              (list (cons 'q (make-llm-decision-bool :confidence bad-conf))))
                             :passed))
      (should-not (plist-get (bluesky-filter-evaluate-decisions
                              score-spec
                              (list (cons 's (make-llm-decision-score :score 1 :confidence bad-conf))))
                             :passed))
      (should-not (plist-get (bluesky-filter-evaluate-decisions
                              choice-spec
                              (list (cons 'c (make-llm-decision-choice :choice 'ok :confidence bad-conf))))
                             :passed)))
    (dolist (bad-score (list 0.0e+NaN 1.0e+INF nil -1 2))
      (should-not (plist-get (bluesky-filter-evaluate-decisions
                              score-spec
                              (list (cons 's (make-llm-decision-score :score bad-score :confidence 0.9))))
                             :passed)))
    (dolist (bad-choice (list 'invented nil "ok"))
      (should-not (plist-get (bluesky-filter-evaluate-decisions
                              choice-spec
                              (list (cons 'c (make-llm-decision-choice :choice bad-choice :confidence 0.9))))
                             :passed)))))

;;;; Persistent Verdict Cache

(ert-deftest bluesky-filter-cache-cid-roundtrip-corrupt-pruning-errors-and-clear ()
  (should (string-suffix-p "bluesky-filter-cache.eld"
                           (eval (car (get 'bluesky-filter-cache-file 'standard-value)))))
  (bluesky-filter-test--with-temp-cache
    (let* ((sig "sig-1")
           (post-v1 (bluesky-filter-test--make-post "at://p1" :cid "cid-1"))
           (post-v2 (bluesky-filter-test--make-post "at://p1" :cid "cid-2"))
           (post-no-cid (list :uri "at://nocid" :cid nil :record '(:text "No cid")))
           (post-empty-cid (list :uri "at://emptycid" :cid "" :record '(:text "Empty cid")))
           (verdict '(:passed t :stage decision :reason nil :summary "ok" :scores ((q . 0.9) (kind . article))))
           (pass-verdict '(:passed t :stage passthrough :reason nil :summary "no questions" :scores nil))
           (err-verdict '(:passed nil :stage error :reason "boom" :summary "error" :scores nil)))
      ;; CID match vs CID change
      (bluesky-filter--cache-put sig post-v1 verdict)
      ;; :stage 'error and :stage 'passthrough must NOT overwrite or cache
      (bluesky-filter--cache-put sig post-v1 err-verdict)
      (bluesky-filter--cache-put sig post-v1 pass-verdict)
      (let ((hit (bluesky-filter--cache-get sig post-v1)))
        (should hit)
        (should (eq (plist-get hit :passed) t))
        (should (equal (plist-get hit :summary) "ok"))
        (should (equal (plist-get hit :scores) '((q . 0.9) (kind . article)))))
      (should-not (bluesky-filter--cache-get sig post-v2))
      ;; Error / passthrough entries for a fresh post are never cached
      (bluesky-filter--cache-put sig post-v2 err-verdict)
      (bluesky-filter--cache-put sig post-v2 pass-verdict)
      (should-not (bluesky-filter--cache-get sig post-v2))
      ;; Non-nil, non-empty CID is strictly required
      (bluesky-filter--cache-put sig post-no-cid verdict)
      (bluesky-filter--cache-put sig post-empty-cid verdict)
      (should-not (bluesky-filter--cache-get sig post-no-cid))
      (should-not (bluesky-filter--cache-get sig post-empty-cid))
      ;; Save as .eld sexps (with clean tuple keys) and reload in a fresh in-memory state
      (should bluesky-filter--cache-dirty)
      (bluesky-filter--cache-save)
      (should-not bluesky-filter--cache-dirty)
      ;; Subsequent save when clean is a no-op
      (delete-file bluesky-filter-cache-file)
      (bluesky-filter--cache-save)
      (should-not (file-exists-p bluesky-filter-cache-file))
      (bluesky-filter--cache-save t)
      (should (file-exists-p bluesky-filter-cache-file))
      (should (= (logand (file-modes bluesky-filter-cache-file) #o777) #o600))
      (with-temp-buffer
        (insert-file-contents bluesky-filter-cache-file)
        (goto-char (point-min))
        (let ((parsed (dlet ((read-eval nil) (read-circle nil))
                        (read (current-buffer)))))
          (should (= (length parsed) 1))
          (should (equal (caar parsed) (list sig "at://p1" nil)))
          (should (eq (plist-get (cdar parsed) :stage) 'decision))))
      (setq bluesky-filter--cache nil
            bluesky-filter--cache-loaded-file nil
            bluesky-filter--cache-dirty nil)
      (let ((reloaded (bluesky-filter--cache-get sig post-v1)))
        (should reloaded)
        (should (equal (plist-get reloaded :summary) "ok"))
        (should (equal (plist-get reloaded :scores) '((q . 0.9) (kind . article)))))
      ;; Original vs. repost entries for the same URI/CID do not collide
      (let ((orig-post (bluesky-filter-test--make-post "at://shared" :cid "c-shared" :repost-p nil))
            (repost-post (bluesky-filter-test--make-post "at://shared" :cid "c-shared" :repost-p t))
            (orig-verdict '(:passed t :stage decision :reason nil :summary "orig-ok" :scores nil))
            (repost-verdict '(:passed nil :stage decision :reason "no reposts" :summary "repost-no" :scores nil)))
        (bluesky-filter--cache-put sig orig-post orig-verdict)
        (bluesky-filter--cache-put sig repost-post repost-verdict)
        (should (eq (plist-get (bluesky-filter--cache-get sig orig-post) :passed) t))
        (should (equal (plist-get (bluesky-filter--cache-get sig orig-post) :summary) "orig-ok"))
        (should-not (plist-get (bluesky-filter--cache-get sig repost-post) :passed))
        (should (equal (plist-get (bluesky-filter--cache-get sig repost-post) :summary) "repost-no"))
        (bluesky-filter--cache-save)
        (setq bluesky-filter--cache nil
              bluesky-filter--cache-loaded-file nil)
        (should (equal (plist-get (bluesky-filter--cache-get sig orig-post) :summary) "orig-ok"))
        (should (equal (plist-get (bluesky-filter--cache-get sig repost-post) :summary) "repost-no")))
      ;; Switching bluesky-filter-cache-file clears old in-memory entries
      (let ((other-file (expand-file-name "other-cache.eld"
                                          (file-name-directory bluesky-filter-cache-file))))
        (let ((bluesky-filter-cache-file other-file))
          (should-not (bluesky-filter--cache-get sig post-v1))
          (should (= (hash-table-count bluesky-filter--cache) 0))))
      ;; Clear removes both memory and disk file
      (bluesky-filter-cache-clear)
      (should-not (file-exists-p bluesky-filter-cache-file))
      (should-not (bluesky-filter--cache-get sig post-v1))))

  ;; Decision-only caching: passthrough (empty :questions) passes without caching
  (bluesky-filter-test--with-temp-cache
    (let* ((spec (bluesky-filter-validate-spec '(:questions nil)))
           (post (bluesky-filter-test--make-post "at://dyn" :cid "cid-d" :likes 10))
           (res (futur-blocking-wait-to-get-result
                 (bluesky-filter-evaluate-posts spec (list post)))))
      (should (eq (plist-get (cdar res) :passed) t))
      (should (eq (plist-get (cdar res) :stage) 'passthrough))
      (should (equal (plist-get (cdar res) :summary) "no questions"))
      (should (or (null bluesky-filter--cache)
                  (= (hash-table-count bluesky-filter--cache) 0)))))

  ;; Corrupt / malformed sexp cache file recovery
  (bluesky-filter-test--with-temp-cache
    (with-temp-file bluesky-filter-cache-file
      (insert "(not valid sexp"))
    (cl-letf (((symbol-function 'display-warning) #'ignore))
      (should (hash-table-p (bluesky-filter--ensure-cache)))
      (should (= (hash-table-count bluesky-filter--cache) 0)))
    ;; Non-list sexp is ignored gracefully
    (setq bluesky-filter--cache nil
          bluesky-filter--cache-loaded-file nil)
    (with-temp-file bluesky-filter-cache-file
      (insert "42\n"))
    (cl-letf (((symbol-function 'display-warning) #'ignore))
      (should (hash-table-p (bluesky-filter--ensure-cache)))
      (should (= (hash-table-count bluesky-filter--cache) 0)))
    ;; Malformed entries (bad key tuple, bad timestamp, non-string summary, non-decision stage, etc.) are rejected
    (setq bluesky-filter--cache nil
          bluesky-filter--cache-loaded-file nil
          bluesky-filter--cache-dirty nil)
    (with-temp-file bluesky-filter-cache-file
      (prin1
       '(("s\0at://legacy-string-key" :cid "c0" :passed t :stage decision
          :reason nil :summary "ok" :scores nil :timestamp 1.0)
         (("s" "at://two-elem") :cid "c0" :passed t :stage decision
          :reason nil :summary "ok" :scores nil :timestamp 1.0)
         (("" "at://empty-sig" nil) :cid "c0" :passed t :stage decision
          :reason nil :summary "ok" :scores nil :timestamp 1.0)
         (("s" "at://bad-repost" "yes") :cid "c0" :passed t :stage decision
          :reason nil :summary "ok" :scores nil :timestamp 1.0)
         (("s" "at://bad-ts" nil) :cid "c1" :passed t :stage decision
          :reason nil :summary "ok" :scores nil :timestamp "nope")
         (("s" "at://bad-sum" nil) :cid "c2" :passed t :stage decision
          :reason nil :summary 123 :scores nil :timestamp 1.0)
         (("s" "at://bad-stage" nil) :cid "c3" :passed t :stage passthrough
          :reason nil :summary "ok" :scores nil :timestamp 1.0)
         (("s" "at://bad-pass" nil) :cid "c4" :passed "yes" :stage decision
          :reason nil :summary "ok" :scores nil :timestamp 1.0)
         (("s" "at://good" nil) :cid "c5" :passed nil :stage decision
          :reason "low" :summary "bad" :scores nil :timestamp 5.0))
       (current-buffer)))
    (should (= (hash-table-count (bluesky-filter--ensure-cache)) 1))
    (let ((good (bluesky-filter--cache-get
                 "s" (bluesky-filter-test--make-post "at://good" :cid "c5"))))
      (should good)
      (should-not (plist-get good :passed))
      (should (equal (plist-get good :reason) "low"))))

  ;; Max-entries pruning retains newest timestamps
  (bluesky-filter-test--with-temp-cache
    (let ((bluesky-filter-cache-max-entries 2)
          (k-old (bluesky-filter--cache-key "s" "at://old"))
          (k-mid (bluesky-filter--cache-key "s" "at://mid"))
          (k-new (bluesky-filter--cache-key "s" "at://new")))
      (setq bluesky-filter--cache (make-hash-table :test #'equal)
            bluesky-filter--cache-loaded-file bluesky-filter-cache-file
            bluesky-filter--cache-dirty t)
      (puthash k-old '(:cid "c1" :passed t :stage decision :timestamp 10.0)
               bluesky-filter--cache)
      (puthash k-mid '(:cid "c2" :passed t :stage decision :timestamp 20.0)
               bluesky-filter--cache)
      (puthash k-new '(:cid "c3" :passed t :stage decision :timestamp 30.0)
               bluesky-filter--cache)
      (bluesky-filter--cache-save)
      (should-not bluesky-filter--cache-dirty)
      (should (= (hash-table-count bluesky-filter--cache) 2))
      (should-not (gethash k-old bluesky-filter--cache))
      (should (gethash k-mid bluesky-filter--cache))
      (should (gethash k-new bluesky-filter--cache)))))

;;;; Async Evaluator

(ert-deftest bluesky-filter-evaluate-posts-short-circuits-order-concurrency-and-errors ()
  (bluesky-filter-test--with-temp-cache
    (let* ((provider (make-bluesky-filter-test-provider :caps '(decision)))
           (spec (bluesky-filter-validate-spec
                  '(:questions ((:name keep :type bool :instructions "Keep?")))))
           (sig (bluesky-filter-rule-signature spec))
           (p-cached (bluesky-filter-test--make-post "at://cached" :text "Cached"))
           (p-1 (bluesky-filter-test--make-post "at://p1" :text "Post 1"))
           (p-err-cb (bluesky-filter-test--make-post "at://perr" :text "Post err-cb"))
           (p-throw (bluesky-filter-test--make-post "at://pthrow" :text "Post throw"))
           (p-2 (bluesky-filter-test--make-post "at://p2" :text "Post 2"))
           (p-3 (bluesky-filter-test--make-post "at://p3" :text "Post 3"))
           (bluesky-filter-max-concurrency 2)
           (in-flight 0)
           (max-in-flight 0)
           called-states
           deferred)
      (bluesky-filter--cache-put
       sig p-cached '(:passed t :stage decision :reason nil :summary "cached" :scores nil))
      (cl-letf (((symbol-function 'llm-decide-async)
                 (lambda (_prov _qs state ok-cb err-cb)
                   (push state called-states)
                   (cond
                    ((string-match-p "Post throw" state)
                     (error "Synchronous failure"))
                    (t
                     (cl-incf in-flight)
                     (setq max-in-flight (max max-in-flight in-flight))
                     (push (list state ok-cb err-cb) deferred)
                     nil)))))
        (let ((fut (bluesky-filter-evaluate-posts
                    spec
                    (list p-cached p-1 p-err-cb p-throw p-2 p-3)
                    provider)))
          ;; First dispatch happens immediately up to concurrency=2; p-throw was
          ;; synchronous so p-2 is pulled in immediately after.
          (while deferred
            (let* ((item (pop deferred))
                   (state (nth 0 item))
                   (ok-cb (nth 1 item))
                   (err-cb (nth 2 item)))
              (cl-decf in-flight)
              (if (string-match-p "Post err-cb" state)
                  (funcall err-cb 'network "timeout")
                (funcall ok-cb
                         (list (cons 'keep
                                     (make-llm-decision-bool :confidence 0.9)))))))
          (let ((results (futur-blocking-wait-to-get-result fut)))
            ;; Cache hit never called llm-decide-async
            (should-not (cl-some (lambda (s) (string-match-p "Text: Cached" s)) called-states))
            (should (<= max-in-flight 2))
            ;; Input order preserved
            (should (equal (mapcar (lambda (pair) (plist-get (car pair) :uri)) results)
                           '("at://cached" "at://p1" "at://perr"
                             "at://pthrow" "at://p2" "at://p3")))
            ;; Verdicts & error isolation
            (should (eq (plist-get (cdr (nth 0 results)) :passed) t))
            (should (eq (plist-get (cdr (nth 1 results)) :passed) t))
            (should (eq (plist-get (cdr (nth 2 results)) :stage) 'error))
            (should (eq (plist-get (cdr (nth 3 results)) :stage) 'error))
            (should (eq (plist-get (cdr (nth 4 results)) :passed) t))
            (should (eq (plist-get (cdr (nth 5 results)) :passed) t))
            ;; Error verdicts are NOT cached; passing ones ARE cached
            (should-not (bluesky-filter--cache-get sig p-err-cb))
            (should-not (bluesky-filter--cache-get sig p-throw))
            (should (bluesky-filter--cache-get sig p-1)))))))

  ;; Duplicate URI deduplication within a single batch fires only one LLM call
  (bluesky-filter-test--with-temp-cache
    (let* ((provider (make-bluesky-filter-test-provider :caps '(decision)))
           (spec (bluesky-filter-validate-spec
                  '(:questions ((:name keep :type bool :instructions "Keep?")))))
           (p1-a (bluesky-filter-test--make-post "at://dup" :cid "c-dup" :text "First copy"))
           (p1-b (bluesky-filter-test--make-post "at://dup" :cid "c-dup" :text "Second copy"))
           (p2 (bluesky-filter-test--make-post "at://other" :cid "c-other" :text "Other"))
           (llm-calls 0))
      (cl-letf (((symbol-function 'llm-decide-async)
                 (lambda (_prov _qs state ok-cb _err-cb)
                   (cl-incf llm-calls)
                   (let ((conf (if (string-match-p "First copy" state) 0.9 0.1)))
                     (funcall ok-cb
                              (list (cons 'keep
                                          (make-llm-decision-bool :confidence conf)))))
                   nil)))
        (let ((results (futur-blocking-wait-to-get-result
                        (bluesky-filter-evaluate-posts spec (list p1-a p2 p1-b) provider))))
          (should (= llm-calls 2))
          (should (= (length results) 3))
          (should (eq (car (nth 0 results)) p1-a))
          (should (eq (car (nth 2 results)) p1-b))
          (should (eq (plist-get (cdr (nth 0 results)) :passed) t))
          (should-not (plist-get (cdr (nth 1 results)) :passed))
          (should (eq (plist-get (cdr (nth 2 results)) :passed) t)))))))

;;;; Upstream Auto-Backfill

(ert-deftest bluesky-filter-fetch-filtered-page-backfill-dedup-and-stop-conditions ()
  (let* ((provider (make-bluesky-filter-test-provider :caps '(decision)))
         (spec (bluesky-filter-validate-spec
                '(:questions ((:name keep :type bool :instructions "Keep?")))))
         (p1 (bluesky-filter-test--make-post "at://1" :likes 15))
         (p2 (bluesky-filter-test--make-post "at://2" :likes 2))
         (p3 (bluesky-filter-test--make-post "at://3" :likes 20))
         (p4 (bluesky-filter-test--make-post "at://4" :likes 30))
         (p5 (bluesky-filter-test--make-post "at://5" :likes 40)))
    (cl-letf (((symbol-function 'llm-decide-async)
               (lambda (_prov _qs state ok-cb _err-cb)
                 (let ((conf (if (string-match-p "likes=\\([1-9][0-9]+\\)" state)
                                 0.9
                               0.1)))
                   (funcall ok-cb
                            (list (cons 'keep (make-llm-decision-bool :confidence conf)))))
                 nil)))
      ;; 1. Stops once target-page-size is reached and deduplicates URIs across pages
      (bluesky-filter-test--with-temp-cache
        (let ((bluesky-filter-target-page-size 2)
              (bluesky-filter-max-pages 5)
              (calls 0))
          (cl-letf (((symbol-function 'bluesky-filter-fetch-source-page)
                     (lambda (_h _u _s cursor &optional _limit)
                       (cl-incf calls)
                       (pcase cursor
                         ('nil (futur-done (list :cursor "c2" :posts (list p1 p2))))
                         ("c2" (futur-done (list :cursor "c3" :posts (list p1 p3 p4))))
                         (_ (futur-done (list :cursor "c4" :posts (list p5))))))))
            (let* ((res (futur-blocking-wait-to-get-result
                         (bluesky-filter-fetch-filtered-page
                          "bsky.social" "me.test" '(:type timeline) spec nil provider)))
                   (uris (mapcar (lambda (pair) (plist-get (car pair) :uri))
                                 (plist-get res :evaluated))))
              (should (= calls 2))
              (should (= (plist-get res :pages-scanned) 2))
              (should (equal (plist-get res :cursor) "c3"))
              ;; at://1 was deduplicated on page 2
              (should (equal uris '("at://1" "at://2" "at://3" "at://4")))))))

      ;; 2. Stops at bluesky-filter-max-pages
      (bluesky-filter-test--with-temp-cache
        (let ((bluesky-filter-target-page-size 10)
              (bluesky-filter-max-pages 2)
              (calls 0))
          (cl-letf (((symbol-function 'bluesky-filter-fetch-source-page)
                     (lambda (_h _u _s _cursor &optional _limit)
                       (cl-incf calls)
                       (futur-done
                        (list :cursor (format "c%d" calls)
                              :posts (list (bluesky-filter-test--make-post
                                            (format "at://mp-%d" calls)
                                            :likes 1)))))))
            (let ((res (futur-blocking-wait-to-get-result
                        (bluesky-filter-fetch-filtered-page
                         "bsky.social" "me.test" '(:type timeline) spec nil provider))))
              (should (= calls 2))
              (should (= (plist-get res :pages-scanned) 2))))))

      ;; 3. Stops on nil cursor
      (bluesky-filter-test--with-temp-cache
        (let ((bluesky-filter-target-page-size 10)
              (bluesky-filter-max-pages 5)
              (calls 0))
          (cl-letf (((symbol-function 'bluesky-filter-fetch-source-page)
                     (lambda (_h _u _s _cursor &optional _limit)
                       (cl-incf calls)
                       (futur-done (list :cursor nil :posts (list p1))))))
            (let ((res (futur-blocking-wait-to-get-result
                        (bluesky-filter-fetch-filtered-page
                         "bsky.social" "me.test" '(:type timeline) spec nil provider))))
              (should (= calls 1))
              (should-not (plist-get res :cursor))))))

      ;; 4. Stops on repeated cursor and clears returned :cursor
      (bluesky-filter-test--with-temp-cache
        (let ((bluesky-filter-target-page-size 10)
              (bluesky-filter-max-pages 5)
              (calls 0))
          (cl-letf (((symbol-function 'bluesky-filter-fetch-source-page)
                     (lambda (_h _u _s _cursor &optional _limit)
                       (cl-incf calls)
                       (futur-done (list :cursor "same" :posts (list p1))))))
            (let ((res (futur-blocking-wait-to-get-result
                        (bluesky-filter-fetch-filtered-page
                         "bsky.social" "me.test" '(:type timeline) spec "same" provider))))
              (should (= calls 1))
              (should-not (plist-get res :cursor))))))

      ;; 5. Stops on cyclic cursor (c1 -> c2 -> c1) and empty cursor "" -> :cursor nil
      (bluesky-filter-test--with-temp-cache
        (let ((bluesky-filter-target-page-size 10)
              (bluesky-filter-max-pages 5)
              (calls 0))
          (cl-letf (((symbol-function 'bluesky-filter-fetch-source-page)
                     (lambda (_h _u _s cursor &optional _limit)
                       (cl-incf calls)
                       (pcase cursor
                         ('nil (futur-done (list :cursor "c1" :posts (list p1))))
                         ("c1" (futur-done (list :cursor "c2" :posts (list p2))))
                         ("c2" (futur-done (list :cursor "c1" :posts (list p3))))))))
            (let ((res (futur-blocking-wait-to-get-result
                        (bluesky-filter-fetch-filtered-page
                         "bsky.social" "me.test" '(:type timeline) spec nil provider))))
              (should (= calls 3))
              (should-not (plist-get res :cursor))))))

      (bluesky-filter-test--with-temp-cache
        (let ((bluesky-filter-target-page-size 10)
              (bluesky-filter-max-pages 5)
              (calls 0))
          (cl-letf (((symbol-function 'bluesky-filter-fetch-source-page)
                     (lambda (_h _u _s _cursor &optional _limit)
                       (cl-incf calls)
                       (futur-done (list :cursor "" :posts (list p1))))))
            (let ((res (futur-blocking-wait-to-get-result
                        (bluesky-filter-fetch-filtered-page
                         "bsky.social" "me.test" '(:type timeline) spec nil provider))))
              (should (= calls 1))
              (should-not (plist-get res :cursor))))))

      ;; 6. Respects caller-provided seen-uris so overlaps don't satisfy target-size
      (bluesky-filter-test--with-temp-cache
        (let ((bluesky-filter-target-page-size 1)
              (bluesky-filter-max-pages 5)
              (calls 0))
          (cl-letf (((symbol-function 'bluesky-filter-fetch-source-page)
                     (lambda (_h _u _s cursor &optional _limit)
                       (cl-incf calls)
                       (if (null cursor)
                           (futur-done (list :cursor "c2" :posts (list p1)))
                         (futur-done (list :cursor "c3" :posts (list p3)))))))
            (let* ((res (futur-blocking-wait-to-get-result
                         (bluesky-filter-fetch-filtered-page
                          "bsky.social" "me.test" '(:type timeline) spec
                          nil provider (list "at://1"))))
                   (uris (mapcar (lambda (pair) (plist-get (car pair) :uri))
                                 (plist-get res :evaluated))))
              (should (= calls 2))
              (should (equal uris '("at://3")))
              (should (equal (plist-get res :cursor) "c3"))))))

      ;; 7. Defers disk cache save during multi-page backfill and flushes once at the end
      (bluesky-filter-test--with-temp-cache
        (let* ((q-spec (bluesky-filter-validate-spec
                        '(:questions ((:name keep :type bool :instructions "Keep?")))))
               (bluesky-filter-target-page-size 2)
               (bluesky-filter-max-pages 5)
               (save-calls 0)
               (orig-save (symbol-function 'bluesky-filter--cache-save)))
          (cl-letf (((symbol-function 'bluesky-filter-fetch-source-page)
                     (lambda (_h _u _s cursor &optional _limit)
                       (pcase cursor
                         ('nil (futur-done (list :cursor "c2" :posts (list p1))))
                         ("c2" (futur-done (list :cursor "c3" :posts (list p3)))))))
                    ((symbol-function 'llm-decide-async)
                     (lambda (_prov _qs _state ok-cb _err-cb)
                       (funcall ok-cb
                                (list (cons 'keep (make-llm-decision-bool :confidence 0.9))))
                       nil))
                    ((symbol-function 'bluesky-filter--cache-save)
                     (lambda ()
                       (cl-incf save-calls)
                       (funcall orig-save))))
            (let ((res (futur-blocking-wait-to-get-result
                        (bluesky-filter-fetch-filtered-page
                         "bsky.social" "me.test" '(:type timeline) q-spec nil provider))))
              (should (= (plist-get res :pages-scanned) 2))
              (should (= save-calls 1))
              (should (file-exists-p bluesky-filter-cache-file))
              (should-not bluesky-filter--cache-dirty))))

        ;; 8. Flushes page-1 verdicts even when page 2 fails
        (bluesky-filter-test--with-temp-cache
          (let* ((q-spec (bluesky-filter-validate-spec
                          '(:questions ((:name keep :type bool :instructions "Keep?")))))
                 (q-sig (bluesky-filter-rule-signature q-spec))
                 (bluesky-filter-target-page-size 2)
                 (bluesky-filter-max-pages 5))
            (cl-letf (((symbol-function 'bluesky-filter-fetch-source-page)
                       (lambda (_h _u _s cursor &optional _limit)
                         (pcase cursor
                           ('nil (futur-done (list :cursor "c2" :posts (list p1))))
                           ("c2" (futur-failed '(error "page 2 network error"))))))
                      ((symbol-function 'llm-decide-async)
                       (lambda (_prov _qs _state ok-cb _err-cb)
                         (funcall ok-cb
                                  (list (cons 'keep (make-llm-decision-bool :confidence 0.9))))
                         nil)))
              (should-error
               (futur-blocking-wait-to-get-result
                (bluesky-filter-fetch-filtered-page
                 "bsky.social" "me.test" '(:type timeline) q-spec nil provider)))
              (should (file-exists-p bluesky-filter-cache-file))
              (should-not bluesky-filter--cache-dirty)
              ;; Reload from disk to prove page-1 verdict persisted
              (setq bluesky-filter--cache nil
                    bluesky-filter--cache-loaded-file nil)
              (let ((persisted (bluesky-filter--cache-get q-sig p1)))
                (should persisted)
                (should (eq (plist-get persisted :passed) t))))))))))

(ert-deftest bluesky-filter-fetch-source-page-handles-all-sources-and-reposts ()
  (let* ((repost-post (bluesky-filter-test--make-post "at://rp" :text "Reposted"))
         ;; Stale :bluesky-filter-repost t on non-repost must be cleared to nil
         (stale-post (plist-put (bluesky-filter-test--make-post "at://orig" :text "Original")
                                :bluesky-filter-repost t))
         (feed-payload (list :cursor "next-1"
                             :feed (vector
                                    (list :post repost-post
                                          :reason (list :$type "app.bsky.feed.defs#reasonRepost"))
                                    (list :post stale-post)))))
    (cl-letf (((symbol-function 'bluesky-conn-get-timeline)
               (lambda (_h _u _c _l) (futur-done feed-payload)))
              ((symbol-function 'bluesky--timeline-response-resolve-reply-context)
               (lambda (_h _u resp) (futur-done resp)))
              ((symbol-function 'bluesky-conn-get-feed)
               (lambda (_h _u _uri _c _l) (futur-done feed-payload)))
              ((symbol-function 'bluesky-conn-get-author-feed)
               (lambda (_h _u _actor _c _l) (futur-done feed-payload)))
              ((symbol-function 'bluesky-conn-search-posts)
               (lambda (_h _u _q _c _l _sort _tags)
                 (futur-done (list :cursor "next-s" :posts (vector stale-post)))))
              ((symbol-function 'bluesky--posts-resolve-unhydrated-embeds)
               (lambda (_h _u posts) (futur-done posts))))
      ;; timeline, feed, author mark repost=t and non-repost=nil explicitly
      (dolist (source (list '(:type timeline)
                            '(:type feed :uri "at://did:plc:1/app.bsky.feed.generator/g")
                            '(:type author :actor "alice.test")))
        (let* ((res (futur-blocking-wait-to-get-result
                     (bluesky-filter-fetch-source-page "bsky.social" "me.test" source)))
               (posts (plist-get res :posts)))
          (should (equal (plist-get res :cursor) "next-1"))
          (should (= (length posts) 2))
          (should (eq (plist-get (nth 0 posts) :bluesky-filter-repost) t))
          (should (plist-member (nth 1 posts) :bluesky-filter-repost))
          (should-not (plist-get (nth 1 posts) :bluesky-filter-repost))))
      ;; search source
      (let ((res (futur-blocking-wait-to-get-result
                  (bluesky-filter-fetch-source-page
                   "bsky.social" "me.test" '(:type search :query "emacs" :tags ["lisp"])))))
        (should (equal (plist-get res :cursor) "next-s"))
        (should (= (length (plist-get res :posts)) 1)))
      ;; unsupported source fails
      (should-error
       (futur-blocking-wait-to-get-result
        (bluesky-filter-fetch-source-page "bsky.social" "me.test" '(:type bogus)))))))

;;;; Filtered Feed UI & Config Helpers

(ert-deftest bluesky-filter-open-spec-and-toggle-rejected ()
  (bluesky-filter-test--with-temp-cache
    (let* ((provider (make-bluesky-filter-test-provider :caps '(decision)))
           (spec (bluesky-filter-validate-spec
                  '(:questions ((:name keep :type bool :instructions "Keep?")))))
           (pass-post (bluesky-filter-test--make-post
                       "at://pass" :handle "alice.test" :text "Passing post" :likes 25))
           (fail-post (bluesky-filter-test--make-post
                       "at://fail" :handle "bob.test" :text "Rejected post" :likes 1))
           (fetch-count 0)
           root)
      (cl-letf (((symbol-function 'bluesky-filter-fetch-filtered-page)
                 (lambda (_h _u _s _spec &optional _c _p _seen)
                   (cl-incf fetch-count)
                   (futur-done
                    (list :cursor nil
                          :pages-scanned 1
                          :evaluated
                          (list (cons pass-post
                                      '(:passed t :stage decision :reason nil
                                        :summary "keep=0.95" :scores ((keep . 0.95))))
                                (cons fail-post
                                      '(:passed nil :stage decision :reason "keep=0.10 (< 0.70)"
                                        :summary "keep=0.10" :scores ((keep . 0.10)))))))))
                ((symbol-function 'pop-to-buffer) #'ignore))
        (unwind-protect
            (progn
              (setq root (bluesky-filter-open-spec
                          "High Signal"
                          '(:type timeline)
                          spec
                          "bsky.social"
                          '(:handle "me.test")
                          provider))
              (with-current-buffer (vui-instance-buffer root)
                (let ((deadline (+ (float-time) 2.0)))
                  (while (and (< (float-time) deadline)
                              (let ((st (vui-instance-state root)))
                                (or (plist-get st :loading)
                                    (null (plist-get st :items)))))
                    (accept-process-output nil 0.01)
                    (vui-flush-sync))
                  (vui-flush-sync))
                (should (equal (buffer-name) "*Bluesky Filter: High Signal*"))
                (should bluesky-filter-mode)
                (should (equal bluesky-feed-source '(:type timeline)))
                (should (eq (lookup-key bluesky-filter-mode-map (kbd "F"))
                            #'bluesky-filter-toggle-rejected))
                (should (= fetch-count 1))
                (let ((initial-text (buffer-string)))
                  (should (string-match-p "1 shown / 1 filtered (scanned 1 page)" initial-text))
                  (should (string-match-p "Passing post" initial-text))
                  (should-not (string-match-p "Rejected post" initial-text))
                  (should-not (string-match-p "\\[REJECTED\\]" initial-text)))
                ;; Toggle rejected visible via command (no re-fetch)
                (bluesky-filter-toggle-rejected)
                (should (= fetch-count 1))
                (let ((shown-text (buffer-string)))
                  (should (string-match-p "2 shown (1 passed, 1 rejected, scanned 1 page)"
                                          shown-text))
                  (should (string-match-p "\\[PASS\\]" shown-text))
                  (should (string-match-p "Passing post" shown-text))
                  (should (string-match-p "\\[REJECTED\\] keep=0\\.10 (< 0\\.70)" shown-text))
                  (should-not (string-match-p "(keep=0\\.10)" shown-text))
                  (should (string-match-p "Rejected post" shown-text)))
                ;; Toggle back off via bound key command
                (call-interactively (key-binding (kbd "F")))
                (should (= fetch-count 1))
                (let ((hidden-text (buffer-string)))
                  (should (string-match-p "Passing post" hidden-text))
                  (should-not (string-match-p "Rejected post" hidden-text)))
                ;; Local like/repost state updates on :evaluated survive F toggle
                (bluesky--update-current-post-state
                 "at://pass"
                 (lambda (p)
                   (bluesky--post-with-updated-action p 'like t "at://like/1")))
                (bluesky-filter-toggle-rejected)
                (let ((liked-post (caar (seq-filter
                                         (lambda (pair)
                                           (equal (plist-get (car pair) :uri) "at://pass"))
                                         (plist-get (vui-instance-state root) :evaluated)))))
                  (should (equal (plist-get (plist-get liked-post :viewer) :like)
                                 "at://like/1"))
                  (should (= (plist-get liked-post :likeCount) 26)))
                (let ((shown-liked-post (seq-find
                                         (lambda (p) (equal (plist-get p :uri) "at://pass"))
                                         (plist-get (vui-instance-state root) :posts))))
                  (should (= (plist-get shown-liked-post :likeCount) 26)))))
          (when (and root (buffer-live-p (vui-instance-buffer root)))
            (kill-buffer (vui-instance-buffer root))))))))

(ert-deftest bluesky-filter-timeline-ignores-stale-refresh-callbacks ()
  (bluesky-filter-test--with-temp-cache
    (let* ((spec (bluesky-filter-validate-spec '(:questions nil)))
           (stale-post (bluesky-filter-test--make-post "at://stale" :text "Stale result"))
           (fresh-post (bluesky-filter-test--make-post "at://fresh" :text "Fresh result"))
           (call-num 0)
           pending-futures
           root)
      (cl-letf (((symbol-function 'bluesky-filter-fetch-filtered-page)
                 (lambda (_h _u _s _spec &optional _c _p _seen)
                   (cl-incf call-num)
                   (let ((fut (futur-new (lambda (_f) nil))))
                     (push (cons call-num fut) pending-futures)
                     fut)))
                ((symbol-function 'pop-to-buffer) #'ignore))
        (unwind-protect
            (progn
              (setq root (bluesky-filter-open-spec
                          "Race Guard"
                          '(:type timeline)
                          spec
                          "bsky.social"
                          '(:handle "me.test")))
              (should (= call-num 1))
              ;; Trigger an overlapping Refresh before request 1 finishes
              (with-current-buffer (vui-instance-buffer root)
                (bluesky--set-timeline-state :refresh-requested '(1 2 3))
                (vui-flush-sync))
              (should (= call-num 2))
              ;; Complete request 2 first (fresh), then request 1 (stale)
              (let ((fut-1 (cdr (assq 1 pending-futures)))
                    (fut-2 (cdr (assq 2 pending-futures))))
                (futur-deliver-value
                 fut-2
                 (list :cursor nil
                       :pages-scanned 1
                       :evaluated (list (cons fresh-post
                                              '(:passed t :stage passthrough :reason nil
                                                :summary "ok" :scores nil)))))
                (let ((deadline (+ (float-time) 2.0)))
                  (while (and (< (float-time) deadline)
                              (plist-get (vui-instance-state root) :loading))
                    (accept-process-output nil 0.01)
                    (vui-flush-sync)))
                ;; Now deliver stale request 1
                (futur-deliver-value
                 fut-1
                 (list :cursor nil
                       :pages-scanned 5
                       :evaluated (list (cons stale-post
                                              '(:passed t :stage passthrough :reason nil
                                                :summary "stale" :scores nil)))))
                (accept-process-output nil 0.05)
                (vui-flush-sync)
                (with-current-buffer (vui-instance-buffer root)
                  (let ((text (buffer-string)))
                    (should (string-match-p "Fresh result" text))
                    (should-not (string-match-p "Stale result" text))
                    (should (= (plist-get (vui-instance-state root) :pages-scanned) 1))))))
          (when (and root (buffer-live-p (vui-instance-buffer root)))
            (kill-buffer (vui-instance-buffer root))))))))

(ert-deftest bluesky-filter-timeline-feed-extend-pagination ()
  (bluesky-filter-test--with-temp-cache
    (let* ((spec (bluesky-filter-validate-spec '(:questions nil)))
           (p1 (bluesky-filter-test--make-post
                "at://p1" :handle "alice.test" :text "Page 1 post"))
           (p2 (bluesky-filter-test--make-post
                "at://p2" :handle "bob.test" :text "Page 2 post"))
           (p3 (bluesky-filter-test--make-post
                "at://p3" :handle "carol.test" :text "Page 2 rejected"))
           (fetch-calls nil)
           (messages nil)
           (pending-fut nil)
           root)
      (cl-letf (((symbol-function 'bluesky-filter-fetch-filtered-page)
                 (lambda (_h _u _s _spec &optional cursor _p seen-uris)
                   (push (list :cursor cursor :seen-uris seen-uris) fetch-calls)
                   (if (null cursor)
                       (futur-done
                        (list :cursor "cursor-2"
                              :pages-scanned 1
                              :evaluated
                              (list (cons p1
                                          '(:passed t :stage passthrough :reason nil
                                            :summary "no questions" :scores nil)))))
                     (setq pending-fut (futur-new (lambda (_f) nil)))
                     pending-fut)))
                ((symbol-function 'pop-to-buffer) #'ignore)
                ((symbol-function 'message)
                 (lambda (fmt &rest args)
                   (push (apply #'format fmt args) messages))))
        (unwind-protect
            (progn
              (setq root (bluesky-filter-open-spec
                          "Paginated Feed"
                          '(:type timeline)
                          spec
                          "bsky.social"
                          '(:handle "me.test")))
              (with-current-buffer (vui-instance-buffer root)
                (let ((deadline (+ (float-time) 2.0)))
                  (while (and (< (float-time) deadline)
                              (let ((st (vui-instance-state root)))
                                (or (plist-get st :loading)
                                    (null (plist-get st :items)))))
                    (accept-process-output nil 0.01)
                    (vui-flush-sync))
                  (vui-flush-sync))
                ;; Initial load populated page 1 and set :cursor
                (should (= (length fetch-calls) 1))
                (should (equal (plist-get (vui-instance-state root) :cursor) "cursor-2"))
                (should (= (plist-get (vui-instance-state root) :pages-scanned) 1))
                (should (string-match-p "Page 1 post" (buffer-string)))
                (should (string-match-p "Load more" (buffer-string)))
                ;; Pressing l (`bluesky-feed-extend') fetches the next cursor and shows "Loading more..."
                (setq messages nil)
                (should (eq (key-binding (kbd "l")) #'bluesky-feed-extend))
                (bluesky-feed-extend)
                (vui-flush-sync)
                (vui-flush-sync)
                (should (= (length fetch-calls) 2))
                (should (equal (plist-get (car fetch-calls) :cursor) "cursor-2"))
                (should (equal (plist-get (car fetch-calls) :seen-uris) '("at://p1")))
                (should (plist-get (vui-instance-state root) :loading))
                (should (string-match-p "Loading more\\.\\.\\." (buffer-string)))
                (should (member "Loading more filtered posts..." messages))
                ;; Deliver page 2 with 0 passing posts and next cursor "cursor-3"
                (futur-deliver-value
                 pending-fut
                 (list :cursor "cursor-3"
                       :pages-scanned 1
                       :evaluated
                       (list (cons p3
                                   '(:passed nil :stage decision :reason "off-topic"
                                     :summary "off-topic" :scores nil)))))
                (let ((deadline (+ (float-time) 2.0)))
                  (while (and (< (float-time) deadline)
                              (plist-get (vui-instance-state root) :loading))
                    (accept-process-output nil 0.01)
                    (vui-flush-sync))
                  (vui-flush-sync))
                (should (equal (plist-get (vui-instance-state root) :cursor) "cursor-3"))
                (should (= (plist-get (vui-instance-state root) :pages-scanned) 2))
                (should (member "Loaded 0 new matching posts (scanned 1 page); press l to scan older posts"
                                messages))
                ;; Extend again from "cursor-3" to get passing post p2 and exhaust cursor
                (setq messages nil)
                (bluesky-feed-extend)
                (vui-flush-sync)
                (vui-flush-sync)
                (should (= (length fetch-calls) 3))
                (should (equal (plist-get (car fetch-calls) :cursor) "cursor-3"))
                (futur-deliver-value
                 pending-fut
                 (list :cursor nil
                       :pages-scanned 2
                       :evaluated
                       (list (cons p2
                                   '(:passed t :stage passthrough :reason nil
                                     :summary "no questions" :scores nil)))))
                (let ((deadline (+ (float-time) 2.0)))
                  (while (and (< (float-time) deadline)
                              (plist-get (vui-instance-state root) :loading))
                    (accept-process-output nil 0.01)
                    (vui-flush-sync))
                  (vui-flush-sync))
                (let* ((st (vui-instance-state root))
                       (posts (plist-get st :posts))
                       (post-1 (seq-find (lambda (p) (equal (plist-get p :uri) "at://p1")) posts))
                       (post-2 (seq-find (lambda (p) (equal (plist-get p :uri) "at://p2")) posts)))
                  (should-not (plist-get st :cursor))
                  (should (= (plist-get st :pages-scanned) 4))
                  (should-not (bluesky--feed-post-new-p post-1))
                  (should (bluesky--feed-post-new-p post-2))
                  (should (string-match-p "Page 1 post" (buffer-string)))
                  (should (string-match-p "Page 2 post" (buffer-string)))
                  (should-not (string-match-p "Page 2 rejected" (buffer-string)))
                  (should (member "Loaded 1 new matching post (scanned 2 pages)" messages)))
                ;; Calling bluesky-feed-extend when :cursor is nil does not fetch
                (setq messages nil)
                (bluesky-feed-extend)
                (vui-flush-sync)
                (vui-flush-sync)
                (should (= (length fetch-calls) 3))
                (should (member "No more upstream posts available." messages))))
          (when (and root (buffer-live-p (vui-instance-buffer root)))
            (kill-buffer (vui-instance-buffer root))))))))

(ert-deftest bluesky-filter-config-helpers-and-provider-resolution ()
  ;; Format config snippet (including single-line name sanitization)
  (let* ((spec '(:combinator any :questions nil))
         (snippet (bluesky-filter-format-config-snippet "My\nFeed\r\n" spec))
         (parsed (car (read-from-string snippet))))
    (should (equal (nth 0 parsed) 'add-to-list))
    (should (equal (nth 1 parsed) '(quote bluesky-filter-feeds)))
    (should (equal (cadr (nth 2 parsed))
                   (cons "My Feed" (bluesky-filter-validate-spec spec)))))
  (should-error (bluesky-filter-format-config-snippet "  " '(:questions nil))
                :type 'user-error)

  ;; Save feed mocks customize-save-variable and replaces existing name
  (let ((bluesky-filter-feeds
         (list (cons "Other" (bluesky-filter-validate-spec '(:questions nil)))
               (cons "My Feed" (bluesky-filter-validate-spec '(:questions nil)))))
        saved-var
        saved-val)
    (cl-letf (((symbol-function 'customize-save-variable)
               (lambda (var val)
                 (setq saved-var var
                       saved-val val))))
      (bluesky-filter-save-feed "My\nFeed\r\n" '(:combinator any :questions nil))
      (should (eq saved-var 'bluesky-filter-feeds))
      (should (= (length saved-val) 2))
      (should (eq (plist-get (cdr (assoc "My Feed" saved-val)) :combinator)
                  'any))))
  (should-error (bluesky-filter-save-feed "" '(:questions nil)) :type 'user-error)
  (should-error (bluesky-filter-save-feed "\n\t\r" '(:questions nil)) :type 'user-error)

  ;; Fail fast without decision provider when spec has :questions
  (let ((bluesky-filter-decision-provider nil)
        (bluesky-filter-chat-provider nil)
        (bluesky-filter-feeds
         (list (cons "Needs LLM"
                     (bluesky-filter-validate-spec
                      '(:questions ((:name q :type bool :instructions "Keep?"))))))))
    (should-error (bluesky-filter-open "Needs LLM") :type 'user-error)
    (should-error (bluesky-filter-open-spec
                   "Needs LLM" '(:type timeline)
                   (cdr (assoc "Needs LLM" bluesky-filter-feeds))
                   "bsky.social" '(:handle "me.test"))
                  :type 'user-error)
    ;; Explicit provider overrides missing global config
    (let ((explicit (make-bluesky-filter-test-provider :caps '(decision)))
          root)
      (cl-letf (((symbol-function 'bluesky-filter-fetch-filtered-page)
                 (lambda (_h _u _s _spec &optional _c _p _seen)
                   (futur-done (list :cursor nil :pages-scanned 0 :evaluated nil))))
                ((symbol-function 'pop-to-buffer) #'ignore))
        (unwind-protect
            (setq root (bluesky-filter-open-spec
                        "Needs LLM" '(:type timeline)
                        (cdr (assoc "Needs LLM" bluesky-filter-feeds))
                        "bsky.social" '(:handle "me.test") explicit))
          (when (and root (buffer-live-p (vui-instance-buffer root)))
            (kill-buffer (vui-instance-buffer root))))))
    ;; bluesky-filter-apply fails fast before spending an LLM chat call
    (let ((chat-called nil))
      (with-temp-buffer
        (bluesky-mode)
        (setq-local bluesky-feed-source '(:type timeline))
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (&rest _) "Posts about Emacs"))
                  ((symbol-function 'llm-chat-async)
                   (lambda (&rest _) (setq chat-called t))))
          (should-error (bluesky-filter-apply) :type 'user-error)
          (should-not chat-called)))))

  ;; Decision provider resolution
  (let ((explicit (make-bluesky-filter-test-provider :caps '(decision)))
        (decision-p (make-bluesky-filter-test-provider :caps '(decision)))
        (chat-with-decision (make-bluesky-filter-test-provider :caps '(generation decision)))
        (chat-no-decision (make-bluesky-filter-test-provider :caps '(generation))))
    (let ((bluesky-filter-decision-provider decision-p)
          (bluesky-filter-chat-provider chat-with-decision))
      (should (eq (bluesky-filter-resolve-decision-provider explicit) explicit))
      (should (eq (bluesky-filter-resolve-decision-provider) decision-p)))
    (let ((bluesky-filter-decision-provider nil)
          (bluesky-filter-chat-provider chat-with-decision))
      (should (eq (bluesky-filter-resolve-decision-provider) chat-with-decision)))
    (let ((bluesky-filter-decision-provider nil)
          (bluesky-filter-chat-provider chat-no-decision))
      (should-error (bluesky-filter-resolve-decision-provider) :type 'user-error))
    (let ((bluesky-filter-decision-provider nil)
          (bluesky-filter-chat-provider nil))
      (should-error (bluesky-filter-resolve-decision-provider) :type 'user-error))))

(ert-deftest bluesky-filter-batch-dedup-respects-cid-and-repost-reply-context ()
  "Same-URI posts with different CIDs evaluate separately; reposted replies keep flag."
  (bluesky-filter-test--with-temp-cache
    (let* ((spec (bluesky-filter-validate-spec
                  '(:questions
                    ((:name keep :type bool :instructions "Keep?"
                      :true-description "Yes" :false-description "No"
                      :min-confidence 0.7)))))
           (prov (make-bluesky-filter-test-provider :caps '(decision)))
           (p-old (bluesky-filter-test--make-post "at://same" :cid "cid-old" :text "Old text"))
           (p-new (bluesky-filter-test--make-post "at://same" :cid "cid-new" :text "New text"))
           (decide-calls 0))
      (cl-letf (((symbol-function 'llm-decide-async)
                 (lambda (_p _qs state ok-cb _err-cb)
                   (cl-incf decide-calls)
                   (funcall ok-cb
                            (list (cons 'keep
                                        (make-llm-decision-bool
                                         :confidence (if (string-match-p "New text" state) 0.9 0.1))))))))
        (let ((res (futur-blocking-wait-to-get-result
                    (bluesky-filter-evaluate-posts spec (list p-old p-new) prov))))
          (should (= decide-calls 2))
          (should-not (plist-get (cdr (nth 0 res)) :passed))
          (should (eq (plist-get (cdr (nth 1 res)) :passed) t))))))
  ;; Reposted reply with resolved :bluesky-thread-context-posts retains :bluesky-filter-repost
  (let* ((root-post (bluesky-filter-test--make-post "at://root" :cid "c-root" :text "Root"))
         (reply-post (bluesky-filter-test--make-post
                      "at://reply" :cid "c-reply" :text "Reply" :reply-p t))
         (resp (list :feed
                     (vector
                      (list :post reply-post
                            :reason (list :$type "app.bsky.feed.defs#reasonRepost")
                            :bluesky-thread-context-posts (list root-post reply-post)))))
         (marked (bluesky-filter--mark-feed-entry-reposts resp))
         (posts (let ((bluesky-timeline-reply-display 'context))
                  (bluesky--timeline-response-posts marked)))
         (marked-root (seq-find (lambda (p) (equal (plist-get p :uri) "at://root")) posts))
         (marked-reply (seq-find (lambda (p) (equal (plist-get p :uri) "at://reply")) posts)))
    (should marked-root)
    (should marked-reply)
    (should-not (plist-get marked-root :bluesky-filter-repost))
    (should (eq (plist-get marked-reply :bluesky-filter-repost) t))
    (should (string-match-p "repost=yes" (bluesky-filter-post-state marked-reply)))
    (should (string-match-p "repost=no" (bluesky-filter-post-state marked-root)))))

(ert-deftest bluesky-filter-in-place-spec-update-reevaluates-and-persists-for-refresh-and-extend ()
  "Updating filter spec in place re-evaluates loaded posts and feeds g/l."
  (bluesky-filter-test--with-temp-cache
    (let* ((bluesky-filter-target-page-size 1)
           (spec-v1 (bluesky-filter-validate-spec
                     '(:description "Initial Emacs filter"
                       :questions ((:name emacs :type bool :instructions "About Emacs?"
                                    :true-description "Yes" :false-description "No"
                                    :min-confidence 0.7)))))
           (spec-v2 (bluesky-filter-validate-spec
                     '(:description "Broader Lisp and Emacs filter"
                       :questions ((:name lisp :type bool :instructions "About Lisp?"
                                    :true-description "Yes" :false-description "No"
                                    :min-confidence 0.6)))))
           (provider-v1 (make-bluesky-filter-test-provider :caps '(decision)))
           (provider-v2 (make-bluesky-filter-test-provider :caps '(decision)))
           (post-a (bluesky-filter-test--make-post "at://a" :text "Post A Emacs"))
           (post-b (bluesky-filter-test--make-post "at://b" :text "Post B Common Lisp"))
           (fetch-calls nil)
           root)
      (cl-letf (((symbol-function 'bluesky-filter-fetch-filtered-page)
                 (lambda (_h _u _s spec &optional cursor prov _seen)
                   (push (list :spec spec :cursor cursor :provider prov) fetch-calls)
                   (futur-done
                    (list :cursor (if cursor nil "cursor-2")
                          :pages-scanned 1
                          :evaluated
                          (if cursor
                              nil
                            (list (cons post-a
                                        '(:passed t :stage decision :reason nil
                                          :summary "emacs=0.90" :scores ((emacs . 0.90))))
                                  (cons post-b
                                        '(:passed nil :stage decision :reason "emacs=0.20 (< 0.70)"
                                          :summary "emacs=0.20" :scores ((emacs . 0.20))))))))))
                ((symbol-function 'llm-decide-async)
                 (lambda (_p _qs state ok-cb _err-cb)
                   (let ((is-b (string-match-p "Common Lisp" state)))
                     (funcall ok-cb
                              (list (cons 'lisp
                                          (make-llm-decision-bool
                                           :confidence (if is-b 0.95 0.15))))))))
                ((symbol-function 'pop-to-buffer) #'ignore))
        (unwind-protect
            (progn
              (setq root (bluesky-filter-open-spec
                          "Emacs Feed"
                          '(:type timeline)
                          spec-v1
                          "bsky.social"
                          '(:handle "me.test")
                          provider-v1))
              (with-current-buffer (vui-instance-buffer root)
                (let ((deadline (+ (float-time) 2.0)))
                  (while (and (< (float-time) deadline)
                              (plist-get (vui-instance-state root) :loading))
                    (accept-process-output nil 0.01)
                    (vui-flush-sync))
                  (vui-flush-sync))
                ;; Check keybindings and initial render
                (should (eq (lookup-key bluesky-filter-mode-map (kbd "E"))
                            #'bluesky-filter-edit))
                (should (eq (lookup-key bluesky-filter-mode-map (kbd "S"))
                            #'bluesky-filter-save-current))
                (should (= (length fetch-calls) 1))
                (let ((text (buffer-string)))
                  (should (string-match-p "Edit filter" text))
                  (should-not (string-match-p "Save filter" text))
                  (should-not (string-match-p "(modified)" text))
                  (should (string-match-p "Initial Emacs filter" text))
                  (should (string-match-p "Post A Emacs" text))
                  (should-not (string-match-p "Post B Common Lisp" text)))
                ;; Apply updated spec in place: re-evaluates loaded posts without re-fetching
                (futur-blocking-wait-to-get-result
                 (bluesky-filter--apply-spec-in-buffer
                  (current-buffer) spec-v2 provider-v2 "broadened to Lisp"))
                (vui-flush-sync)
                (should (= (length fetch-calls) 1))
                (should (equal (plist-get bluesky-filter--active-spec :description)
                               "Broader Lisp and Emacs filter"))
                (should (eq bluesky-filter--active-provider provider-v2))
                (should (equal (plist-get (vui-instance-state root) :cursor) "cursor-2"))
                (should (= (plist-get (vui-instance-state root) :pages-scanned) 1))
                (let ((updated-text (buffer-string)))
                  (should (string-match-p "Emacs Feed (modified)" updated-text))
                  (should (string-match-p "Save filter" updated-text))
                  (should (string-match-p "Broader Lisp and Emacs filter" updated-text))
                  (should (string-match-p "Post B Common Lisp" updated-text))
                  (should-not (string-match-p "Post A Emacs" updated-text)))
                ;; Load more (l) uses the updated spec and provider
                (bluesky-feed-extend)
                (vui-flush-sync)
                (let ((deadline (+ (float-time) 2.0)))
                  (while (and (< (float-time) deadline)
                              (plist-get (vui-instance-state root) :loading))
                    (accept-process-output nil 0.01)
                    (vui-flush-sync)))
                (should (= (length fetch-calls) 2))
                (should (equal (plist-get (plist-get (car fetch-calls) :spec) :description)
                               "Broader Lisp and Emacs filter"))
                (should (eq (plist-get (car fetch-calls) :provider) provider-v2))
                ;; Refresh (g) also uses the updated spec and provider
                (bluesky-feed-refresh)
                (vui-flush-sync)
                (let ((deadline (+ (float-time) 2.0)))
                  (while (and (< (float-time) deadline)
                              (plist-get (vui-instance-state root) :loading))
                    (accept-process-output nil 0.01)
                    (vui-flush-sync)))
                (should (= (length fetch-calls) 3))
                (should (equal (plist-get (plist-get (car fetch-calls) :spec) :description)
                               "Broader Lisp and Emacs filter"))
                (should (eq (plist-get (car fetch-calls) :provider) provider-v2))))
          (when (and root (buffer-live-p (vui-instance-buffer root)))
            (kill-buffer (vui-instance-buffer root))))))))

(ert-deftest bluesky-filter-in-place-spec-update-empty-refetches-and-stale-guarded ()
  "Empty buffer refetches on spec change; stale tokens are ignored; errors preserve spec."
  (bluesky-filter-test--with-temp-cache
    (let* ((spec-v1 (bluesky-filter-validate-spec '(:description "V1" :questions nil)))
           (spec-v2 (bluesky-filter-validate-spec '(:description "V2" :questions nil)))
           (spec-v3 (bluesky-filter-validate-spec '(:description "V3" :questions nil)))
           (fetch-specs nil)
           root)
      (cl-letf (((symbol-function 'bluesky-filter-fetch-filtered-page)
                 (lambda (_h _u _s spec &optional _c _p _seen)
                   (push (plist-get spec :description) fetch-specs)
                   (futur-done (list :cursor nil :pages-scanned 1 :evaluated nil))))
                ((symbol-function 'pop-to-buffer) #'ignore))
        (unwind-protect
            (progn
              (setq root (bluesky-filter-open-spec
                          "Empty Feed"
                          '(:type timeline)
                          spec-v1
                          "bsky.social"
                          '(:handle "me.test")))
              (with-current-buffer (vui-instance-buffer root)
                (let ((deadline (+ (float-time) 2.0)))
                  (while (and (< (float-time) deadline)
                              (plist-get (vui-instance-state root) :loading))
                    (accept-process-output nil 0.01)
                    (vui-flush-sync))
                  (vui-flush-sync))
                (should (equal fetch-specs '("V1")))
                ;; Empty buffer triggers fresh fetch with V2
                (bluesky-filter--apply-spec-in-buffer (current-buffer) spec-v2)
                (let ((deadline (+ (float-time) 2.0)))
                  (while (and (< (float-time) deadline)
                              (plist-get (vui-instance-state root) :loading))
                    (accept-process-output nil 0.01)
                    (vui-flush-sync))
                  (vui-flush-sync))
                (should (equal fetch-specs '("V2" "V1")))
                ;; Begin update, supersede it with a newer token, verify stale token ignored
                (let ((tok1 (bluesky-filter--begin-spec-update
                             (current-buffer) "First update..."))
                      (tok2 (bluesky-filter--begin-spec-update
                             (current-buffer) "Second update...")))
                  (should (string-match-p "Second update\\.\\.\\." (buffer-string)))
                  (bluesky-filter--apply-spec-in-buffer
                   (current-buffer) spec-v3 nil nil tok1)
                  (should (equal (plist-get bluesky-filter--active-spec :description) "V2"))
                  ;; Stale failure ignored
                  (bluesky-filter--fail-spec-update
                   (current-buffer) tok1 '(error "stale failure"))
                  (should-not (plist-get (vui-instance-state root) :error))
                  ;; Active failure records error and clears loading/status while preserving V2
                  (bluesky-filter--fail-spec-update
                   (current-buffer) tok2 '(error "active failure"))
                  (should-not (plist-get (vui-instance-state root) :loading))
                  (should-not (plist-get (vui-instance-state root) :status-message))
                  (should (string-match-p "active failure" (buffer-string)))
                  (should (equal (plist-get bluesky-filter--active-spec :description) "V2")))))
          (when (and root (buffer-live-p (vui-instance-buffer root)))
            (kill-buffer (vui-instance-buffer root))))))))

(ert-deftest bluesky-filter-save-current-updates-state-and-handles-overwrite ()
  "`bluesky-filter-save-current' saves active spec, prompts on overwrite, and clears modified."
  (bluesky-filter-test--with-temp-cache
    ;; Outside bluesky-filter-mode signals user-error
    (with-temp-buffer
      (should-error (bluesky-filter-save-current) :type 'user-error))
    (let* ((spec-v1 (bluesky-filter-validate-spec '(:description "V1" :questions nil)))
           (spec-v2 (bluesky-filter-validate-spec '(:description "V2" :questions nil)))
           (bluesky-filter-feeds (list (cons "Saved Feed" spec-v1)))
           (saved-calls nil)
           (prompted nil)
           root)
      (cl-letf (((symbol-function 'bluesky-filter-fetch-filtered-page)
                 (lambda (_h _u _s _spec &optional _c _p _seen)
                   (futur-done (list :cursor nil :pages-scanned 1 :evaluated nil))))
                ((symbol-function 'pop-to-buffer) #'ignore)
                ((symbol-function 'bluesky-filter-save-feed)
                 (lambda (name spec)
                   (push (cons name spec) saved-calls)
                   (bluesky-filter-validate-spec spec))))
        (unwind-protect
            (progn
              (setq root (bluesky-filter-open-spec
                          "Saved Feed"
                          '(:type search :query "emacs")
                          spec-v1
                          "bsky.social"
                          '(:handle "me.test")))
              (with-current-buffer (vui-instance-buffer root)
                (let ((deadline (+ (float-time) 2.0)))
                  (while (and (< (float-time) deadline)
                              (plist-get (vui-instance-state root) :loading))
                    (accept-process-output nil 0.01)
                    (vui-flush-sync)))
                (bluesky-filter--apply-spec-in-buffer (current-buffer) spec-v2)
                (let ((deadline (+ (float-time) 2.0)))
                  (while (and (< (float-time) deadline)
                              (plist-get (vui-instance-state root) :loading))
                    (accept-process-output nil 0.01)
                    (vui-flush-sync))
                  (vui-flush-sync))
                (should (plist-get (vui-instance-state root) :spec-modified))
                ;; Decline overwrite -> does not save or clear modified
                (cl-letf (((symbol-function 'read-string)
                           (lambda (&rest _) "Saved Feed"))
                          ((symbol-function 'yes-or-no-p)
                           (lambda (p) (setq prompted p) nil)))
                  (bluesky-filter-save-current)
                  (should (string-match-p "Overwrite existing saved filter" prompted))
                  (should-not saved-calls)
                  (should (plist-get (vui-instance-state root) :spec-modified)))
                ;; Save under new name -> saves with :source, clears modified, renames buffer
                (cl-letf (((symbol-function 'read-string)
                           (lambda (&rest _) "Emacs Search V2")))
                  (bluesky-filter-save-current)
                  (should (= (length saved-calls) 1))
                  (should (equal (caar saved-calls) "Emacs Search V2"))
                  (should (equal (plist-get (cdar saved-calls) :source)
                                 '(:type search :query "emacs")))
                  (should-not (plist-get (vui-instance-state root) :spec-modified))
                  (should (equal bluesky-filter--feed-name "Emacs Search V2"))
                  (should (equal (buffer-name) "*Bluesky Filter: Emacs Search V2*"))
                  (should-not (string-match-p "(modified)" (buffer-string)))
                  (should-not (string-match-p "Save filter" (buffer-string))))))
          (when (and root (buffer-live-p (vui-instance-buffer root)))
            (kill-buffer (vui-instance-buffer root))))))))

(ert-deftest bluesky-filter-in-place-spec-update-auto-backfills-when-below-target ()
  "Editing a filter auto-scans more upstream pages when loaded matches fall below target."
  (bluesky-filter-test--with-temp-cache
    (let* ((bluesky-filter-target-page-size 3)
           (spec-v1 (bluesky-filter-validate-spec
                     '(:description "Broad"
                       :questions ((:name broad :type bool :instructions "Broad?"
                                    :true-description "Yes" :false-description "No"
                                    :min-confidence 0.7)))))
           (spec-v2 (bluesky-filter-validate-spec
                     '(:description "Strict"
                       :questions ((:name strict :type bool :instructions "Strict?"
                                    :true-description "Yes" :false-description "No"
                                    :min-confidence 0.7)))))
           (prov (make-bluesky-filter-test-provider :caps '(decision)))
           (p1 (bluesky-filter-test--make-post "at://p1" :text "No longer matches"))
           (p2 (bluesky-filter-test--make-post "at://p2" :text "Backfilled match"))
           (p3 (bluesky-filter-test--make-post "at://p3" :text "Backfilled reject"))
           (fetch-calls nil)
           root)
      (cl-letf (((symbol-function 'bluesky-filter-fetch-filtered-page)
                 (lambda (_h _u _s spec &optional cursor _p seen)
                   (push (list :desc (plist-get spec :description)
                               :cursor cursor
                               :seen seen
                               :target bluesky-filter-target-page-size)
                         fetch-calls)
                   (if (null cursor)
                       (futur-done
                        (list :cursor "cursor-2"
                              :pages-scanned 1
                              :evaluated
                              (list (cons p1 '(:passed t :stage decision :reason nil
                                               :summary "broad=0.95"
                                               :scores ((broad . 0.95)))))))
                     (futur-done
                      (list :cursor "cursor-3"
                            :pages-scanned 2
                            :evaluated
                            (list (cons p2 '(:passed t :stage decision :reason nil
                                             :summary "strict=0.92"
                                             :scores ((strict . 0.92))))
                                  (cons p3 '(:passed nil :stage decision
                                             :reason "strict=0.10 (< 0.70)"
                                             :summary "strict=0.10"
                                             :scores ((strict . 0.10))))))))))
                ((symbol-function 'llm-decide-async)
                 (lambda (_p _qs _state ok-cb _err-cb)
                   ;; Existing loaded post p1 fails the stricter rule
                   (funcall ok-cb
                            (list (cons 'strict
                                        (make-llm-decision-bool :confidence 0.05))))))
                ((symbol-function 'pop-to-buffer) #'ignore))
        (unwind-protect
            (progn
              (setq root (bluesky-filter-open-spec
                          "Backfill Feed"
                          '(:type timeline)
                          spec-v1
                          "bsky.social"
                          '(:handle "me.test")
                          prov))
              (with-current-buffer (vui-instance-buffer root)
                (let ((deadline (+ (float-time) 2.0)))
                  (while (and (< (float-time) deadline)
                              (plist-get (vui-instance-state root) :loading))
                    (accept-process-output nil 0.01)
                    (vui-flush-sync))
                  (vui-flush-sync))
                (should (= (length fetch-calls) 1))
                (should (string-match-p "No longer matches" (buffer-string)))
                ;; Apply stricter spec: p1 fails (0 < 3), so it auto-backfills from cursor-2
                (futur-blocking-wait-to-get-result
                 (bluesky-filter--apply-spec-in-buffer (current-buffer) spec-v2 prov))
                (vui-flush-sync)
                (should (= (length fetch-calls) 2))
                (let ((backfill (car fetch-calls)))
                  (should (equal (plist-get backfill :desc) "Strict"))
                  (should (equal (plist-get backfill :cursor) "cursor-2"))
                  (should (equal (plist-get backfill :seen) '("at://p1")))
                  (should (= (plist-get backfill :target) 3)))
                (let ((st (vui-instance-state root))
                      (text (buffer-string)))
                  (should (equal (plist-get st :cursor) "cursor-3"))
                  (should (= (plist-get st :pages-scanned) 3))
                  (should (string-match-p "Backfilled match" text))
                  (should-not (string-match-p "No longer matches" text))
                  (should-not (string-match-p "Backfilled reject" text)))))
          (when (and root (buffer-live-p (vui-instance-buffer root)))
            (kill-buffer (vui-instance-buffer root))))))))

(ert-deftest bluesky-filter-hit-rate-warnings-zero-and-low-match ()
  "Zero-match and low-hit-rate diagnostics identify exhausted feeds and top rejecting rule."
  (let* ((mk-pass (lambda (i)
                    (cons (bluesky-filter-test--make-post (format "at://pass/%d" i))
                          '(:passed t :stage decision :reason nil :summary "ok" :scores nil))))
         (mk-fail (lambda (i reason)
                    (cons (bluesky-filter-test--make-post (format "at://fail/%d" i))
                          (list :passed nil :stage 'decision :reason reason
                                :summary reason :scores nil))))
         (all-rejected (list (funcall mk-fail 1 "lasting-content=0.02 (< 0.60)")
                             (funcall mk-fail 2 "lasting-content=0.03 (< 0.60)")
                             (funcall mk-fail 3 "lasting-content=0.01 (< 0.60); depth=0.5/4 (< 2)"))))
    ;; Empty list -> no warning
    (should-not (bluesky-filter--hit-rate-warning nil nil 1))
    ;; Zero matches with exhausted cursor
    (let ((w (bluesky-filter--hit-rate-warning all-rejected nil 1)))
      (should (string-match-p "0 of 3 posts matched (0%)" w))
      (should (string-match-p "upstream feed has no more posts" w))
      (should (string-match-p "most rejections: lasting-content" w))
      (should (string-match-p "press E\\|Press E" w)))
    ;; Zero matches with remaining cursor
    (let ((w (bluesky-filter--hit-rate-warning all-rejected "cur-2" 5)))
      (should (string-match-p "0 of 3 posts matched (0% across 5 pages)" w))
      (should (string-match-p "most rejections: lasting-content" w))
      (should (string-match-p "l to scan older posts" w)))
    ;; Low hit rate: 1 of 25 = 4.0% (< 5% default, >= 20 min posts)
    (let* ((low-eval (cons (funcall mk-pass 1)
                           (cl-loop for i from 1 to 24
                                    collect (funcall mk-fail i "substance=0.5/4 (< 2)"))))
           (w (bluesky-filter--hit-rate-warning low-eval "cur-2" 3)))
      (should (string-match-p "low match rate — 1 of 25 posts matched (4\\.0%)" w))
      (should (string-match-p "most rejections: substance" w))
      ;; Disabling threshold suppresses low-hit-rate warning when >= 1 matches
      (let ((bluesky-filter-low-hit-rate-threshold nil))
        (should-not (bluesky-filter--hit-rate-warning low-eval "cur-2" 3)))
      ;; Below min-posts suppresses non-zero low-hit-rate warning
      (let ((bluesky-filter-low-hit-rate-min-posts 30))
        (should-not (bluesky-filter--hit-rate-warning low-eval "cur-2" 3))))
    ;; Healthy hit rate: 2 of 25 = 8.0% (>= 5%) -> no warning
    (let ((ok-eval (append (list (funcall mk-pass 1) (funcall mk-pass 2))
                           (cl-loop for i from 1 to 23
                                    collect (funcall mk-fail i "substance=0.5/4 (< 2)")))))
      (should-not (bluesky-filter--hit-rate-warning ok-eval "cur-2" 3))))
  ;; Rendered UI displays warning banner when 0 posts match
  (bluesky-filter-test--with-temp-cache
    (let* ((spec (bluesky-filter-validate-spec '(:questions nil)))
           (p1 (bluesky-filter-test--make-post "at://r1" :text "Transit delay alert"))
           root)
      (cl-letf (((symbol-function 'bluesky-filter-fetch-filtered-page)
                 (lambda (_h _u _s _spec &optional _c _p _seen)
                   (futur-done
                    (list :cursor nil
                          :pages-scanned 1
                          :evaluated
                          (list (cons p1 '(:passed nil :stage decision
                                           :reason "lasting-content=0.02 (< 0.60)"
                                           :summary "lasting-content=0.02"
                                           :scores ((lasting-content . 0.02)))))))))
                ((symbol-function 'pop-to-buffer) #'ignore))
        (unwind-protect
            (progn
              (setq root (bluesky-filter-open-spec
                          "Zero Match Feed"
                          '(:type timeline)
                          spec
                          "bsky.social"
                          '(:handle "me.test")))
              (with-current-buffer (vui-instance-buffer root)
                (let ((deadline (+ (float-time) 2.0)))
                  (while (and (< (float-time) deadline)
                              (plist-get (vui-instance-state root) :loading))
                    (accept-process-output nil 0.01)
                    (vui-flush-sync))
                  (vui-flush-sync))
                (let ((text (buffer-string)))
                  (should (string-match-p "Warning: 0 of 1 post matched (0%)" text))
                  (should (string-match-p "most rejections: lasting-content" text)))))
          (when (and root (buffer-live-p (vui-instance-buffer root)))
            (kill-buffer (vui-instance-buffer root))))))))

(provide 'bluesky-filter-test)

;;; bluesky-filter-test.el ends here
