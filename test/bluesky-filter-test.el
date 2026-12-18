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
(require 'json)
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
         (temp-dir (make-temp-file "bluesky-filter-cache-" t)))
     (setq bluesky-filter-cache-file (expand-file-name "cache.json" temp-dir)
           bluesky-filter--cache nil
           bluesky-filter--cache-loaded-file nil)
     (unwind-protect
         (progn ,@body)
       (setq bluesky-filter-cache-file orig-file
             bluesky-filter--cache orig-cache
             bluesky-filter--cache-loaded-file orig-loaded)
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
                :pre-filters '(:exclude-replies t
                               :exclude-reposts nil
                               :require-link t
                               :min-likes 5
                               :min-text-length 20
                               :include-regex "emacs"
                               :exclude-regex "spam")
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
    (should (equal (plist-get norm :pre-filters)
                   '(:exclude-replies t :require-link t :min-likes 5
                     :min-text-length 20 :include-regex "emacs" :exclude-regex "spam")))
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
  ;; Empty or non-plist spec, unknown keys
  (should-error (bluesky-filter-validate-spec nil) :type 'user-error)
  (should-error (bluesky-filter-validate-spec '(:unknown 1)) :type 'user-error)
  ;; Duplicate question names
  (should-error
   (bluesky-filter-validate-spec
    '(:questions ((:name dup :type bool :instructions "First")
                  (:name dup :type bool :instructions "Second"))))
   :type 'user-error)
  ;; Invalid regex, empty regex, too long, backreferences, and ReDoS patterns
  (should-error
   (bluesky-filter-validate-spec
    '(:pre-filters (:include-regex "[unterminated")))
   :type 'user-error)
  (should-error
   (bluesky-filter-validate-spec
    '(:pre-filters (:exclude-regex "  ")))
   :type 'user-error)
  (should-error
   (bluesky-filter-validate-spec
    `(:pre-filters (:include-regex ,(make-string 257 ?a))))
   :type 'user-error)
  (should-error
   (bluesky-filter-validate-spec
    '(:pre-filters (:include-regex "\\(a\\)\\1")))
   :type 'user-error)
  (should-error
   (bluesky-filter-validate-spec
    '(:pre-filters (:include-regex "a**")))
   :type 'user-error)
  (should-error
   (bluesky-filter-validate-spec
    '(:pre-filters (:exclude-regex "\\(a+\\)+")))
   :type 'user-error)
  (should-error
   (bluesky-filter-validate-spec
    '(:pre-filters (:include-regex "\\(a\\|b+\\)*")))
   :type 'user-error)
  ;; Safe non-greedy and character-class regexps remain allowed
  (should (bluesky-filter-validate-spec
           '(:pre-filters (:include-regex "foo.*?bar"
                           :exclude-regex "\\(spam\\|scam\\)+[+*?]"))))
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
                 :pre-filters (:exclude-replies t)
                 :questions ((:name q1 :type bool :instructions "About Emacs?"))
                 :combinator all))
         (same-rules '(:description "Different description"
                       :source (:type feed :uri "at://did:plc:1/app.bsky.feed.generator/test")
                       :pre-filters (:exclude-replies t)
                       :questions ((:name q1 :type bool :instructions "About Emacs?"))
                       :combinator all))
         (changed-pre '(:description "Desc A"
                        :source (:type timeline)
                        :pre-filters (:exclude-replies t :min-likes 3)
                        :questions ((:name q1 :type bool :instructions "About Emacs?"))
                        :combinator all))
         (changed-q '(:description "Desc A"
                      :source (:type timeline)
                      :pre-filters (:exclude-replies t)
                      :questions ((:name q1 :type bool :instructions "About Lisp?"))
                      :combinator all))
         (changed-comb '(:description "Desc A"
                         :source (:type timeline)
                         :pre-filters (:exclude-replies t)
                         :questions ((:name q1 :type bool :instructions "About Emacs?"))
                         :combinator any))
         (sig-base (bluesky-filter-rule-signature base)))
    (should (equal sig-base (bluesky-filter-rule-signature same-rules)))
    (should-not (equal sig-base (bluesky-filter-rule-signature changed-pre)))
    (should-not (equal sig-base (bluesky-filter-rule-signature changed-q)))
    (should-not (equal sig-base (bluesky-filter-rule-signature changed-comb)))))

;;;; Post State Serialization & Pre-filters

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
    (should (<= (length huge-state) 4000))))

(ert-deftest bluesky-filter-check-pre-filters-evaluates-all-clauses ()
  (let ((reply-post (bluesky-filter-test--make-post "at://r" :reply-p t :text "Reply"))
        (repost-post (bluesky-filter-test--make-post "at://rp" :repost-p t :text "Repost"))
        (plain-post (bluesky-filter-test--make-post "at://plain" :text "Short" :likes 2))
        (ext-post (bluesky-filter-test--make-post
                   "at://ext"
                   :text "Interesting read about Emacs Lisp"
                   :likes 10
                   :embed (list :external (list :uri "https://example.com" :title "Read"))))
        (facet-post (bluesky-filter-test--make-post
                     "at://facet"
                     :text "Click here"
                     :facets (vector (list :features
                                           (vector (list :$type "app.bsky.richtext.facet#link"
                                                         :uri "https://example.org"))))))
        (url-post (bluesky-filter-test--make-post
                   "at://url"
                   :text "See https://gnu.org for details")))
    ;; :exclude-replies
    (should (stringp (bluesky-filter-check-pre-filters '(:exclude-replies t) reply-post)))
    (should-not (bluesky-filter-check-pre-filters '(:exclude-replies t) plain-post))
    ;; :exclude-reposts
    (should (stringp (bluesky-filter-check-pre-filters '(:exclude-reposts t) repost-post)))
    (should-not (bluesky-filter-check-pre-filters '(:exclude-reposts t) plain-post))
    ;; :require-link (external embed, link facet, URL in text)
    (should (stringp (bluesky-filter-check-pre-filters '(:require-link t) plain-post)))
    (should-not (bluesky-filter-check-pre-filters '(:require-link t) ext-post))
    (should-not (bluesky-filter-check-pre-filters '(:require-link t) facet-post))
    (should-not (bluesky-filter-check-pre-filters '(:require-link t) url-post))
    ;; :min-likes
    (should (stringp (bluesky-filter-check-pre-filters '(:min-likes 5) plain-post)))
    (should-not (bluesky-filter-check-pre-filters '(:min-likes 5) ext-post))
    ;; :min-text-length
    (should (stringp (bluesky-filter-check-pre-filters '(:min-text-length 10) plain-post)))
    (should-not (bluesky-filter-check-pre-filters '(:min-text-length 10) ext-post))
    ;; :include-regex & :exclude-regex (case-insensitive over actual content, not labels)
    (should (stringp (bluesky-filter-check-pre-filters '(:include-regex "EMACS") plain-post)))
    (should-not (bluesky-filter-check-pre-filters '(:include-regex "EMACS") ext-post))
    (should (stringp (bluesky-filter-check-pre-filters '(:exclude-regex "INTERESTING") ext-post)))
    (should-not (bluesky-filter-check-pre-filters '(:exclude-regex "spam") ext-post))
    ;; Must NOT match synthetic boilerplate labels like Author: or Metadata: or likes=
    (should (stringp (bluesky-filter-check-pre-filters '(:include-regex "Metadata:") plain-post)))
    (should (stringp (bluesky-filter-check-pre-filters '(:include-regex "likes=") plain-post)))
    (should (stringp (bluesky-filter-check-pre-filters '(:include-regex "Author:") plain-post)))
    (should-not (bluesky-filter-check-pre-filters '(:exclude-regex "reply=no") plain-post))
    ;; Uppercase URL scheme still satisfies :require-link
    (should-not (bluesky-filter-check-pre-filters
                 '(:require-link t)
                 (bluesky-filter-test--make-post "at://upper-url" :text "HTTPS://EXAMPLE.COM")))
    ;; Regex content cap (8000 chars) and graceful handling of invalid regexp
    (let ((long-post (bluesky-filter-test--make-post
                      "at://long"
                      :text (concat (make-string 8050 ?a) " needle"))))
      (should (stringp (bluesky-filter-check-pre-filters '(:include-regex "needle") long-post)))
      (should (stringp (bluesky-filter-check-pre-filters '(:include-regex "[unterminated") plain-post)))
      (should (stringp (bluesky-filter-check-pre-filters '(:exclude-regex "[unterminated") plain-post))))))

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
  (should (string-suffix-p "bluesky-filter-cache.json"
                           (eval (car (get 'bluesky-filter-cache-file 'standard-value)))))
  (bluesky-filter-test--with-temp-cache
    (let* ((sig "sig-1")
           (post-v1 (bluesky-filter-test--make-post "at://p1" :cid "cid-1"))
           (post-v2 (bluesky-filter-test--make-post "at://p1" :cid "cid-2"))
           (post-no-cid (list :uri "at://nocid" :cid nil :record '(:text "No cid")))
           (post-empty-cid (list :uri "at://emptycid" :cid "" :record '(:text "Empty cid")))
           (verdict '(:passed t :stage decision :reason nil :summary "ok" :scores ((q . 0.9) (kind . article))))
           (pre-verdict '(:passed nil :stage pre-filter :reason "min-likes" :summary "min-likes" :scores nil))
           (err-verdict '(:passed nil :stage error :reason "boom" :summary "error" :scores nil)))
      ;; CID match vs CID change
      (bluesky-filter--cache-put sig post-v1 verdict)
      ;; :stage 'error and :stage 'pre-filter must NOT overwrite or cache
      (bluesky-filter--cache-put sig post-v1 err-verdict)
      (bluesky-filter--cache-put sig post-v1 pre-verdict)
      (let ((hit (bluesky-filter--cache-get sig post-v1)))
        (should hit)
        (should (eq (plist-get hit :passed) t))
        (should (equal (plist-get hit :summary) "ok"))
        (should (equal (plist-get hit :scores) '((q . 0.9) (kind . article)))))
      (should-not (bluesky-filter--cache-get sig post-v2))
      ;; Error / pre-filter entries for a fresh post are never cached
      (bluesky-filter--cache-put sig post-v2 err-verdict)
      (bluesky-filter--cache-put sig post-v2 pre-verdict)
      (should-not (bluesky-filter--cache-get sig post-v2))
      ;; Non-nil, non-empty CID is strictly required
      (bluesky-filter--cache-put sig post-no-cid verdict)
      (bluesky-filter--cache-put sig post-empty-cid verdict)
      (should-not (bluesky-filter--cache-get sig post-no-cid))
      (should-not (bluesky-filter--cache-get sig post-empty-cid))
      ;; Save to JSON disk and reload in a fresh in-memory state
      (bluesky-filter--cache-save)
      (should (file-exists-p bluesky-filter-cache-file))
      (should (= (logand (file-modes bluesky-filter-cache-file) #o777) #o600))
      (with-temp-buffer
        (insert-file-contents bluesky-filter-cache-file)
        (let ((parsed (json-parse-string (buffer-string)
                                         :object-type 'plist
                                         :array-type 'list
                                         :false-object :false
                                         :null-object nil)))
          (should (= (length parsed) 1))
          (should (equal (plist-get (car parsed) :stage) "decision"))))
      (setq bluesky-filter--cache nil
            bluesky-filter--cache-loaded-file nil)
      (let ((reloaded (bluesky-filter--cache-get sig post-v1)))
        (should reloaded)
        (should (equal (plist-get reloaded :summary) "ok"))
        (should (equal (plist-get reloaded :scores) '((q . 0.9) (kind . article)))))
      ;; Switching bluesky-filter-cache-file clears old in-memory entries
      (let ((other-file (expand-file-name "other-cache.json"
                                          (file-name-directory bluesky-filter-cache-file))))
        (let ((bluesky-filter-cache-file other-file))
          (should-not (bluesky-filter--cache-get sig post-v1))
          (should (= (hash-table-count bluesky-filter--cache) 0))))
      ;; Clear removes both memory and disk file
      (bluesky-filter-cache-clear)
      (should-not (file-exists-p bluesky-filter-cache-file))
      (should-not (bluesky-filter--cache-get sig post-v1))))

  ;; Decision-only caching: pre-filters (:exclude-reposts / :min-likes) re-evaluate cleanly
  (bluesky-filter-test--with-temp-cache
    (let* ((spec (bluesky-filter-validate-spec
                  '(:pre-filters (:exclude-reposts t :min-likes 5) :questions nil)))
           (post-repost (bluesky-filter-test--make-post "at://dyn" :cid "cid-d" :repost-p t :likes 10))
           (post-orig-low (bluesky-filter-test--make-post "at://dyn" :cid "cid-d" :repost-p nil :likes 2))
           (post-orig-high (bluesky-filter-test--make-post "at://dyn" :cid "cid-d" :repost-p nil :likes 10)))
      (let ((res1 (futur-blocking-wait-to-get-result
                   (bluesky-filter-evaluate-posts spec (list post-repost)))))
        (should-not (plist-get (cdar res1) :passed))
        (should (eq (plist-get (cdar res1) :stage) 'pre-filter))
        (should (or (null bluesky-filter--cache)
                    (= (hash-table-count bluesky-filter--cache) 0))))
      (let ((res2 (futur-blocking-wait-to-get-result
                   (bluesky-filter-evaluate-posts spec (list post-orig-low)))))
        (should-not (plist-get (cdar res2) :passed)))
      (let ((res3 (futur-blocking-wait-to-get-result
                   (bluesky-filter-evaluate-posts spec (list post-orig-high)))))
        (should (eq (plist-get (cdar res3) :passed) t))
        (should (or (null bluesky-filter--cache)
                    (= (hash-table-count bluesky-filter--cache) 0))))))

  ;; Corrupt / malformed JSON cache file recovery
  (bluesky-filter-test--with-temp-cache
    (with-temp-file bluesky-filter-cache-file
      (insert "{not valid json"))
    (cl-letf (((symbol-function 'display-warning) #'ignore))
      (should (hash-table-p (bluesky-filter--ensure-cache)))
      (should (= (hash-table-count bluesky-filter--cache) 0)))
    ;; Non-array JSON object is ignored gracefully
    (setq bluesky-filter--cache nil
          bluesky-filter--cache-loaded-file nil)
    (with-temp-file bluesky-filter-cache-file
      (insert "{\"a\": 1}\n"))
    (cl-letf (((symbol-function 'display-warning) #'ignore))
      (should (hash-table-p (bluesky-filter--ensure-cache)))
      (should (= (hash-table-count bluesky-filter--cache) 0)))
    ;; Malformed entries (bad timestamp, non-string summary, pre-filter stage, etc.) are rejected
    (setq bluesky-filter--cache nil
          bluesky-filter--cache-loaded-file nil)
    (with-temp-file bluesky-filter-cache-file
      (insert (json-serialize
               (vector
                (list :key "s\0at://bad-ts" :cid "c1" :passed t :stage "decision"
                      :reason :null :summary "ok" :scores [] :timestamp "nope")
                (list :key "s\0at://bad-sum" :cid "c2" :passed t :stage "decision"
                      :reason :null :summary 123 :scores [] :timestamp 1.0)
                (list :key "s\0at://bad-stage" :cid "c3" :passed t :stage "pre-filter"
                      :reason :null :summary "ok" :scores [] :timestamp 1.0)
                (list :key "s\0at://bad-pass" :cid "c4" :passed "yes" :stage "decision"
                      :reason :null :summary "ok" :scores [] :timestamp 1.0)
                (list :key "s\0at://good" :cid "c5" :passed :false :stage "decision"
                      :reason "low" :summary "bad" :scores [] :timestamp 5.0)))))
    (should (= (hash-table-count (bluesky-filter--ensure-cache)) 1))
    (let ((good (bluesky-filter--cache-get
                 "s" (bluesky-filter-test--make-post "at://good" :cid "c5"))))
      (should good)
      (should-not (plist-get good :passed))
      (should (equal (plist-get good :reason) "low"))))

  ;; Max-entries pruning retains newest timestamps
  (bluesky-filter-test--with-temp-cache
    (let ((bluesky-filter-cache-max-entries 2))
      (setq bluesky-filter--cache (make-hash-table :test #'equal)
            bluesky-filter--cache-loaded-file bluesky-filter-cache-file)
      (puthash "s\0at://old" '(:cid "c1" :passed t :stage decision :timestamp 10.0)
               bluesky-filter--cache)
      (puthash "s\0at://mid" '(:cid "c2" :passed t :stage decision :timestamp 20.0)
               bluesky-filter--cache)
      (puthash "s\0at://new" '(:cid "c3" :passed t :stage decision :timestamp 30.0)
               bluesky-filter--cache)
      (bluesky-filter--cache-save)
      (should (= (hash-table-count bluesky-filter--cache) 2))
      (should-not (gethash "s\0at://old" bluesky-filter--cache))
      (should (gethash "s\0at://mid" bluesky-filter--cache))
      (should (gethash "s\0at://new" bluesky-filter--cache)))))

;;;; Async Evaluator

(ert-deftest bluesky-filter-evaluate-posts-short-circuits-order-concurrency-and-errors ()
  (bluesky-filter-test--with-temp-cache
    (let* ((provider (make-bluesky-filter-test-provider :caps '(decision)))
           (spec (bluesky-filter-validate-spec
                  '(:pre-filters (:exclude-replies t)
                    :questions ((:name keep :type bool :instructions "Keep?")))))
           (sig (bluesky-filter-rule-signature spec))
           (p-cached (bluesky-filter-test--make-post "at://cached" :text "Cached"))
           (p-reply (bluesky-filter-test--make-post "at://reply" :reply-p t :text "Reply"))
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
                    (list p-cached p-reply p-1 p-err-cb p-throw p-2 p-3)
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
            ;; Cache hit and pre-filter reject never called llm-decide-async
            (should-not (cl-some (lambda (s) (string-match-p "Text: Cached" s)) called-states))
            (should-not (cl-some (lambda (s) (string-match-p "Text: Reply" s)) called-states))
            (should (<= max-in-flight 2))
            ;; Input order preserved
            (should (equal (mapcar (lambda (pair) (plist-get (car pair) :uri)) results)
                           '("at://cached" "at://reply" "at://p1" "at://perr"
                             "at://pthrow" "at://p2" "at://p3")))
            ;; Verdicts & error isolation
            (should (eq (plist-get (cdr (nth 0 results)) :passed) t))
            (should (eq (plist-get (cdr (nth 1 results)) :stage) 'pre-filter))
            (should (eq (plist-get (cdr (nth 2 results)) :passed) t))
            (should (eq (plist-get (cdr (nth 3 results)) :stage) 'error))
            (should (eq (plist-get (cdr (nth 4 results)) :stage) 'error))
            (should (eq (plist-get (cdr (nth 5 results)) :passed) t))
            (should (eq (plist-get (cdr (nth 6 results)) :passed) t))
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
  (let* ((spec (bluesky-filter-validate-spec
                '(:pre-filters (:min-likes 10) :questions nil)))
         (p1 (bluesky-filter-test--make-post "at://1" :likes 15))
         (p2 (bluesky-filter-test--make-post "at://2" :likes 2))
         (p3 (bluesky-filter-test--make-post "at://3" :likes 20))
         (p4 (bluesky-filter-test--make-post "at://4" :likes 30))
         (p5 (bluesky-filter-test--make-post "at://5" :likes 40)))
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
                        "bsky.social" "me.test" '(:type timeline) spec)))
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
                       "bsky.social" "me.test" '(:type timeline) spec))))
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
                       "bsky.social" "me.test" '(:type timeline) spec))))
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
                       "bsky.social" "me.test" '(:type timeline) spec "same"))))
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
                       "bsky.social" "me.test" '(:type timeline) spec))))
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
                       "bsky.social" "me.test" '(:type timeline) spec))))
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
                        nil nil (list "at://1"))))
                 (uris (mapcar (lambda (pair) (plist-get (car pair) :uri))
                               (plist-get res :evaluated))))
            (should (= calls 2))
            (should (equal uris '("at://3")))
            (should (equal (plist-get res :cursor) "c3"))))))

    ;; 7. Defers disk cache save during multi-page backfill and flushes once at the end
    (bluesky-filter-test--with-temp-cache
      (let* ((provider (make-bluesky-filter-test-provider :caps '(decision)))
             (q-spec (bluesky-filter-validate-spec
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
            (should (file-exists-p bluesky-filter-cache-file))))))))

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
    (let* ((spec (bluesky-filter-validate-spec
                  '(:pre-filters (:min-likes 10) :questions nil)))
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
                                      '(:passed t :stage pre-filter :reason nil
                                        :summary "pre-filter pass" :scores nil))
                                (cons fail-post
                                      '(:passed nil :stage pre-filter :reason "likes=1 (< 10)"
                                        :summary "likes=1 (< 10)" :scores nil)))))))
                ((symbol-function 'pop-to-buffer) #'ignore))
        (unwind-protect
            (progn
              (setq root (bluesky-filter-open-spec
                          "High Signal"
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
                (should (equal (buffer-name) "*Bluesky Filter: High Signal*"))
                (should bluesky-filter-mode)
                (should (equal bluesky-feed-source '(:type timeline)))
                (should (eq (lookup-key bluesky-filter-mode-map (kbd "F"))
                            #'bluesky-filter-toggle-rejected))
                (should (= fetch-count 1))
                (let ((initial-text (buffer-string)))
                  (should (string-match-p "Passing post" initial-text))
                  (should-not (string-match-p "Rejected post" initial-text))
                  (should-not (string-match-p "\\[REJECTED\\]" initial-text)))
                ;; Toggle rejected visible via command (no re-fetch)
                (bluesky-filter-toggle-rejected)
                (should (= fetch-count 1))
                (let ((shown-text (buffer-string)))
                  (should (string-match-p "\\[PASS\\]" shown-text))
                  (should (string-match-p "Passing post" shown-text))
                  (should (string-match-p "\\[REJECTED\\] likes=1 (< 10)" shown-text))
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
                                              '(:passed t :stage pre-filter :reason nil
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
                                              '(:passed t :stage pre-filter :reason nil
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

(ert-deftest bluesky-filter-config-helpers-and-provider-resolution ()
  ;; Format config snippet
  (let* ((spec '(:pre-filters (:exclude-replies t) :questions nil))
         (snippet (bluesky-filter-format-config-snippet "My Feed" spec))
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
      (bluesky-filter-save-feed "My\nFeed\r\n" '(:pre-filters (:exclude-replies t) :questions nil))
      (should (eq saved-var 'bluesky-filter-feeds))
      (should (= (length saved-val) 2))
      (should (equal (plist-get (cdr (assoc "My Feed" saved-val)) :pre-filters)
                     '(:exclude-replies t)))))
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

(provide 'bluesky-filter-test)

;;; bluesky-filter-test.el ends here
