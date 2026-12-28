;;; bluesky-post-test.el --- Tests for Bluesky post composition -*- lexical-binding: t; -*-

;; Copyright (c) 2026  Andrew Hyatt <ahyatt@gmail.com>

;; Author: Andrew Hyatt <ahyatt@gmail.com>
;; Assisted-by: ChatGPT:chatgpt-5.5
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
(setq load-prefer-newer t)
(require 'bluesky-post)

(defun bluesky-post-test--facet-feature (facet)
  "Return FACET's first feature."
  (aref (plist-get facet :features) 0))

(defun bluesky-post-test--sample-post (&rest overrides)
  "Return a recent editable post plist with OVERRIDES merged in."
  (let ((post (list :uri "at://did:plc:user/app.bsky.feed.post/rkey1"
                    :cid "cid-original"
                    :indexedAt (format-time-string "%FT%TZ" (current-time) t)
                    :author (list :did "did:plc:user" :handle "user.test")
                    :record (list :$type "app.bsky.feed.post"
                                  :text "Original text"
                                  :createdAt "2026-12-18T12:00:00Z"))))
    (while overrides
      (setq post (plist-put post (pop overrides) (pop overrides))))
    post))

(ert-deftest bluesky-post-reply-context-is-read-only ()
  (let (compose-buffer)
    (cl-letf (((symbol-function 'pop-to-buffer)
               (lambda (buffer &rest _) (setq compose-buffer buffer))))
      (unwind-protect
          (progn
            (bluesky-post-compose
             :reply-to '(:author (:handle "alice.test" :displayName "Alice")
                                 :record (:text "Original post")))
            (with-current-buffer compose-buffer
              (let ((content-start (marker-position bluesky-post-content-start)))
                (dolist (position (list (point-min)
                                        (+ (point-min) 2)
                                        (1- content-start)))
                  (goto-char position)
                  (should-error (insert "x") :type 'text-read-only)
                  (should-error (delete-char 1) :type 'text-read-only))
                (goto-char content-start)
                (should-error (delete-char -1) :type 'text-read-only)
                (insert "My reply")
                (goto-char content-start)
                (insert "First: ")
                (delete-char 1)
                (should (equal (bluesky-post--content-string) "First: y reply"))
                (should (equal (buffer-substring-no-properties
                                (point-min) content-start)
                               (bluesky-post--reply-context bluesky-post-reply-to))))))
        (when (buffer-live-p compose-buffer)
          (kill-buffer compose-buffer))))))

(ert-deftest bluesky-post-character-count-uses-graphemes ()
  (should (= (bluesky-post--character-count (string ?e #x0301)) 1))
  (should (= (bluesky-post--character-count "🇺🇸") 1))
  (should (= (bluesky-post--character-count "👨‍👩‍👧‍👦") 1)))

(ert-deftest bluesky-post-rich-text-does-not-duplicate-markdown-url-label ()
  (with-temp-buffer
    (bluesky-post-mode)
    (setq-local bluesky-post-source-format 'markdown)
    (insert "[https://example.com](https://example.com)")
    (let ((rich (bluesky-post--rich-text)))
      (should (equal (plist-get rich :text) "https://example.com"))
      (should (= (length (plist-get rich :facets)) 1)))))

(ert-deftest bluesky-post-rich-text-facets-plain-org-links ()
  (with-temp-buffer
    (bluesky-post-mode)
    (setq-local bluesky-post-source-format 'org)
    (insert "[[https://example.com]]")
    (let ((rich (bluesky-post--rich-text)))
      (should (equal (plist-get rich :text) "https://example.com"))
      (should (= (length (plist-get rich :facets)) 1)))))

(ert-deftest bluesky-post-rich-text-facets-hashtags ()
  (with-temp-buffer
    (bluesky-post-mode)
    (insert "é #emacs")
    (let* ((rich (bluesky-post--rich-text))
           (facets (plist-get rich :facets))
           (facet (aref facets 0))
           (index (plist-get facet :index))
           (feature (bluesky-post-test--facet-feature facet)))
      (should (equal (plist-get rich :text) "é #emacs"))
      (should (= (length facets) 1))
      (should (equal (plist-get feature :$type)
                     "app.bsky.richtext.facet#tag"))
      (should (equal (plist-get feature :tag) "emacs"))
      (should (= (plist-get index :byteStart) 3))
      (should (= (plist-get index :byteEnd) 9)))))

(ert-deftest bluesky-post-rich-text-ignores-hashtags-inside-urls ()
  (with-temp-buffer
    (bluesky-post-mode)
    (insert "https://example.com/#frag #emacs")
    (let* ((rich (bluesky-post--rich-text))
           (facets (plist-get rich :facets))
           (link (bluesky-post-test--facet-feature (aref facets 0)))
           (tag (bluesky-post-test--facet-feature (aref facets 1))))
      (should (= (length facets) 2))
      (should (equal (plist-get link :$type)
                     "app.bsky.richtext.facet#link"))
      (should (equal (plist-get tag :$type)
                     "app.bsky.richtext.facet#tag"))
      (should (equal (plist-get tag :tag) "emacs")))))

(ert-deftest bluesky-post-rich-text-facets-double-hash-tags ()
  (with-temp-buffer
    (bluesky-post-mode)
    (insert "##topic")
    (let* ((rich (bluesky-post--rich-text))
           (facet (aref (plist-get rich :facets) 0))
           (feature (bluesky-post-test--facet-feature facet)))
      (should (equal (plist-get feature :tag) "#topic")))))

(ert-deftest bluesky-post-rich-text-detects-unsupported-markdown-formatting ()
  (should (equal (bluesky-post--unsupported-formatting-markers
                  "**bold** *italic* `code`" 'markdown)
                 '("bold" "italic" "code"))))

(ert-deftest bluesky-post-rich-text-detects-unsupported-org-formatting ()
  (should (equal (bluesky-post--unsupported-formatting-markers
                  "*bold* /italic/ _under_ +strike+ =verb= ~code~" 'org)
                 '("bold" "italic" "underline" "strikethrough"
                   "verbatim" "code"))))

(ert-deftest bluesky-post-rich-text-keeps-unsupported-formatting-literal ()
  (with-temp-buffer
    (bluesky-post-mode)
    (setq-local bluesky-post-source-format 'markdown)
    (insert "**bold** [Example](https://example.com)")
    (let ((rich (bluesky-post--rich-text)))
      (should (equal (plist-get rich :text) "**bold** Example"))
      (should (= (length (plist-get rich :facets)) 1)))))

(ert-deftest bluesky-post-media-embed-builds-images ()
  (let* ((blob-a (list :$type "blob" :ref "a" :mimeType "image/png" :size 10))
         (blob-b (list :$type "blob" :ref "b" :mimeType "image/png" :size 20))
         (media (list (list :kind 'image :alt "first" :aspectRatio
                            (list :width 10 :height 5))
                      (list :kind 'image :alt "second")))
         (embed (bluesky-post--uploaded-media-embed media
                                                    (list blob-a blob-b)))
         (images (plist-get embed :images)))
    (should (equal (plist-get embed :$type) "app.bsky.embed.images"))
    (should (= (length images) 2))
    (should (equal (plist-get (aref images 0) :image) blob-a))
    (should (equal (plist-get (aref images 0) :alt) "first"))
    (should (equal (plist-get (aref images 0) :aspectRatio)
                   (list :width 10 :height 5)))
    (should (equal (plist-get (aref images 1) :image) blob-b))))

(ert-deftest bluesky-post-media-embed-builds-video ()
  (let* ((blob (list :$type "blob" :ref "video" :mimeType "video/mp4" :size 10))
         (media (list (list :kind 'video :alt "clip")))
         (embed (bluesky-post--uploaded-media-embed media (list blob))))
    (should (equal (plist-get embed :$type) "app.bsky.embed.video"))
    (should (equal (plist-get embed :video) blob))
    (should (equal (plist-get embed :alt) "clip"))))

(ert-deftest bluesky-post-image-aspect-ratio-is-best-effort ()
  (let ((original-fboundp (symbol-function 'fboundp)))
    (cl-letf (((symbol-function 'fboundp)
               (lambda (symbol)
                 (and (not (eq symbol 'image-size))
                      (funcall original-fboundp symbol)))))
      (should-not (bluesky-post--image-aspect-ratio "/tmp/image.png")))))

(ert-deftest bluesky-post-submit-text-builds-and-submits-post ()
  (let (create-args)
    (cl-letf (((symbol-function 'bluesky-conn-create-post)
               (lambda (&rest args)
                 (setq create-args args)
                 (futur-done (list :uri "at://did/app.bsky.feed.post/rkey"
                                   :cid "cid")))))
      (should
       (equal
        (futur-blocking-wait-to-get-result
         (bluesky-post-submit-text
          "[Example](https://example.com) #emacs"
          :host "bsky.social"
          :session (list :handle "user.test")
          :source-format 'markdown))
        (list :uri "at://did/app.bsky.feed.post/rkey"
              :cid "cid")))
      (should (equal (nth 0 create-args) "bsky.social"))
      (should (equal (nth 1 create-args) "user.test"))
      (should (equal (nth 2 create-args) "app.bsky.feed.post"))
      (let* ((record (nth 3 create-args))
             (facets (plist-get record :facets)))
        (should (equal (plist-get record :text) "Example #emacs"))
        (should (= (length facets) 2))))))

(ert-deftest bluesky-post-submit-text-signals-too-long ()
  (let* ((bluesky-post-character-limit 3)
         (err (should-error
               (bluesky-post-submit-text
                "abcd"
                :host "bsky.social"
                :session (list :handle "user.test"))
               :type 'bluesky-post-text-too-long))
         (data (cdr err)))
    (should (equal (car data)
                   "Post exceeds Bluesky length limits: 4/3 chars, 4/3000 bytes"))
    (should (= (plist-get (cdr data) :characters) 4))
    (should (= (plist-get (cdr data) :character-limit) 3))
    (should (= (plist-get (cdr data) :bytes) 4))
    (should (= (plist-get (cdr data) :byte-limit) 3000))))

(ert-deftest bluesky-post-commands-are-mode-scoped ()
  (dolist (command '(bluesky-post-cycle-format
                     bluesky-post-cycle-reply-policy
                     bluesky-post-toggle-embedding
                     bluesky-post-add-media
                     bluesky-post-clear-media
                     bluesky-post-submit
                     bluesky-post-cancel))
    (should (equal (command-modes command) '(bluesky-post-mode)))))

(ert-deftest bluesky-post-edit-time-remaining-and-format ()
  (let* ((indexed "2026-12-18T12:00:00Z")
         (post (list :indexedAt indexed))
         (base (date-to-time indexed)))
    (should (= (bluesky-post-edit-time-remaining post (time-add base 60)) 240.0))
    (should (= (bluesky-post-edit-time-remaining post (time-add base 300)) 0.0))
    (should (= (bluesky-post-edit-time-remaining post (time-add base 350)) 0.0))
    ;; Future indexedAt is clamped to the 5-minute window.
    (should (= (bluesky-post-edit-time-remaining post (time-subtract base 10)) 300.0))
    ;; Missing or invalid indexedAt yields 0.
    (should (= (bluesky-post-edit-time-remaining (list :indexedAt nil) base) 0.0))
    (should (= (bluesky-post-edit-time-remaining (list :indexedAt "not-a-date") base) 0.0))
    (should (equal (bluesky-post--format-edit-time-remaining 300.0) "5:00"))
    (should (equal (bluesky-post--format-edit-time-remaining 65.0) "1:05"))
    (should (equal (bluesky-post--format-edit-time-remaining 0.1) "0:01"))
    (should (equal (bluesky-post--format-edit-time-remaining 0.0) "0:00"))))

(ert-deftest bluesky-post-edit-eligibility-enforces-bluesky-rules ()
  (let* ((indexed "2026-12-18T12:00:00Z")
         (base (date-to-time indexed))
         (within (time-add base 120))
         (expired (time-add base 301))
         (session (list :did "did:plc:user" :handle "user.test"))
         (post (bluesky-post-test--sample-post :indexedAt indexed)))
    (should (bluesky-post-editable-p post session within))
    (should-not (bluesky-post-edit-ineligible-reason post session within))
    ;; Other author blocked.
    (should (equal (bluesky-post-edit-ineligible-reason
                    (bluesky-post-test--sample-post
                     :indexedAt indexed
                     :author (list :did "did:plc:other" :handle "other.test"))
                    session within)
                   "You can only edit your own posts"))
    ;; Handle fallback works when DIDs are absent.
    (should (bluesky-post-editable-p
             (bluesky-post-test--sample-post
              :indexedAt indexed
              :author (list :handle "USER.TEST"))
             (list :handle "user.test")
             within))
    ;; Already edited blocked.
    (should (equal (bluesky-post-edit-ineligible-reason
                    (bluesky-post-test--sample-post
                     :indexedAt indexed
                     :editedAt "2026-12-18T12:01:00Z")
                    session within)
                   "This post has already been edited"))
    ;; Expired window blocked.
    (should (equal (bluesky-post-edit-ineligible-reason post session expired)
                   "The 5-minute edit window for this post has expired"))
    ;; Missing URI or CID blocked.
    (should (string-match-p "URI and CID"
                            (bluesky-post-edit-ineligible-reason
                             (bluesky-post-test--sample-post
                              :indexedAt indexed
                              :cid nil)
                             session within)))
    ;; Non-post collection URI blocked.
    (should (equal (bluesky-post-edit-ineligible-reason
                    (bluesky-post-test--sample-post
                     :indexedAt indexed
                     :uri "at://did:plc:user/app.bsky.feed.like/rkey1")
                    session within)
                   "Only Bluesky posts can be edited"))))

(ert-deftest bluesky-post-editable-text-expands-shortened-links ()
  (let* ((record (list :text "é see example.com/long..."
                       :facets (vector
                                (list :index (list :byteStart 7 :byteEnd 26)
                                      :features (vector
                                                 (list :$type "app.bsky.richtext.facet#link"
                                                       :uri "https://example.com/long/path"))))))
         (plain-label (list :text "read docs"
                            :facets (vector
                                     (list :index (list :byteStart 5 :byteEnd 9)
                                           :features (vector
                                                      (list :$type "app.bsky.richtext.facet#link"
                                                            :uri "https://example.com/docs")))))))
    (should (equal (bluesky-post--editable-text record)
                   "é see https://example.com/long/path"))
    (should (equal (bluesky-post--editable-text plain-label)
                   "read docs"))))

(ert-deftest bluesky-post-updated-record-preserves-non-text-fields ()
  (let* ((embed (list :$type "app.bsky.embed.images" :images []))
         (reply (list :root (list :uri "at://r" :cid "c1")
                      :parent (list :uri "at://p" :cid "c2")))
         (labels (list :$type "com.atproto.label.defs#selfLabels"
                       :values (vector (list :val "spoiler"))))
         (original (list :$type "app.bsky.feed.post"
                         :text "Before"
                         :facets (vector (bluesky-post--tag-facet 0 6 "old"))
                         :createdAt "2026-12-18T12:00:00Z"
                         :langs (vector "en")
                         :reply reply
                         :embed embed
                         :labels labels
                         :customField "keep-me"))
         (new-facets (vector (bluesky-post--tag-facet 0 6 "emacs")))
         (with-facets (bluesky-post--updated-record original "#emacs" new-facets))
         (without-facets (bluesky-post--updated-record original "Plain" nil)))
    ;; Original plist is not mutated.
    (should (equal (plist-get original :text) "Before"))
    ;; Updated with facets preserves all other fields verbatim.
    (should (equal (plist-get with-facets :text) "#emacs"))
    (should (equal (plist-get with-facets :facets) new-facets))
    (should (equal (plist-get with-facets :$type) "app.bsky.feed.post"))
    (should (equal (plist-get with-facets :createdAt) "2026-12-18T12:00:00Z"))
    (should (equal (plist-get with-facets :langs) (vector "en")))
    (should (equal (plist-get with-facets :reply) reply))
    (should (equal (plist-get with-facets :embed) embed))
    (should (equal (plist-get with-facets :labels) labels))
    (should (equal (plist-get with-facets :customField) "keep-me"))
    ;; Updated without facets removes :facets key completely.
    (should (equal (plist-get without-facets :text) "Plain"))
    (should-not (plist-member without-facets :facets))
    (should (equal (plist-get without-facets :embed) embed))))

(ert-deftest bluesky-post-edit-buffer-setup-and-disabled-controls ()
  (let ((post (bluesky-post-test--sample-post))
        (session (list :did "did:plc:user" :handle "user.test"))
        edit-buffer
        timer)
    (cl-letf (((symbol-function 'pop-to-buffer)
               (lambda (buffer &rest _) (setq edit-buffer buffer))))
      (unwind-protect
          (progn
            (bluesky-post-edit post :host "bsky.social" :session session)
            (should (buffer-live-p edit-buffer))
            (with-current-buffer edit-buffer
              (should (equal (bluesky-post--content-string) "Original text"))
              (should-not (buffer-modified-p))
              (setq timer bluesky-post--edit-timer)
              (should (timerp timer))
              (should (memq timer timer-list))
              (let ((header (bluesky-post--header-line)))
                (should (string-match-p "C-c C-c Save" header))
                (should (string-match-p "left" header))
                (should-not (string-match-p "Replies:" header))
                (should-not (string-match-p "Embeds:" header))
                (should-not (string-match-p "Media:" header)))
              ;; Expired header shows 0:00 left and Expired once.
              (let ((bluesky-post-edit-post
                     (bluesky-post-test--sample-post
                      :indexedAt "2020-01-01T00:00:00Z")))
                (let ((expired-header (bluesky-post--header-line)))
                  (should (string-match-p "0:00 left" expired-header))
                  (should (string-match-p "Expired" expired-header))
                  (should (= (length (split-string expired-header "Expired")) 2))))
              ;; Create-only controls are rejected in edit mode.
              (should-error (bluesky-post-cycle-reply-policy) :type 'user-error)
              (should-error (bluesky-post-toggle-embedding) :type 'user-error)
              (should-error (bluesky-post-add-media "/tmp/a.png" "alt") :type 'user-error)
              (should-error (bluesky-post-clear-media) :type 'user-error)))
        (when (buffer-live-p edit-buffer)
          (kill-buffer edit-buffer)))
      ;; Killing buffer cancels countdown timer.
      (should-not (memq timer timer-list)))))

(ert-deftest bluesky-post-submit-edit-future-writes-and-confirms-on-appview ()
  (let* ((post (bluesky-post-test--sample-post))
         (session (list :did "did:plc:user" :handle "user.test"))
         (pds-record (list :$type "app.bsky.feed.post"
                           :text "Original text"
                           :createdAt "2026-12-18T12:00:00Z"
                           :langs (vector "en")))
         (bluesky-post-edit-confirm-attempts 3)
         (bluesky-post--edit-confirm-interval 0.01)
         put-args
         (poll-count 0))
    (cl-letf (((symbol-function 'bluesky-conn-get-record)
               (lambda (_host _handle _uri)
                 (futur-done (list :uri (plist-get post :uri)
                                   :cid "cid-original"
                                   :value pds-record))))
              ((symbol-function 'bluesky-conn-put-record)
               (lambda (&rest args)
                 (setq put-args args)
                 (futur-done (list :uri (plist-get post :uri)
                                   :cid "cid-edited"))))
              ((symbol-function 'bluesky-conn-get-posts)
               (lambda (_host _handle _uris)
                 (setq poll-count (1+ poll-count))
                 (futur-done
                  (list :posts
                        (vector (list :uri (plist-get post :uri)
                                      :cid (if (= poll-count 1)
                                               "cid-original"
                                             "cid-edited"))))))))
      (with-temp-buffer
        (bluesky-post-mode)
        (setq-local bluesky-post-host "bsky.social")
        (setq-local bluesky-post-session session)
        (setq-local bluesky-post-edit-post post)
        (setq-local bluesky-post-edit-initial-text "Original text")
        (insert "Edited text #emacs")
        (let ((result (futur-blocking-wait-to-get-result
                       (bluesky-post--submit-edit-future))))
          (should (eq (plist-get result :confirmed) t))
          (should (equal (plist-get result :cid) "cid-edited"))
          (should (= poll-count 2))
          (should (equal (nth 0 put-args) "bsky.social"))
          (should (equal (nth 1 put-args) "user.test"))
          (should (equal (nth 2 put-args) (plist-get post :uri)))
          (should (equal (nth 4 put-args) "cid-original"))
          (let ((written (nth 3 put-args)))
            (should (equal (plist-get written :text) "Edited text #emacs"))
            (should (= (length (plist-get written :facets)) 1))
            (should (equal (plist-get written :createdAt) "2026-12-18T12:00:00Z"))
            (should (equal (plist-get written :langs) (vector "en")))))))))

(ert-deftest bluesky-post-submit-edit-future-reports-unconfirmed-appview ()
  (let* ((post (bluesky-post-test--sample-post))
         (session (list :did "did:plc:user" :handle "user.test"))
         (bluesky-post-edit-confirm-attempts 2)
         (bluesky-post--edit-confirm-interval 0.01)
         (poll-count 0))
    (cl-letf (((symbol-function 'bluesky-conn-get-record)
               (lambda (_host _handle _uri)
                 (futur-done (list :cid "cid-original"
                                   :value (plist-get post :record)))))
              ((symbol-function 'bluesky-conn-put-record)
               (lambda (&rest _args)
                 (futur-done (list :uri (plist-get post :uri)
                                   :cid "cid-edited"))))
              ((symbol-function 'bluesky-conn-get-posts)
               (lambda (_host _handle _uris)
                 (setq poll-count (1+ poll-count))
                 (if (= poll-count 1)
                     (futur-failed '(bluesky-api-error (:error "Transient")))
                   (futur-done (list :posts (vector (list :cid "cid-original"))))))))
      (with-temp-buffer
        (bluesky-post-mode)
        (setq-local bluesky-post-host "bsky.social")
        (setq-local bluesky-post-session session)
        (setq-local bluesky-post-edit-post post)
        (insert "Edited text")
        (let ((result (futur-blocking-wait-to-get-result
                       (bluesky-post--submit-edit-future))))
          (should-not (plist-get result :confirmed))
          (should (equal (plist-get result :cid) "cid-edited"))
          (should (= poll-count 2)))))))

(ert-deftest bluesky-post-submit-edit-future-detects-cid-mismatch-and-invalid-swap ()
  (let* ((post (bluesky-post-test--sample-post))
         (session (list :did "did:plc:user" :handle "user.test"))
         put-called)
    ;; CID mismatch from getRecord aborts before putRecord.
    (cl-letf (((symbol-function 'bluesky-conn-get-record)
               (lambda (_host _handle _uri)
                 (futur-done (list :cid "cid-changed-elsewhere"
                                   :value (plist-get post :record)))))
              ((symbol-function 'bluesky-conn-put-record)
               (lambda (&rest _args)
                 (setq put-called t)
                 (futur-done nil))))
      (with-temp-buffer
        (bluesky-post-mode)
        (setq-local bluesky-post-host "bsky.social")
        (setq-local bluesky-post-session session)
        (setq-local bluesky-post-edit-post post)
        (insert "Edited text")
        (should-error
         (futur-blocking-wait-to-get-result
          (bluesky-post--submit-edit-future))
         :type 'bluesky-post-edit-conflict)
        (should-not put-called)))
    ;; InvalidSwap from putRecord maps to bluesky-post-edit-conflict.
    (cl-letf (((symbol-function 'bluesky-conn-get-record)
               (lambda (_host _handle _uri)
                 (futur-done (list :cid "cid-original"
                                   :value (plist-get post :record)))))
              ((symbol-function 'bluesky-conn-put-record)
               (lambda (&rest _args)
                 (futur-failed '(bluesky-api-error (:error "InvalidSwap"
                                                           :message "Record was at cid-other"))))))
      (with-temp-buffer
        (bluesky-post-mode)
        (setq-local bluesky-post-host "bsky.social")
        (setq-local bluesky-post-session session)
        (setq-local bluesky-post-edit-post post)
        (insert "Edited text")
        (should-error
         (futur-blocking-wait-to-get-result
          (bluesky-post--submit-edit-future))
         :type 'bluesky-post-edit-conflict)))
    ;; Unexpected record $type from getRecord aborts before putRecord.
    (let (put-called-wrong-type)
      (cl-letf (((symbol-function 'bluesky-conn-get-record)
                 (lambda (_host _handle _uri)
                   (futur-done (list :cid "cid-original"
                                     :value (list :$type "app.bsky.feed.like")))))
                ((symbol-function 'bluesky-conn-put-record)
                 (lambda (&rest _args)
                   (setq put-called-wrong-type t)
                   (futur-done nil))))
        (with-temp-buffer
          (bluesky-post-mode)
          (setq-local bluesky-post-host "bsky.social")
          (setq-local bluesky-post-session session)
          (setq-local bluesky-post-edit-post post)
          (insert "Edited text")
          (should-error
           (futur-blocking-wait-to-get-result
            (bluesky-post--submit-edit-future))
           :type 'bluesky-post-edit-conflict)
          (should-not put-called-wrong-type))))))

(ert-deftest bluesky-post-submit-edit-validates-and-warns-when-unconfirmed ()
  (let* ((post (bluesky-post-test--sample-post))
         (session (list :did "did:plc:user" :handle "user.test"))
         (warned nil)
         (refreshed nil))
    ;; Unchanged plain text is rejected.
    (with-temp-buffer
      (bluesky-post-mode)
      (setq-local bluesky-post-host "bsky.social")
      (setq-local bluesky-post-session session)
      (setq-local bluesky-post-edit-post post)
      (setq-local bluesky-post-edit-initial-text "Original text")
      (insert "Original text")
      (should-error (bluesky-post-submit) :type 'user-error))
    ;; Expired post is rejected at submit time.
    (with-temp-buffer
      (bluesky-post-mode)
      (setq-local bluesky-post-host "bsky.social")
      (setq-local bluesky-post-session session)
      (setq-local bluesky-post-edit-post
                  (bluesky-post-test--sample-post
                   :indexedAt "2020-01-01T00:00:00Z"))
      (setq-local bluesky-post-edit-initial-text "Original text")
      (insert "Changed text")
      (should-error (bluesky-post-submit) :type 'user-error))
    ;; Unconfirmed edit warns, kills buffer, and refreshes source buffer.
    (let ((buf (generate-new-buffer "*Bluesky Edit Test*"))
          (src (generate-new-buffer "*Bluesky Source Test*")))
      (unwind-protect
          (cl-letf (((symbol-function 'bluesky-post--submit-edit-future)
                     (lambda ()
                       (futur-done (list :confirmed nil :cid "cid-edited"))))
                    ((symbol-function 'display-warning)
                     (lambda (_type msg &rest _)
                       (setq warned msg)))
                    ((symbol-function 'bluesky-post--refresh-source-buffer)
                     (lambda (buffer)
                       (setq refreshed buffer))))
            (futur-blocking-wait-to-get-result
             (with-current-buffer buf
               (bluesky-post-mode)
               (setq-local bluesky-post-host "bsky.social")
               (setq-local bluesky-post-session session)
               (setq-local bluesky-post-source-buffer src)
               (setq-local bluesky-post-edit-post post)
               (setq-local bluesky-post-edit-initial-text "Original text")
               (insert "Updated text")
               (bluesky-post-submit)))
            (should (stringp warned))
            (should (string-match-p "AppView" warned))
            (should (eq refreshed src))
            (should-not (buffer-live-p buf)))
        (when (buffer-live-p buf) (kill-buffer buf))
        (when (buffer-live-p src) (kill-buffer src))))))

(provide 'bluesky-post-test)

;;; bluesky-post-test.el ends here
