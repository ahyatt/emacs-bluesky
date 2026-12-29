;;; bluesky-ui-test.el --- Tests for Bluesky UI helpers -*- lexical-binding: t; -*-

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
(require 'cl-lib)
(setq load-prefer-newer t)
(require 'bluesky-ui)

(defun bluesky-ui-test--post (uri text)
  "Return a minimal post view with URI and TEXT."
  (list :uri uri
        :cid (concat uri "-cid")
        :author (list :did "did:plc:author"
                      :handle "author.test"
                      :displayName "Author")
        :record (list :text text :createdAt "2026-05-20T00:00:00Z")))

(defun bluesky-ui-test--record-view (uri text)
  "Return a minimal embedded record view with URI and TEXT."
  (list :$type "app.bsky.embed.record#viewRecord"
        :uri uri
        :cid (concat uri "-cid")
        :author (list :did "did:plc:quoted"
                      :handle "quoted.test"
                      :displayName "Quoted")
        :value (list :text text
                     :createdAt "2026-05-20T00:00:00Z")))

(defun bluesky-ui-test--render-string (node)
  "Render NODE into a temp buffer and return its text."
  (with-temp-buffer
    (vui-render node (current-buffer))
    (buffer-substring-no-properties (point-min) (point-max))))

(ert-deftest bluesky-ui-rerender-preserves-point-after-hook ()
  (with-temp-buffer
    (insert "one\ntwo\nthree\n")
    (goto-char 6)
    (let ((original-point (point))
          (hook-ran nil)
          (vui--root-instance :root))
      (setq-local bluesky-ui-after-rerender-hook
                  (list (lambda ()
                          (setq hook-ran t)
                          (goto-char (point-min)))))
      (cl-letf (((symbol-function 'vui-rerender)
                 (lambda (_root)
                   (erase-buffer)
                   (insert "one\ntwo\nthree\n")
                   (goto-char original-point))))
        (bluesky-ui--rerender-preserving-position))
      (should hook-ran)
      (should (= (point) original-point)))))

(vui-defcomponent bluesky-ui-test--image-feed ()
  :render
  (apply #'vui-vstack
         (bluesky-ui--async-image-node "test-image" "unused")
         (cl-loop for i below 80
                  collect (vui-text (format "Stable line %02d" i)))))

(ert-deftest bluesky-ui-image-load-preserves-visible-content ()
  (save-window-excursion
    (let ((buffer (generate-new-buffer " *bluesky-image-test*"))
          (bluesky-ui--image-cache (make-hash-table :test 'equal))
          (bluesky-ui-render-images t)
          root)
      (unwind-protect
          (progn
            ;; A loading entry avoids starting any network requests.
            (bluesky-ui--image-entry-put "test-image" :status 'loading)
            (setq root (vui-mount
                        (vui-component 'bluesky-ui-test--image-feed)
                        (buffer-name buffer)))
            (setq-local vui--root-instance root)
            (goto-char (point-min))
            (search-forward "Stable line 20")
            (beginning-of-line)
            (set-window-start nil (point))
            (forward-line 2)
            (forward-char 4)
            (let ((old-point (point))
                  (old-start (window-start))
                  (hook-point nil))
              ;; Hooks must see VUI's restored position, and may move point.
              (setq-local bluesky-ui-after-rerender-hook
                          (list (lambda ()
                                  (setq hook-point (point))
                                  (goto-char (point-min)))))
              (bluesky-ui--image-entry-put
               "test-image" :status 'ready
               :image '(image :type svg
                              :data "<svg xmlns='http://www.w3.org/2000/svg' width='1' height='1'/>"))
              (bluesky-ui--image-rerender-buffers (list buffer))
              ;; The seven-character placeholder became one image character.
              (should (= (point) (- old-point 6)))
              (should (= hook-point (point)))
              (should (= (window-start) (- old-start 6)))
              (should (looking-at "le line 22"))))
        (kill-buffer buffer)))))

(ert-deftest bluesky-ui-thumbnails-share-size-limits ()
  (with-temp-buffer
    (let* ((bluesky-ui--image-cache (make-hash-table :test 'equal))
           (bluesky-ui-render-images t)
           (bluesky-image-max-width 250)
           (image '(image :type svg
                          :data "<svg xmlns='http://www.w3.org/2000/svg' width='200' height='1800'/>"))
           (media (list :$type "app.bsky.embed.images#view"
                        :images (vector (list :thumb "local-image")))))
      (bluesky-ui--image-entry-put "local-image" :status 'ready :image image)
      (cl-letf (((symbol-function 'bluesky-ui--thumbnail-max-height)
                 (lambda () 180)))
        (dolist (node (list
                      (bluesky-ui-embed-body nil media nil)
                      (bluesky-ui-embed-body
                       nil (list :$type "app.bsky.embed.images"
                                 :images (vector (list :image "local-image"))) nil)
                      (bluesky-ui-embed-body
                       nil (list :$type "app.bsky.embed.recordWithMedia#view"
                                 :media media) nil)
                      (bluesky-ui-video (list :thumbnail "local-image"))
                      (bluesky-ui-external nil (list :thumb "local-image") nil)))
          (with-temp-buffer
            (vui-render node (current-buffer))
            (let ((spec (get-text-property (point-min) 'display)))
              (should (eq (car spec) 'image))
              (should (= (plist-get (cdr spec) :max-width) 250))
              (should (= (plist-get (cdr spec) :max-height) 180)))))
        ;; Avatar dimensions and the shared cached image remain independent.
        (with-temp-buffer
          (vui-render (bluesky-ui-author (list :avatar "local-image"))
                      (current-buffer))
          (let ((spec (get-text-property (point-min) 'display)))
            (should (equal (plist-get (cdr spec) :height) '(1.2 . em)))
            (should (eq (plist-get (cdr spec) :ascent) 'center))
            (should-not (plist-member (cdr spec) :max-height))))
        (should-not (plist-member (cdr image) :max-height))))))

(ert-deftest bluesky-ui-thumbnail-height-uses-smallest-window ()
  (let ((bluesky-image-max-height 0.4))
    (cl-letf (((symbol-function 'get-buffer-window-list)
               (lambda (&rest _) '(small large)))
              ((symbol-function 'window-body-height)
               (lambda (window &optional _pixels)
                 (if (eq window 'small) 400 900))))
      (should (= (bluesky-ui--thumbnail-max-height) 160)))
    ;; Before the buffer is displayed, size for the destination window.
    (cl-letf (((symbol-function 'get-buffer-window-list) (lambda (&rest _) nil))
              ((symbol-function 'window-body-height)
               (lambda (window &optional _pixels)
                 (should (eq window (selected-window)))
                 500)))
      (should (= (bluesky-ui--thumbnail-max-height) 200)))))

(ert-deftest bluesky-ui-thumbnail-resize-rerenders-only-on-height-change ()
  (with-temp-buffer
    (let ((bluesky-ui--thumbnail-height 180)
          (vui--root-instance :root)
          (height 180)
          (renders 0))
      (cl-letf (((symbol-function 'bluesky-ui--thumbnail-max-height)
                 (lambda () height))
                ((symbol-function 'bluesky-ui--rerender-preserving-position)
                 (lambda ()
                   (cl-incf renders)
                   (setq bluesky-ui--thumbnail-height height))))
        (bluesky-ui--resize-thumbnails nil)
        (should (zerop renders))
        (setq height 120)
        (bluesky-ui--resize-thumbnails nil)
        (should (= renders 1))
        (bluesky-ui--resize-thumbnails nil)
        (should (= renders 1))))))

(ert-deftest bluesky-ui-thread-depth-does-not-render-quote-label ()
  (let ((rendered (bluesky-ui-test--render-string
                   (bluesky-ui-post nil
                                    (bluesky-ui-test--post
                                     "at://did/reply/post"
                                     "nested reply")
                                    nil
                                    1))))
    (should (string-match-p "nested reply" rendered))
    (should-not (string-match-p "Quoted post" rendered))))

(ert-deftest bluesky-ui-thread-depth-sets-line-prefix ()
  (with-temp-buffer
    (vui-render
     (bluesky-ui-post nil
                      (bluesky-ui-test--post
                       "at://did/reply/post"
                       "first paragraph\n\nsecond paragraph")
                      nil
                      2)
     (current-buffer))
    (let ((expected (bluesky-ui--thread-prefix 2)))
      (should expected)
      (goto-char (point-min))
      (search-forward "first paragraph")
      (should (equal (get-text-property (match-beginning 0) 'line-prefix)
                     expected))
      (search-forward "second paragraph")
      (should (equal (get-text-property (match-beginning 0) 'line-prefix)
                     expected)))))

(ert-deftest bluesky-ui-post-sets-thread-fold-properties ()
  (with-temp-buffer
    (vui-render
     (bluesky-ui-post nil
                      (bluesky-ui-test--post
                       "at://did/reply/post"
                       "nested reply")
                      "item-1"
                      2)
     (current-buffer))
    (goto-char (point-min))
    (search-forward "nested reply")
    (should (equal (get-text-property (match-beginning 0)
                                      'bluesky-item-id)
                   "item-1"))
    (should (equal (get-text-property (match-beginning 0)
                                      'bluesky-thread-block-id)
                   "item-1"))
    (should (= (get-text-property (match-beginning 0)
                                  'bluesky-thread-depth)
               2))))

(ert-deftest bluesky-ui-quoted-post-keeps-containing-fold-block ()
  (with-temp-buffer
    (vui-render
     (let ((bluesky-ui--item-id "parent")
           (bluesky-ui--thread-block-id "parent"))
       (bluesky-ui-quoted-post
        nil
        (bluesky-ui-test--post "at://did/quote/post" "embedded quote")
        0))
     (current-buffer))
    (goto-char (point-min))
    (search-forward "embedded quote")
    (should (equal (get-text-property (match-beginning 0)
                                      'bluesky-thread-block-id)
                   "parent"))
    (should-not (equal (get-text-property (match-beginning 0)
                                          'bluesky-item-id)
                       "parent"))))

(ert-deftest bluesky-ui-quoted-post-renders-quote-label ()
  (let ((rendered (bluesky-ui-test--render-string
                   (let ((bluesky-ui--item-id "parent"))
                     (bluesky-ui-quoted-post
                      nil
                      (bluesky-ui-test--post
                       "at://did/quote/post"
                       "embedded quote")
                      0)))))
    (should (string-match-p "embedded quote" rendered))
    (should (string-match-p "Quoted post" rendered))))

(ert-deftest bluesky-ui-relative-time-handles-missing-time ()
  (should (equal (bluesky-ui-relative-time nil) "unknown time")))

(ert-deftest bluesky-ui-relative-time-uses-human-singulars ()
  (cl-letf (((symbol-function 'current-time)
             (lambda () (date-to-time "2026-05-21T00:00:00Z"))))
    (should (equal (bluesky-ui-relative-time "2026-05-20T23:59:00Z")
                   "1 minute ago"))
    (should (equal (bluesky-ui-relative-time "2026-05-20T23:00:00Z")
                   "1 hour ago"))
    (should (equal (bluesky-ui-relative-time "2026-05-20T00:00:00Z")
                   "yesterday"))))

(ert-deftest bluesky-ui-notification-omits-raw-subject-uri ()
  (let ((rendered
         (bluesky-ui-test--render-string
          (bluesky-ui-notification
           nil
           (list :author (list :handle "liker.test" :displayName "Liker")
                 :reason "like"
                 :reasonSubject "at://did:plc:me/app.bsky.feed.post/one"
                 :indexedAt "2026-05-20T00:00:00Z"
                 :isRead t)))))
    (should (string-match-p "Liker @liker.test liked your post" rendered))
    (should-not (string-match-p "Subject:" rendered))
    (should-not (string-match-p "at://" rendered))))

(ert-deftest bluesky-ui-post-can-omit-leading-separator ()
  (let ((rendered
         (bluesky-ui-test--render-string
          (bluesky-ui-post nil
                           (bluesky-ui-test--post
                            "at://did:plc:me/app.bsky.feed.post/one"
                            "the liked post")
                           nil nil t))))
    (should (string-match-p "the liked post" rendered))
    (should-not (string-match-p "---" rendered))))

(ert-deftest bluesky-ui-blocked-post-renders-placeholder ()
  (let* ((post (list :$type "app.bsky.feed.defs#blockedPost"
                     :uri "at://did/blocked/post"
                     :author (list :did "did:plc:blocked")))
         (rendered (bluesky-ui-test--render-string
                    (bluesky-ui-post nil post))))
    (should (string-match-p "\\[blocked post\\]" rendered))))

(ert-deftest bluesky-ui-post-stats-render-before-quoted-record ()
  (let* ((quote (bluesky-ui-test--record-view
                 "at://did/quote/post"
                 "quoted child"))
         (post (append
                (bluesky-ui-test--post "at://did/root/post" "parent text")
                (list :replyCount 1
                      :repostCount 2
                      :quoteCount 3
                      :likeCount 4
                      :embed (list :$type "app.bsky.embed.record#view"
                                   :record quote))))
         (stats-prefix (concat "1 reply" (bluesky-ui--stats-separator) "2 reposts"))
         (rendered (bluesky-ui-test--render-string
                    (bluesky-ui-post nil post))))
    (should (string-match-p "parent text" rendered))
    (should (string-match-p "Quoted post" rendered))
    (should (< (string-match-p (regexp-quote stats-prefix) rendered)
               (string-match-p "Quoted post" rendered)))))

(ert-deftest bluesky-ui-post-media-renders-before-stats ()
  (cl-letf (((symbol-function 'bluesky-ui--async-image-node)
             (lambda (&rest _args)
               (bluesky-ui--text "[image]"))))
    (let* ((post (append
                  (bluesky-ui-test--post "at://did/root/post" "parent text")
                  (list :replyCount 1
                        :repostCount 2
                        :quoteCount 3
                        :likeCount 4
                        :embed (list :$type "app.bsky.embed.images#view"
                                     :images
                                     (vector (list :thumb "https://example.test/image.jpg"))))))
           (stats-prefix (concat "1 reply" (bluesky-ui--stats-separator) "2 reposts"))
           (rendered (bluesky-ui-test--render-string
                      (bluesky-ui-post nil post))))
      (should (string-match-p "parent text" rendered))
      (should (string-match-p "\\[image\\]" rendered))
      (should (< (string-match-p "\\[image\\]" rendered)
                 (string-match-p (regexp-quote stats-prefix) rendered))))))

(ert-deftest bluesky-ui-post-record-with-media-splits-around-stats ()
  (cl-letf (((symbol-function 'bluesky-ui--async-image-node)
             (lambda (&rest _args)
               (bluesky-ui--text "[image]"))))
    (let* ((quote (bluesky-ui-test--record-view
                   "at://did/quote/post"
                   "quoted child"))
           (post (append
                  (bluesky-ui-test--post "at://did/root/post" "parent text")
                  (list :replyCount 1
                        :repostCount 2
                        :quoteCount 3
                        :likeCount 4
                        :embed
                        (list :$type "app.bsky.embed.recordWithMedia#view"
                              :media (list :$type "app.bsky.embed.images#view"
                                           :images
                                           (vector (list :thumb "https://example.test/image.jpg")))
                              :record quote))))
           (stats-prefix (concat "1 reply" (bluesky-ui--stats-separator) "2 reposts"))
           (rendered (bluesky-ui-test--render-string
                      (bluesky-ui-post nil post))))
      (should (string-match-p "\\[image\\]" rendered))
      (should (string-match-p "Quoted post" rendered))
      (should (< (string-match-p "\\[image\\]" rendered)
                 (string-match-p (regexp-quote stats-prefix) rendered)))
      (should (< (string-match-p (regexp-quote stats-prefix) rendered)
                 (string-match-p "Quoted post" rendered))))))

(ert-deftest bluesky-ui-unhydrated-embed-record-renders-clean-placeholder ()
  (let* ((raw-record
          (list :$type "app.bsky.embed.record"
                :record (list :uri "at://did:plc:x/app.bsky.feed.post/1"
                              :cid "cid-1")))
         (raw-record-with-media
          (list :$type "app.bsky.embed.recordWithMedia"
                :media (list :$type "app.bsky.embed.images" :images [])
                :record raw-record))
         (raw-list
          (list :$type "app.bsky.embed.record"
                :record (list :uri "at://did:plc:x/app.bsky.graph.list/1"
                              :cid "cid-2")))
         (rendered-record
          (bluesky-ui-test--render-string
           (bluesky-ui-embed-record nil raw-record 0)))
         (rendered-with-media
          (bluesky-ui-test--render-string
           (bluesky-ui-embed-record nil raw-record-with-media 0)))
         (rendered-list
          (bluesky-ui-test--render-string
           (bluesky-ui-embed-record nil raw-list 0))))
    (should (string-match-p "\\[quoted post\\]" rendered-record))
    (should-not (string-match-p "unsupported quoted record" rendered-record))
    (should (string-match-p "\\[quoted post\\]" rendered-with-media))
    (should-not (string-match-p "unsupported quoted record" rendered-with-media))
    (should (string-match-p "\\[quoted list\\]" rendered-list))))

(ert-deftest bluesky-ui-post-renders-filter-banner ()
  (let* ((post (append (bluesky-ui-test--post "at://did/post/1" "hello world")
                       (list :bluesky-filter-banner "Matched: Emacs")))
         (custom-face-post
          (append (bluesky-ui-test--post "at://did/post/2" "hello custom")
                  (list :bluesky-filter-banner "Custom banner"
                        :bluesky-filter-banner-face 'warning)))
         (unavailable-post
          (list :$type "app.bsky.feed.defs#notFoundPost"
                :uri "at://did/post/3"
                :bluesky-filter-banner "Unavailable banner"))
         (empty-banner-post
          (append (bluesky-ui-test--post "at://did/post/4" "plain text")
                  (list :bluesky-filter-banner "")))
         (quoted-post-node
          (let ((bluesky-ui--quoted-post t))
            (bluesky-ui-post nil post nil 0 t))))
    (with-temp-buffer
      (vui-render (bluesky-ui-post nil post nil 0 t) (current-buffer))
      (let ((text (buffer-string)))
        (should (string-match-p "\\`Matched: Emacs\nAuthor" text))
        (goto-char (point-min))
        (should (eq (get-text-property (point) 'face) 'bluesky-filter-banner))))
    (with-temp-buffer
      (vui-render (bluesky-ui-post nil custom-face-post nil 0 t) (current-buffer))
      (goto-char (point-min))
      (should (looking-at-p "Custom banner"))
      (should (eq (get-text-property (point) 'face) 'warning)))
    (should (string-match-p
             "\\`Unavailable banner\n\\[post not found\\]"
             (bluesky-ui-test--render-string
              (bluesky-ui-post nil unavailable-post nil 0 t))))
    (should (string-match-p
             "\\`Author"
             (bluesky-ui-test--render-string
              (bluesky-ui-post nil empty-banner-post nil 0 t))))
    (let ((quoted-text (bluesky-ui-test--render-string quoted-post-node)))
      (should-not (string-match-p "Matched: Emacs" quoted-text))
      (should (string-match-p "\\`Quoted post\nAuthor" quoted-text)))))

(ert-deftest bluesky-ui-post-marks-entire-block-contiguously ()
  (let ((post (append
               (bluesky-ui-test--post
                "at://did/post/1"
                "First line\n\nSecond line")
               (list :author (list :did "did:plc:author"
                                   :handle "author.test"
                                   :displayName "Author"
                                   :viewer (list :following "at://did/follow/1"))
                     :labels (vector (list :val "nsfw"))
                     :replyCount 1 :repostCount 2 :quoteCount 3 :likeCount 4))))
    (with-temp-buffer
      (vui-render (bluesky-ui-post nil post "item-1") (current-buffer))
      (should (> (point-max) (point-min)))
      (should (= (char-before (point-max)) ?\n))
      ;; Leading separator sits outside the navigable highlight block while
      ;; still belonging to the thread fold block.
      (should-not (get-text-property (point-min) 'bluesky-item-id))
      (should (equal (get-text-property (point-min) 'bluesky-thread-block-id)
                     "item-1"))
      (let ((body-start (next-single-property-change
                         (point-min) 'bluesky-item-id)))
        (should body-start)
        (should (equal (get-text-property body-start 'bluesky-item-id)
                       "item-1"))
        (should (null (next-single-property-change
                       body-start 'bluesky-item-id)))))))

(ert-deftest bluesky-ui-quoted-post-keeps-contiguous-ranges-and-line-prefix ()
  (let* ((quote (bluesky-ui-test--record-view
                 "at://did/quote/post"
                 "quoted body"))
         (post (append
                (bluesky-ui-test--post "at://did/root/post" "parent body")
                (list :embed (list :$type "app.bsky.embed.record#view"
                                   :record quote))))
         (quote-id (bluesky-model-quoted-post-item-id
                    "parent" (bluesky-model-record-view-as-post quote))))
    (with-temp-buffer
      (vui-render (bluesky-ui-post nil post "parent") (current-buffer))
      (should (= (char-before (point-max)) ?\n))
      (let* ((parent-start (next-single-property-change
                            (point-min) 'bluesky-item-id))
             (quote-start (next-single-property-change
                           parent-start 'bluesky-item-id)))
        (should parent-start)
        (should quote-start)
        (should (equal (get-text-property parent-start 'bluesky-item-id)
                       "parent"))
        (should (= (char-before quote-start) ?\n))
        (should (equal (get-text-property quote-start 'bluesky-item-id)
                       quote-id))
        (should (null (next-single-property-change
                       quote-start 'bluesky-item-id)))
        ;; Blank lines inside the quoted post keep the quote line-prefix.
        (goto-char quote-start)
        (search-forward "quoted body\n")
        (should (= (char-after (point)) ?\n))
        (should (equal (get-text-property (point) 'line-prefix)
                       (bluesky-ui--quote-prefix 0)))))))

(ert-deftest bluesky-ui-post-with-blocked-quote-ends-with-item-newline ()
  (let ((post (append
               (bluesky-ui-test--post "at://did/root/post" "parent body")
               (list :embed (list :$type "app.bsky.embed.record#view"
                                  :record (list :$type "app.bsky.embed.record#viewBlocked"))))))
    (with-temp-buffer
      (vui-render (bluesky-ui-post nil post "parent") (current-buffer))
      (should (string-match-p "\\[blocked quoted record\\]\n\\'" (buffer-string)))
      (let ((body-start (next-single-property-change
                         (point-min) 'bluesky-item-id)))
        (should body-start)
        (should (equal (get-text-property body-start 'bluesky-item-id)
                       "parent"))
        (should (null (next-single-property-change
                       body-start 'bluesky-item-id)))))))

(ert-deftest bluesky-ui-notification-marks-entire-block-contiguously ()
  (let ((notification
         (list :uri "at://did/notif/1"
               :author (list :handle "liker.test" :displayName "Liker")
               :reason "like"
               :indexedAt "2026-05-20T00:00:00Z"
               :isRead :json-false)))
    (with-temp-buffer
      (vui-render (bluesky-ui-notification nil notification "notif-1")
                  (current-buffer))
      (should (= (char-before (point-max)) ?\n))
      (should-not (get-text-property (point-min) 'bluesky-item-id))
      (let ((body-start (next-single-property-change
                         (point-min) 'bluesky-item-id)))
        (should body-start)
        (should (equal (get-text-property body-start 'bluesky-item-id)
                       "notif-1"))
        (should (null (next-single-property-change
                       body-start 'bluesky-item-id)))))))

(ert-deftest bluesky-ui-post-renders-repost-header ()
  (let* ((post (append (bluesky-ui-test--post "at://did/post/1" "shared text")
                       (list :bluesky-repost-by
                             (list :displayName "Ada Lovelace"
                                   :handle "ada.dev"))))
         (rendered (bluesky-ui-test--render-string
                    (bluesky-ui-post nil post "item-1" 0 t))))
    (should (string-match-p "Reposted by Ada Lovelace\nAuthor" rendered))))

(ert-deftest bluesky-ui-post-continuation-omits-separator-and-author-header ()
  (let* ((post (bluesky-ui-test--post "at://did/post/2" "part two"))
         (rendered (bluesky-ui-test--render-string
                    (bluesky-ui-post nil post "item-2" 0 nil t))))
    (should (string-match-p "part two" rendered))
    (should-not (string-match-p "Author" rendered))
    (should-not (string-match-p "───\\|---" rendered))))

(ert-deftest bluesky-ui-post-continuation-preserves-repost-header ()
  (let* ((post (append (bluesky-ui-test--post "at://did/post/2" "part two")
                       (list :bluesky-repost-by
                             (list :displayName "Ada Lovelace"
                                   :handle "ada.dev"))))
         (rendered (bluesky-ui-test--render-string
                    (bluesky-ui-post nil post "item-2" 0 nil t))))
    (should (string-match-p "Reposted by Ada Lovelace" rendered))
    (should (string-match-p "part two" rendered))
    (should-not (string-match-p "Author" rendered))))

(ert-deftest bluesky-ui-post-list-computes-self-thread-layout ()
  (let* ((ada (list :did "did:plc:ada" :handle "ada.dev" :displayName "Ada"))
         (bob (list :did "did:plc:bob" :handle "bob.dev" :displayName "Bob"))
         (a1 (list :uri "at://ada/1" :cid "c1" :author ada
                   :record (list :text "part one" :createdAt "2026-05-20T00:00:00Z")))
         (a2 (list :uri "at://ada/2" :cid "c2" :author ada
                   :record (list :text "part two" :createdAt "2026-05-20T00:01:00Z")))
         (a2b (list :uri "at://ada/2b" :cid "c2b" :author ada
                    :record (list :text "branch" :createdAt "2026-05-20T00:02:00Z")))
         (b1 (list :uri "at://bob/1" :cid "cb1" :author bob
                   :record (list :text "other reply" :createdAt "2026-05-20T00:03:00Z")))
         (items (list (list :id "a1" :post a1 :depth 0 :render t)
                      (list :id "a2" :post a2 :depth 1 :render t
                            :reply-to-uri "at://ada/1")
                      (list :id "b1" :post b1 :depth 1 :render t
                            :reply-to-uri "at://ada/1")
                      (list :id "a2b" :post a2b :depth 1 :render t
                            :reply-to-uri "at://ada/1"))))
    (let* ((bluesky-combine-self-threads t)
           (laid-out (bluesky-ui--layout-post-items items)))
      (should (equal (mapcar (lambda (it) (plist-get it :visual-depth)) laid-out)
                     '(0 0 1 1)))
      (should (equal (mapcar (lambda (it) (plist-get it :continuation)) laid-out)
                     '(nil t nil nil)))
      ;; Non-rendered quote items are ignored by bluesky-ui-post-list, and
      ;; part two omits the repeated "Ada" header.
      (let ((rendered (bluesky-ui-test--render-string
                       (bluesky-ui-post-list
                        nil
                        (cons (list :id "q-hidden" :post b1 :depth 1 :render nil)
                              (list (nth 0 items) (nth 1 items)))))))
        (should (string-match-p "part one" rendered))
        (should (string-match-p "part two" rendered))
        (should-not (string-match-p "other reply" rendered))
        (should (= (cl-count-if (lambda (line) (string-match-p "^Ada" line))
                                (split-string rendered "\n"))
                   1))))
    ;; Depth-0 ancestor chains (as in thread view) also combine when linked.
    (let* ((bluesky-combine-self-threads t)
           (ancestors (list (list :id "a1" :post a1 :depth 0 :render t)
                            (list :id "a2" :post a2 :depth 0 :render t
                                  :reply-to-uri "at://ada/1")))
           (laid-out (bluesky-ui--layout-post-items ancestors)))
      (should (equal (mapcar (lambda (it) (plist-get it :visual-depth)) laid-out)
                     '(0 0)))
      (should (equal (mapcar (lambda (it) (plist-get it :continuation)) laid-out)
                     '(nil t))))
    ;; Disabling bluesky-combine-self-threads preserves logical indentation.
    (let* ((bluesky-combine-self-threads nil)
           (laid-out (bluesky-ui--layout-post-items items)))
      (should (equal (mapcar (lambda (it) (plist-get it :visual-depth)) laid-out)
                     '(0 1 1 1)))
      (should (equal (mapcar (lambda (it) (plist-get it :continuation)) laid-out)
                     '(nil nil nil nil))))))

(ert-deftest bluesky-ui-notification-list-renders-items ()
  (let* ((post (bluesky-ui-test--post "at://did/post/1" "subject text"))
         (notif-with-post
          (list :uri "at://did/notif/1"
                :author (list :handle "ada.dev" :displayName "Ada")
                :reason "like"
                :indexedAt "2026-05-20T00:00:00Z"
                :isRead t))
         (notif-plain
          (list :uri "at://did/notif/2"
                :author (list :handle "bob.dev" :displayName "Bob")
                :reason "follow"
                :indexedAt "2026-05-20T00:01:00Z"
                :isRead :json-false))
         (items (list (list :id "n1" :notification notif-with-post
                            :post post :render t)
                      (list :id "n2" :notification notif-plain :render t)))
         (rendered (bluesky-ui-test--render-string
                    (bluesky-ui-notification-list nil items))))
    (should (string-match-p "Ada @ada\\.dev liked your post" rendered))
    (should (string-match-p "subject text" rendered))
    (should (string-match-p "Bob @bob\\.dev followed you" rendered))))

(ert-deftest bluesky-ui-update-post-stats-patches-in-place ()
  (let* ((post (append (bluesky-ui-test--post "at://did/post/1" "hello")
                       (list :replyCount 0 :repostCount 0 :quoteCount 0
                             :likeCount 5 :viewer nil)))
         (updated (let ((copy (copy-sequence post)))
                    (setq copy (plist-put copy :likeCount 6))
                    (plist-put copy :viewer (list :like "at://did/like/1")))))
    (with-temp-buffer
      (vui-render (bluesky-ui-post nil post "item-1" 0 t) (current-buffer))
      (let* ((bounds (bluesky-ui--stats-bounds "item-1"))
             (ov (make-overlay (caar bounds) (cdar bounds))))
        (should (= (length bounds) 1))
        (should (bluesky-ui-update-post-stats "item-1" updated))
        (should (string-match-p "6 likes" (buffer-string)))
        (should (string-match-p "liked" (buffer-string)))
        (should-not (string-match-p "5 likes" (buffer-string)))
        ;; Overlay stays attached across the replaced stats span, and the
        ;; active viewer label receives the active stats face.
        (goto-char (point-min))
        (should (search-forward "liked" nil t))
        (should (eq (get-text-property (match-beginning 0) 'face)
                    'bluesky-post-stats-active))
        (should (equal (get-text-property (match-beginning 0)
                                          'bluesky-stats-item-id)
                       "item-1"))
        (should (>= (overlay-end ov) (match-end 0)))))
    ;; Passing nil as item-id must be rejected without touching untagged text.
    (with-temp-buffer
      (vui-render (vui-vstack
                   (vui-text "Timeline heading" :face 'bluesky-heading)
                   (bluesky-ui-post nil post "item-1" 0 t))
                  (current-buffer))
      (let ((before (buffer-string)))
        (should-not (bluesky-ui-update-post-stats nil updated))
        (should (equal (buffer-string) before))))
    ;; Quoted post stats update independently and preserve the merged
    ;; bluesky-quote base face on graphic displays.
    (cl-letf (((symbol-function 'bluesky-ui--graphic-p) (lambda () t)))
      (let* ((quote-rec
              (list :$type "app.bsky.embed.record#viewRecord"
                    :uri "at://did/quote/1" :cid "cid-q1"
                    :author (list :did "did:plc:q" :handle "q.test"
                                  :displayName "Quoted")
                    :value (list :text "quoted" :createdAt "2026-05-20T00:00:00Z")
                    :replyCount 0 :repostCount 0 :quoteCount 0 :likeCount 1))
             (parent (append post
                             (list :embed (list :$type "app.bsky.embed.record#view"
                                                :record quote-rec))))
             (quote-post (bluesky-model-record-view-as-post quote-rec))
             (quote-id (bluesky-model-quoted-post-item-id "parent-1" quote-post))
             (updated-quote (let ((copy (copy-sequence quote-post)))
                              (setq copy (plist-put copy :likeCount 2))
                              (plist-put copy :viewer
                                         (list :like "at://did/like/q")))))
        (with-temp-buffer
          (vui-render (bluesky-ui-post nil parent "parent-1" 0 t) (current-buffer))
          (should (bluesky-ui-update-post-stats quote-id updated-quote))
          (let ((text (buffer-string)))
            (should (string-match-p "5 likes" text))
            (should (string-match-p "2 likes" text))
            (should-not (string-match-p "1 like" text)))
          (goto-char (point-min))
          (should (search-forward "liked" nil t))
          (should (equal (get-text-property (match-beginning 0) 'face)
                         '(bluesky-post-stats-active bluesky-quote))))))))

(ert-deftest bluesky-ui-external-renders-domain-and-card-prefix ()
  (with-temp-buffer
    (vui-render
     (bluesky-ui-external
      nil
      (list :uri "https://www.docs.bsky.app/docs/advanced-guides/posts"
            :title "Posts Guide"
            :description "AT Protocol post structure")
      nil)
     (current-buffer))
    (let ((text (buffer-string)))
      (should (string-match-p "docs\\.bsky\\.app" text))
      (should (string-match-p "Posts Guide" text))
      (should (string-match-p "AT Protocol post structure" text))
      (goto-char (point-min))
      (search-forward "Posts Guide")
      (should (equal (get-text-property (match-beginning 0) 'line-prefix)
                     (bluesky-ui--external-prefix nil))))))

(ert-deftest bluesky-ui-graphic-prefixes-use-pixel-bars ()
  (cl-letf (((symbol-function 'bluesky-ui--graphic-p) (lambda () t)))
    (let ((thread-pref (bluesky-ui--thread-prefix 1))
          (quote-pref (bluesky-ui--quote-prefix 0))
          (ext-pref (bluesky-ui--external-prefix nil)))
      (should-not (string-match-p "[|│]" thread-pref))
      (should-not (string-match-p "[|│]" quote-pref))
      (should-not (string-match-p "[|│]" ext-pref))
      (should (eq (get-text-property 1 'face thread-pref) 'bluesky-thread-bar))
      (should (eq (get-text-property 1 'face quote-pref) 'bluesky-quote-bar))
      (should (eq (get-text-property 1 'face ext-pref) 'bluesky-external-bar))
      (should (equal (get-text-property 1 'display quote-pref)
                     '(space :width (3)))))))

(provide 'bluesky-ui-test)

;;; bluesky-ui-test.el ends here
