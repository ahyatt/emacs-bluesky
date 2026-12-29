;;; bluesky-test.el --- Tests for Bluesky commands -*- lexical-binding: t; -*-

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
(require 'bluesky)

(ert-deftest bluesky-compose-post-authenticates-outside-bluesky-buffer ()
  (let (with-session-called compose-args)
    (cl-letf (((symbol-function 'bluesky--with-session)
               (lambda (callback &optional username password host discard-result)
                 (setq with-session-called
                       (list username password host discard-result))
                 (funcall callback
                          "https://bsky.social"
                          (list :handle "user.test"))))
              ((symbol-function 'bluesky-post-compose)
               (lambda (&rest args)
                 (setq compose-args args))))
      (with-temp-buffer
        (bluesky-compose-post "user.test" "password" "https://bsky.social")))
    (should (equal with-session-called
                   '("user.test" "password" "https://bsky.social" t)))
    (should (equal (plist-get compose-args :host) "https://bsky.social"))
    (should (equal (plist-get compose-args :session)
                   '(:handle "user.test")))
    (should-not (plist-get compose-args :source-buffer))))

(ert-deftest bluesky-compose-post-keeps-bluesky-source-buffer ()
  (let (compose-args)
    (cl-letf (((symbol-function 'bluesky--with-session)
               (lambda (callback &rest _args)
                 (funcall callback
                          "https://bsky.social"
                          (list :handle "user.test"))))
              ((symbol-function 'bluesky-post-compose)
               (lambda (&rest args)
                 (setq compose-args args))))
      (with-temp-buffer
        (bluesky-mode)
        (bluesky-compose-post)
        (should (eq (plist-get compose-args :source-buffer)
                    (current-buffer)))))))

(ert-deftest bluesky-with-session-discards-ui-callback-result ()
  (let ((bluesky-feed-session (list :handle "user.test"))
        (bluesky-host "https://bsky.social"))
    (should-not
     (bluesky--with-session
      (lambda (_host _session)
        'mounted-ui)
      nil nil nil t))
    (should
     (eq (bluesky--with-session
          (lambda (_host _session)
            'created-future))
         'created-future))))

(ert-deftest bluesky-post-async-authenticates-and-submits-text ()
  (let (with-session-called submit-args)
    (cl-letf (((symbol-function 'bluesky--with-session)
               (lambda (callback &optional username password host discard-result)
                 (setq with-session-called
                       (list username password host discard-result))
                 (funcall callback
                          "https://bsky.social"
                          (list :handle "user.test"))))
              ((symbol-function 'bluesky-post-submit-text)
               (lambda (&rest args)
                 (setq submit-args args)
                 'created-future)))
      (should (eq (bluesky-post-async "hello"
                                      :username "user.test"
                                      :password "password"
                                      :host "https://bsky.social"
                                      :source-format 'markdown
                                      :reply-policy 'followers
                                      :allow-embedding nil)
                  'created-future)))
    (should (equal with-session-called
                   '("user.test" "password" "https://bsky.social" nil)))
    (should (equal (car submit-args) "hello"))
    (should (equal (plist-get (cdr submit-args) :host) "https://bsky.social"))
    (should (equal (plist-get (cdr submit-args) :session)
                   '(:handle "user.test")))
    (should (eq (plist-get (cdr submit-args) :source-format) 'markdown))
    (should (eq (plist-get (cdr submit-args) :reply-policy) 'followers))
    (should-not (plist-get (cdr submit-args) :allow-embedding))))

(ert-deftest bluesky-post-blocks-for-created-post ()
  (let (async-args)
    (cl-letf (((symbol-function 'bluesky-post-async)
               (lambda (&rest args)
                 (setq async-args args)
                 (futur-done (list :uri "at://did/app.bsky.feed.post/rkey"
                                   :cid "cid")))))
      (should
       (equal
        (bluesky-post "hello" :username "user.test")
        (list :uri "at://did/app.bsky.feed.post/rkey"
              :cid "cid"))))
    (should (equal (car async-args) "hello"))
    (should (equal (plist-get (cdr async-args) :username) "user.test"))))

(ert-deftest bluesky-post-async-calls-callback ()
  (let (callback-value)
    (cl-letf (((symbol-function 'bluesky--with-session)
               (lambda (callback &rest _args)
                 (funcall callback
                          "https://bsky.social"
                          (list :handle "user.test"))))
              ((symbol-function 'bluesky-post-submit-text)
               (lambda (&rest _args)
                 (futur-done (list :uri "at://did/app.bsky.feed.post/rkey"
                                   :cid "cid")))))
      (should
       (equal
        (futur-blocking-wait-to-get-result
         (bluesky-post-async
          "hello"
          :callback (lambda (created)
                      (setq callback-value created)
                      (plist-get created :uri))))
        "at://did/app.bsky.feed.post/rkey")))
    (should (equal callback-value
                   (list :uri "at://did/app.bsky.feed.post/rkey"
                         :cid "cid")))))

(ert-deftest bluesky-post-fresh-session-returns-created-post ()
  (let (create-session-args create-post-args)
    (cl-letf (((symbol-function 'bluesky-conn-create-session)
               (lambda (&rest args)
                 (setq create-session-args args)
                 (futur-done (list :handle "user.test"
                                   :did "did:plc:user"))))
              ((symbol-function 'bluesky-conn-get-session)
               (lambda (&rest _args) nil))
              ((symbol-function 'auth-source-search)
               (lambda (&rest _args) nil))
              ((symbol-function 'bluesky-conn-create-post)
               (lambda (&rest args)
                 (setq create-post-args args)
                 (futur-done (list :uri "at://did/app.bsky.feed.post/rkey"
                                   :cid "cid")))))
      (should
       (equal
        (bluesky-post "hello"
                      :username "user.test"
                      :password "password"
                      :host "bsky.social")
        (list :uri "at://did/app.bsky.feed.post/rkey"
              :cid "cid"))))
    (should (equal create-session-args
                   '("bsky.social" "user.test" "password")))
    (should (equal (nth 0 create-post-args) "bsky.social"))
    (should (equal (nth 1 create-post-args) "user.test"))))

(ert-deftest bluesky-buffer-commands-are-mode-scoped ()
  (dolist (command '(bluesky-feed-refresh
                     bluesky-feed-extend
                     bluesky-feed-next-post
                     bluesky-feed-previous-post
                     bluesky-open-current
                     bluesky-toggle-like
                     bluesky-toggle-repost
                     bluesky-toggle-bookmark
                     bluesky-reply
                     bluesky-edit-post
                     bluesky-toggle-thread-fold
                     bluesky-open-thread
                     bluesky-activate-or-open-thread))
    (should (equal (command-modes command) '(bluesky-mode)))))

(ert-deftest bluesky-navigation-override-map-takes-emulation-precedence ()
  (let* ((other-map (let ((map (make-sparse-keymap)))
                      (define-key map (kbd "j") #'ignore)
                      map))
         (emulation-mode-map-alists
          `(((other-mode . ,other-map))
            symbol-backed-emulation-alist
            ((bluesky--navigation-override-mode
              . ,bluesky--navigation-override-map)))))
    (bluesky--install-navigation-override-map)
    (should (eq (caaar emulation-mode-map-alists)
                'bluesky--navigation-override-mode))
    (should (eq (lookup-key (cdaar emulation-mode-map-alists) (kbd "j"))
                #'bluesky-feed-next-post))
    (should (memq 'symbol-backed-emulation-alist
                  emulation-mode-map-alists))))

(ert-deftest bluesky-feed-navigation-does-not-rerender ()
  (with-temp-buffer
    (let ((items '((:id "one") (:id "two")))
          (bluesky--selected-id "one")
          set-state-called)
      (insert (propertize "one\n" 'bluesky-item-id "one"))
      (insert (propertize "two\n" 'bluesky-item-id "two"))
      (goto-char (point-min))
      (cl-letf (((symbol-function 'bluesky--timeline-state)
                 (lambda (key)
                   (pcase key
                     (:items items)
                     (:selected-id bluesky--selected-id))))
                ((symbol-function 'bluesky--set-timeline-state)
                 (lambda (&rest _args)
                   (setq set-state-called t))))
        (bluesky--move-selection 1)
        (should (equal bluesky--selected-id "two"))
        (should-not set-state-called)))))

(defun bluesky-test--insert-fold-block (item-id depth text &optional block-id)
  "Insert foldable TEXT for ITEM-ID at DEPTH and return its start."
  (let ((start (point)))
    (insert (propertize (concat text "\n")
                        'bluesky-item-id item-id
                        'bluesky-thread-depth depth
                        'bluesky-thread-block-id (or block-id item-id)))
    start))

(ert-deftest bluesky-toggle-thread-fold-hides-rendered-descendants ()
  (with-temp-buffer
    (bluesky-mode)
    (let* ((items '((:id "root" :depth 0 :render t)
                    (:id "quote" :depth 1 :render nil)
                    (:id "child" :depth 1 :render t)
                    (:id "grandchild" :depth 2 :render t)
                    (:id "sibling" :depth 0 :render t)))
           (root-pos (bluesky-test--insert-fold-block "root" 0 "root"))
           (quote-pos (bluesky-test--insert-fold-block "quote" 1 "quote" "root"))
           (child-pos (bluesky-test--insert-fold-block "child" 1 "child"))
           (grandchild-pos
            (bluesky-test--insert-fold-block "grandchild" 2 "grandchild"))
           (sibling-pos (bluesky-test--insert-fold-block "sibling" 0 "sibling")))
      (setq-local bluesky-feed-root
                  (vui-instance--create
                   :state (list :items items :selected-id "root")))
      (setq-local bluesky--selected-id "root")
      (goto-char root-pos)
      (bluesky-toggle-thread-fold)
      (should (member "root" bluesky-thread-folded-item-ids))
      (should-not (get-char-property quote-pos 'invisible))
      (should (eq (get-char-property child-pos 'invisible)
                  'bluesky-thread-fold))
      (should (eq (get-char-property grandchild-pos 'invisible)
                  'bluesky-thread-fold))
      (should-not (get-char-property sibling-pos 'invisible)))))

(ert-deftest bluesky-toggle-thread-fold-unfolds-rendered-descendants ()
  (with-temp-buffer
    (bluesky-mode)
    (let* ((items '((:id "root" :depth 0 :render t)
                    (:id "child" :depth 1 :render t)))
           (_root-pos (bluesky-test--insert-fold-block "root" 0 "root"))
           (child-pos (bluesky-test--insert-fold-block "child" 1 "child")))
      (setq-local bluesky-feed-root
                  (vui-instance--create
                   :state (list :items items :selected-id "root")))
      (setq-local bluesky--selected-id "root")
      (bluesky-toggle-thread-fold)
      (should (get-char-property child-pos 'invisible))
      (bluesky-toggle-thread-fold)
      (should-not bluesky-thread-folded-item-ids)
      (should-not (get-char-property child-pos 'invisible)))))

(ert-deftest bluesky-feed-navigation-skips-folded-descendants ()
  (with-temp-buffer
    (bluesky-mode)
    (let* ((items '((:id "root" :depth 0 :render t)
                    (:id "child" :depth 1 :render t)
                    (:id "grandchild" :depth 2 :render t)
                    (:id "sibling" :depth 0 :render t)))
           (root-pos (bluesky-test--insert-fold-block "root" 0 "root")))
      (bluesky-test--insert-fold-block "child" 1 "child")
      (bluesky-test--insert-fold-block "grandchild" 2 "grandchild")
      (bluesky-test--insert-fold-block "sibling" 0 "sibling")
      (setq-local bluesky-feed-root
                  (vui-instance--create
                   :state (list :items items :selected-id "root")))
      (setq-local bluesky--selected-id "root")
      (goto-char root-pos)
      (bluesky-toggle-thread-fold)
      (bluesky-feed-next-post)
      (should (equal bluesky--selected-id "sibling")))))

(ert-deftest bluesky-feed-navigation-keeps-visible-quoted-posts ()
  (with-temp-buffer
    (bluesky-mode)
    (let* ((items '((:id "root" :depth 0 :render t)
                    (:id "quote" :depth 1 :render nil)
                    (:id "child" :depth 1 :render t)
                    (:id "sibling" :depth 0 :render t)))
           (root-pos (bluesky-test--insert-fold-block "root" 0 "root")))
      (bluesky-test--insert-fold-block "quote" 1 "quote" "root")
      (bluesky-test--insert-fold-block "child" 1 "child")
      (bluesky-test--insert-fold-block "sibling" 0 "sibling")
      (setq-local bluesky-feed-root
                  (vui-instance--create
                   :state (list :items items :selected-id "root")))
      (setq-local bluesky--selected-id "root")
      (goto-char root-pos)
      (bluesky-toggle-thread-fold)
      (bluesky-feed-next-post)
      (should (equal bluesky--selected-id "quote")))))

(ert-deftest bluesky-visible-item-ids-use-item-state ()
  (let ((items '((:id "root" :depth 0 :render t)
                 (:id "quote" :depth 1 :render nil)
                 (:id "child" :depth 1 :render t)
                 (:id "child-quote" :depth 2 :render nil)
                 (:id "sibling" :depth 0 :render t)))
        (bluesky-thread-folded-item-ids '("root")))
    (cl-letf (((symbol-function 'bluesky--item-bounds)
               (lambda (&rest _args)
                 (error "Unexpected buffer scan"))))
      (should (equal (bluesky--visible-item-ids items)
                     '("root" "quote" "sibling"))))))

(ert-deftest bluesky-post-action-update-adjusts-viewer-and-counts ()
  (let* ((post (list :uri "at://did/post/1"
                     :likeCount 2
                     :repostCount 3
                     :viewer (list :like nil
                                   :repost nil
                                   :bookmarked :json-false)))
         (liked (bluesky--post-with-updated-action
                 post 'like t "at://did/like/1"))
         (unliked (bluesky--post-with-updated-action
                   liked 'like nil nil))
         (reposted (bluesky--post-with-updated-action
                    post 'repost t "at://did/repost/1"))
         (bookmarked (bluesky--post-with-updated-action
                      post 'bookmark t nil)))
    (should (equal (plist-get liked :likeCount) 3))
    (should (equal (plist-get (plist-get liked :viewer) :like)
                   "at://did/like/1"))
    (should (equal (plist-get unliked :likeCount) 2))
    (should-not (plist-get (plist-get unliked :viewer) :like))
    (should (equal (plist-get reposted :repostCount) 4))
    (should (equal (plist-get (plist-get reposted :viewer) :repost)
                   "at://did/repost/1"))
    (should (eq (plist-get (plist-get bookmarked :viewer) :bookmarked) t))))

(ert-deftest bluesky-post-action-update-finds-quoted-posts ()
  (let* ((quoted (list :uri "at://did/post/quoted"
                       :cid "quoted-cid"
                       :author (list :did "did:quoted")
                       :value (list :text "quoted")
                       :likeCount 4
                       :viewer nil))
         (post (list :uri "at://did/post/parent"
                     :cid "parent-cid"
                     :author (list :did "did:parent")
                     :record (list :text "parent")
                     :embed (list :record quoted)))
         (updated (bluesky--update-post-view
                   post
                   "at://did/post/quoted"
                   (lambda (current-post)
                     (bluesky--post-with-updated-action
                      current-post 'like t "at://did/like/quoted"))))
         (updated-quote (plist-get (plist-get updated :embed) :record)))
    (should (equal (plist-get updated-quote :likeCount) 5))
    (should (equal (plist-get (plist-get updated-quote :viewer) :like)
                   "at://did/like/quoted"))))

(ert-deftest bluesky-post-action-updates-rendered-stats-without-rerender ()
  (let* ((post (list :uri "at://did/post/1"
                     :author (list :did "did:plc:ada" :handle "ada.dev")
                     :record (list :text "hello"
                                   :createdAt "2026-05-20T00:00:00Z")
                     :replyCount 0
                     :repostCount 0
                     :quoteCount 0
                     :likeCount 2
                     :viewer nil))
         (old-stats (bluesky-ui--stats-text post))
         (root (vui-instance--create
                :state (list :posts (list post)
                             :items (list (list :id "item-1"
                                                :post post
                                                :render t)))))
         set-state-called
         rerender-called)
    (with-temp-buffer
      (vui-render (bluesky-ui-post nil post "item-1" 0 t) (current-buffer))
      (setq-local bluesky-feed-root root)
      (cl-letf (((symbol-function 'vui-set-state)
                 (lambda (&rest _args)
                   (setq set-state-called t)))
                ((symbol-function 'vui-rerender)
                 (lambda (&rest _args)
                   (setq rerender-called t))))
        (funcall (bluesky--local-post-action-callback post 'like t)
                 (list :uri "at://did/like/1")))
      (should-not set-state-called)
      (should-not rerender-called)
      (goto-char (point-min))
      (should-not (search-forward old-stats nil t))
      (goto-char (point-min))
      (let ((expected (bluesky-ui--stats-text
                       (bluesky--post-with-updated-action
                        post 'like t "at://did/like/1"))))
        (should (search-forward expected nil t)))
      (let* ((state (vui-instance-state root))
             (updated-post (car (plist-get state :posts)))
             (updated-item-post (plist-get (car (plist-get state :items)) :post)))
        (should (equal (plist-get updated-post :likeCount) 3))
        (should (equal (plist-get (plist-get updated-post :viewer) :like)
                       "at://did/like/1"))
        (should (equal (plist-get updated-item-post :likeCount) 3))))))

(ert-deftest bluesky-entry-commands-remain-global ()
  (dolist (command '(bluesky
                     bluesky-author
                     bluesky-search
                     bluesky-tag
                     bluesky-feed
                     bluesky-notifications
                     bluesky-likes
                     bluesky-replies
                     bluesky-compose-post))
    (should-not (command-modes command))))

(ert-deftest bluesky-remembers-post-authors-for-completion ()
  (let ((bluesky-known-authors nil))
    (bluesky--remember-post-authors
     (list (list :author (list :handle "author.test"
                               :did "did:plc:author")
                 :embed
                 (list :record
                       (list :author (list :handle "quoted.test"
                                           :did "did:plc:quoted")
                             :value (list :text "quoted"))))))
    (should (equal (bluesky--known-author-actors)
                   '("author.test" "quoted.test")))))

(ert-deftest bluesky-read-actor-completes-known-authors ()
  (let ((bluesky-known-authors nil)
        read-args)
    (bluesky--remember-author (list :handle "author.test"
                                    :displayName "Author Test"))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest args)
                 (setq read-args args)
                 "Author Test (author.test)")))
      (should (equal (bluesky--read-actor) "author.test")))
    (should (equal (nth 1 read-args)
                   '(("Author Test (author.test)" . "author.test"))))))

(ert-deftest bluesky-read-actor-completes-authors-without-display-names ()
  (let ((bluesky-known-authors nil)
        read-args)
    (bluesky--remember-author (list :handle "author.test"))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest args)
                 (setq read-args args)
                 "author.test")))
      (should (equal (bluesky--read-actor) "author.test")))
    (should (equal (nth 1 read-args)
                   '(("author.test" . "author.test"))))))

(ert-deftest bluesky-read-actor-strips-leading-at-from-completion-input ()
  (let ((bluesky-known-authors nil))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _args)
                 "@author.test")))
      (should (equal (bluesky--read-actor) "author.test")))))

(defun bluesky-test--post-view (uri &optional author-did)
  "Return a minimal post view for URI, optionally authored by AUTHOR-DID."
  (list :uri uri
        :cid (concat uri "-cid")
        :author (list :did (or author-did (format "did:plc:author-%s" uri)))
        :record (list :text uri
                      :createdAt "2026-05-25T00:00:00Z")))

(defun bluesky-test--reply-post-view (uri root-uri parent-uri &optional author-did)
  "Return a minimal reply post view for URI."
  (let ((post (bluesky-test--post-view uri author-did)))
    (plist-put
     post :record
     (plist-put (plist-get post :record)
                :reply
                (list :root (list :uri root-uri :cid (concat root-uri "-cid"))
                      :parent (list :uri parent-uri
                                    :cid (concat parent-uri "-cid")))))))

(ert-deftest bluesky-timeline-response-hides-replies-when-configured ()
  (let* ((bluesky-timeline-reply-display 'hide)
         (root (bluesky-test--post-view "at://did/root/post"))
         (reply (bluesky-test--post-view "at://did/reply/post"))
         (normal (bluesky-test--post-view "at://did/normal/post"))
         (response (list :feed
                         (vector
                          (list :post reply
                                :reply (list :root root :parent root))
                          (list :post normal)))))
    (should (equal (mapcar #'bluesky--post-uri
                           (bluesky--timeline-response-posts response))
                   '("at://did/normal/post")))))

(ert-deftest bluesky-timeline-response-hides-record-level-replies ()
  (let* ((bluesky-timeline-reply-display 'hide)
         (reply (bluesky-test--reply-post-view
                 "at://did/reply/post"
                 "at://did/root/post"
                 "at://did/parent/post"))
         (normal (bluesky-test--post-view "at://did/normal/post"))
         (response (list :feed
                         (vector
                          (list :post reply)
                          (list :post normal)))))
    (should (equal (mapcar #'bluesky--post-uri
                           (bluesky--timeline-response-posts response))
                   '("at://did/normal/post")))))

(ert-deftest bluesky-timeline-response-does-not-top-level-missing-context-replies ()
  (let* ((bluesky-timeline-reply-display 'context)
         (reply (bluesky-test--reply-post-view
                 "at://did/reply/post"
                 "at://did/root/post"
                 "at://did/parent/post"))
         (response (list :feed (vector (list :post reply)))))
    (should-not (bluesky--timeline-response-posts response))))

(ert-deftest bluesky-timeline-response-deduplicates-repeated-feed-posts ()
  (let* ((bluesky-timeline-reply-display 'context)
         (post (bluesky-test--post-view "at://did/repeated/post"))
         (response (list :feed
                         (vector
                          (list :post post)
                          (list :post post)
                          (list :post post)))))
    (should (equal (mapcar #'bluesky--post-uri
                           (bluesky--timeline-response-posts response))
                   '("at://did/repeated/post")))))

(ert-deftest bluesky-timeline-response-deduplicates-context-root-after-standalone ()
  (let* ((bluesky-timeline-reply-display 'context)
         (root (bluesky-test--post-view "at://did/root/post"))
         (reply (bluesky-test--reply-post-view
                 "at://did/reply/post"
                 (bluesky--post-uri root)
                 (bluesky--post-uri root)))
         (response (list :feed
                         (vector
                          (list :post root)
                          (list :post reply
                                :reply (list :root root :parent root))))))
    (should (equal (mapcar #'bluesky--post-uri
                           (bluesky--timeline-response-posts response))
                   '("at://did/root/post"
                     "at://did/reply/post")))
    (should (equal (mapcar #'bluesky--feed-post-depth
                           (bluesky--timeline-response-posts response))
                   '(0 1)))))

(ert-deftest bluesky-timeline-response-attaches-context-to-earlier-ancestor ()
  (let* ((bluesky-timeline-reply-display 'context)
         (root (bluesky-test--post-view "at://did/root/post"))
         (unrelated (bluesky-test--post-view "at://did/unrelated/post"))
         (parent (bluesky-test--reply-post-view
                  "at://did/parent/post"
                  (bluesky--post-uri root)
                  (bluesky--post-uri root)))
         (child (bluesky-test--reply-post-view
                 "at://did/child/post"
                 (bluesky--post-uri root)
                 (bluesky--post-uri parent)))
         (grandchild (bluesky-test--reply-post-view
                      "at://did/grandchild/post"
                      (bluesky--post-uri root)
                      (bluesky--post-uri child)))
         (response (list :feed
                         (vector
                          (list :post root)
                          (list :post unrelated)
                          (list :post grandchild
                                :reply (list :root root :parent child))
                          (list :post parent
                                :reply (list :root root :parent root))))))
    (should (equal (mapcar #'bluesky--post-uri
                           (bluesky--timeline-response-posts response))
                   '("at://did/root/post"
                     "at://did/parent/post"
                     "at://did/child/post"
                     "at://did/grandchild/post"
                     "at://did/unrelated/post")))
    (should (equal (mapcar #'bluesky--feed-post-depth
                           (bluesky--timeline-response-posts response))
                   '(0 1 2 3 0)))))

(ert-deftest bluesky-append-unique-posts-deduplicates-loaded-pages ()
  (let ((first (bluesky-test--post-view "at://did/first/post"))
        (second (bluesky-test--post-view "at://did/second/post")))
    (should (equal (mapcar #'bluesky--post-uri
                           (bluesky--append-unique-posts
                            (list first)
                            (list first second)))
                   '("at://did/first/post"
                     "at://did/second/post")))))

(ert-deftest bluesky-append-unique-posts-marks-only-latest-additions-new ()
  (let* ((first (bluesky--post-with-new-marker
                 (bluesky-test--post-view "at://did/first/post")
                 t))
         (second (bluesky-test--post-view "at://did/second/post"))
         (third (bluesky-test--post-view "at://did/third/post"))
         (posts (bluesky--append-unique-posts
                 (list first second)
                 (list second third))))
    (should (equal (mapcar #'bluesky--post-uri posts)
                   '("at://did/first/post"
                     "at://did/second/post"
                     "at://did/third/post")))
    (should (equal (mapcar #'bluesky--feed-post-new-p posts)
                   '(nil nil t)))))

(ert-deftest bluesky-replace-posts-mark-new-skips-initial-load ()
  (let* ((first (bluesky-test--post-view "at://did/first/post"))
         (posts (bluesky--replace-posts-mark-new nil (list first))))
    (should (equal (mapcar #'bluesky--post-uri posts)
                   '("at://did/first/post")))
    (should (equal (mapcar #'bluesky--feed-post-new-p posts)
                   '(nil)))))

(ert-deftest bluesky-replace-posts-mark-new-compares-with-old-posts ()
  (let* ((first (bluesky-test--post-view "at://did/first/post"))
         (second (bluesky-test--post-view "at://did/second/post"))
         (posts (bluesky--replace-posts-mark-new
                 (list first)
                 (list first second))))
    (should (equal (mapcar #'bluesky--feed-post-new-p posts)
                   '(nil t)))))

(ert-deftest bluesky-append-unique-posts-deduplicates-context-roots ()
  (let* ((root (bluesky-test--post-view "at://did/root/post"))
         (parent (bluesky--post-with-context-parent
                  (bluesky-test--post-view "at://did/parent/post")
                  (bluesky--post-uri root)))
         (reply (bluesky--post-with-context-parent
                 (bluesky-test--post-view "at://did/reply/post")
                 (bluesky--post-uri parent)))
         (posts (bluesky--append-unique-posts
                 (list root parent)
                 (list root parent reply))))
    (should (equal (mapcar #'bluesky--post-uri posts)
                   '("at://did/root/post"
                     "at://did/parent/post"
                     "at://did/reply/post")))
    (should (equal (mapcar #'bluesky--feed-post-depth posts)
                   '(0 1 2)))))

(ert-deftest bluesky-timeline-response-resolves-record-level-reply-context ()
  (let* ((bluesky-timeline-reply-display 'context)
         (root (bluesky-test--post-view "at://did/root/post"))
         (parent (bluesky-test--post-view "at://did/parent/post"))
         (reply (bluesky-test--reply-post-view
                 "at://did/reply/post"
                 (bluesky--post-uri root)
                 (bluesky--post-uri parent)))
         (response (list :feed (vector (list :post reply))))
         requested-uri)
    (cl-letf (((symbol-function 'bluesky-conn-get-post-thread)
               (lambda (_host _handle uri depth parent-height)
                 (setq requested-uri uri)
                 (should (= depth 0))
                 (should (= parent-height 20))
                 (futur-done
                  (list :thread
                        (list :post reply
                              :parent (list :post parent
                                            :parent (list :post root))))))))
      (let* ((resolved
              (futur-blocking-wait-to-get-result
               (bluesky--timeline-response-resolve-reply-context
                "bsky.social" "user.test" response)))
             (posts (bluesky--timeline-response-posts resolved)))
        (should (equal requested-uri (bluesky--post-uri reply)))
        (should (equal (mapcar #'bluesky--post-uri posts)
                       '("at://did/root/post"
                         "at://did/parent/post"
                         "at://did/reply/post")))
        (should (equal (mapcar #'bluesky--feed-post-depth posts)
                       '(0 1 2)))))))

(ert-deftest bluesky-timeline-response-resolves-incomplete-app-view-context ()
  (let* ((bluesky-timeline-reply-display 'context)
         (root (bluesky-test--post-view "at://did/root/post"))
         (parent (bluesky-test--post-view "at://did/parent/post"))
         (reply (bluesky-test--reply-post-view
                 "at://did/reply/post"
                 (bluesky--post-uri root)
                 (bluesky--post-uri parent)))
         (response (list :feed
                         (vector
                          (list :post reply
                                :reply (list :root root)))))
         fetched)
    (cl-letf (((symbol-function 'bluesky-conn-get-post-thread)
               (lambda (&rest _args)
                 (setq fetched t)
                 (futur-done
                  (list :thread
                        (list :post reply
                              :parent (list :post parent
                                            :parent (list :post root))))))))
      (let* ((resolved
              (futur-blocking-wait-to-get-result
               (bluesky--timeline-response-resolve-reply-context
                "bsky.social" "user.test" response)))
             (posts (bluesky--timeline-response-posts resolved)))
        (should fetched)
        (should (equal (mapcar #'bluesky--post-uri posts)
                       '("at://did/root/post"
                         "at://did/parent/post"
                         "at://did/reply/post")))))))

(ert-deftest bluesky-timeline-response-resolves-context-that-skips-ancestors ()
  (let* ((bluesky-timeline-reply-display 'context)
         (root (bluesky-test--post-view "at://did/root/post"))
         (parent (bluesky-test--reply-post-view
                  "at://did/parent/post"
                  (bluesky--post-uri root)
                  (bluesky--post-uri root)))
         (child (bluesky-test--reply-post-view
                 "at://did/child/post"
                 (bluesky--post-uri root)
                 (bluesky--post-uri parent)))
         (reply (bluesky-test--reply-post-view
                 "at://did/reply/post"
                 (bluesky--post-uri root)
                 (bluesky--post-uri child)))
         (response (list :feed
                         (vector
                          (list :post reply
                                :reply (list :root root :parent child)))))
         fetched)
    (cl-letf (((symbol-function 'bluesky-conn-get-post-thread)
               (lambda (_host _handle uri depth parent-height)
                 (setq fetched uri)
                 (should (= depth 0))
                 (should (= parent-height 20))
                 (futur-done
                  (list :thread
                        (list :post reply
                              :parent (list :post child
                                            :parent (list :post parent
                                                          :parent (list :post root)))))))))
      (let* ((resolved
              (futur-blocking-wait-to-get-result
               (bluesky--timeline-response-resolve-reply-context
                "bsky.social" "user.test" response)))
             (posts (bluesky--timeline-response-posts resolved)))
        (should (equal fetched (bluesky--post-uri reply)))
        (should (equal (mapcar #'bluesky--post-uri posts)
                       '("at://did/root/post"
                         "at://did/parent/post"
                         "at://did/child/post"
                         "at://did/reply/post")))
        (should (equal (mapcar #'bluesky--feed-post-depth posts)
                       '(0 1 2 3)))))))

(ert-deftest bluesky-timeline-response-renders-available-reply-context ()
  (let* ((bluesky-timeline-reply-display 'context)
         (root (bluesky-test--post-view "at://did/root/post"))
         (parent (bluesky-test--post-view "at://did/parent/post"))
         (reply (bluesky-test--post-view "at://did/reply/post"))
         (response (list :feed
                         (vector
                          (list :post reply
                                :reply (list :root root :parent parent))))))
    (should (equal (mapcar #'bluesky--post-uri
                           (bluesky--timeline-response-posts response))
                   '("at://did/root/post"
                     "at://did/parent/post"
                     "at://did/reply/post")))))

(ert-deftest bluesky-timeline-response-renders-reply-context-as-chain ()
  (let* ((bluesky-timeline-reply-display 'context)
         (root (bluesky-test--post-view "at://did/root/post"))
         (parent (bluesky-test--post-view "at://did/parent/post"))
         (reply (bluesky-test--post-view "at://did/reply/post"))
         (response (list :feed
                         (vector
                          (list :post reply
                                :reply (list :root root :parent parent)))))
         (items (bluesky--flatten-feed-posts
                 (bluesky--timeline-response-posts response))))
    (should (equal (mapcar (lambda (item) (plist-get item :depth)) items)
                   '(0 1 2)))))

(ert-deftest bluesky-timeline-response-deduplicates-repeated-context-roots ()
  (let* ((bluesky-timeline-reply-display 'context)
         (root (bluesky-test--post-view "at://did/root/post"))
         (parent (bluesky-test--post-view "at://did/parent/post"))
         (first-reply (bluesky-test--post-view "at://did/first-reply/post"))
         (second-reply (bluesky-test--post-view "at://did/second-reply/post"))
         (response (list :feed
                         (vector
                          (list :post first-reply
                                :reply (list :root root :parent parent))
                          (list :post second-reply
                                :reply (list :root root :parent parent)))))
         (posts (bluesky--timeline-response-posts response)))
    (should (equal (mapcar #'bluesky--post-uri posts)
                   '("at://did/root/post"
                     "at://did/parent/post"
                     "at://did/first-reply/post"
                     "at://did/second-reply/post")))
    (should (equal (mapcar #'bluesky--feed-post-depth posts)
                   '(0 1 2 2)))))

(ert-deftest bluesky-timeline-response-deduplicates-root-parent-reply-context ()
  (let* ((bluesky-timeline-reply-display 'context)
         (root (bluesky-test--post-view "at://did/root/post"))
         (reply (bluesky-test--post-view "at://did/reply/post"))
         (response (list :feed
                         (vector
                          (list :post reply
                                :reply (list :root root :parent root))))))
    (should (equal (mapcar #'bluesky--post-uri
                           (bluesky--timeline-response-posts response))
                   '("at://did/root/post"
                     "at://did/reply/post")))))

(ert-deftest bluesky-notifications-hydrate-subject-posts-in-batches ()
  (let* ((uris (mapcar
                (lambda (number)
                  (format "at://did:plc:me/app.bsky.feed.post/%d" number))
                (number-sequence 1 26)))
         (notifications
          (vconcat
           (mapcar (lambda (uri)
                     (list :uri (concat uri "-like")
                           :reason "like"
                           :reasonSubject uri))
                   uris)))
         batches)
    (cl-letf (((symbol-function 'bluesky-conn-get-posts)
               (lambda (_host _handle batch)
                 (push batch batches)
                 (futur-done
                  (list :posts
                        (vconcat
                         (mapcar
                          (lambda (uri)
                            (list :uri uri :record (list :text uri)))
                          batch)))))))
      (let* ((response
              (futur-blocking-wait-to-get-result
               (bluesky--notifications-response-resolve-subject-posts
                "host" "handle" (list :notifications notifications))))
             (resolved (append (plist-get response :notifications) nil)))
        (should (equal (sort (mapcar #'length batches) #'<) '(1 25)))
        (should (equal
                 (plist-get (plist-get (car resolved) :bluesky-subject-post)
                            :uri)
                 (car uris)))
        (should (equal (plist-get (bluesky--notification-post (car resolved))
                                  :uri)
                       (car uris)))))))

(ert-deftest bluesky-notifications-survive-subject-hydration-failure ()
  (let* ((notification
          (list :uri "at://did:plc:liker/app.bsky.feed.like/one"
                :reason "like"
                :reasonSubject "at://did:plc:me/app.bsky.feed.post/one"))
         (response (list :notifications (vector notification))))
    (cl-letf (((symbol-function 'bluesky-conn-get-posts)
               (lambda (&rest _args)
                 (futur-failed '(error "post unavailable")))))
      (should
       (equal
        (futur-blocking-wait-to-get-result
         (bluesky--notifications-response-resolve-subject-posts
          "host" "handle" response))
        response)))))

(ert-deftest bluesky-notification-post-prefers-new-reply-over-subject ()
  (let* ((reply-uri "at://did:plc:replier/app.bsky.feed.post/reply")
         (subject-uri "at://did:plc:me/app.bsky.feed.post/original")
         (notification
          (list :uri reply-uri
                :cid "reply-cid"
                :author (list :did "did:plc:replier")
                :reason "reply"
                :reasonSubject subject-uri
                :record (list :$type "app.bsky.feed.post"
                              :text "the new reply")
                :bluesky-subject-post
                (list :uri subject-uri :record (list :text "original")))))
    (should (equal (plist-get (bluesky--notification-post notification) :uri)
                   reply-uri))
    (should-not (bluesky--notification-subject-post-uri notification))))

(ert-deftest bluesky-notification-via-repost-hydrates-record-subject ()
  (let* ((post-uri "at://did:plc:me/app.bsky.feed.post/original")
         (repost-uri "at://did:plc:other/app.bsky.feed.repost/via")
         (notification
          (list :reason "like-via-repost"
                :reasonSubject repost-uri
                :record (list :$type "app.bsky.feed.like"
                              :subject (list :uri post-uri :cid "post-cid")))))
    (should (equal (bluesky--notification-subject-post-uri notification)
                   post-uri))))

(ert-deftest bluesky-update-notification-updates-hydrated-subject-post ()
  (let* ((post-uri "at://did:plc:me/app.bsky.feed.post/original")
         (notification
          (list :uri "at://did:plc:other/app.bsky.feed.like/like"
                :record (list :$type "app.bsky.feed.like")
                :bluesky-subject-post
                (list :uri post-uri :likeCount 1 :record (list :text "post"))))
         (updated
          (bluesky--update-notification-post
           notification post-uri
           (lambda (post)
             (plist-put (copy-sequence post) :likeCount 2)))))
    (should (= (plist-get (plist-get updated :bluesky-subject-post)
                          :likeCount)
               2))))

(ert-deftest bluesky-posts-resolve-unhydrated-embeds-hydrates-deep-quotes ()
  (let* ((depth3-uri "at://did:plc:three/app.bsky.feed.post/3")
         (depth2-uri "at://did:plc:two/app.bsky.feed.post/2")
         (depth1-uri "at://did:plc:one/app.bsky.feed.post/1")
         (depth0-uri "at://did:plc:zero/app.bsky.feed.post/0")
         (depth2-view
          (list :$type "app.bsky.embed.record#viewRecord"
                :uri depth2-uri
                :cid "cid-2"
                :author (list :did "did:plc:two" :handle "two.test")
                :value (list :$type "app.bsky.feed.post"
                             :text "depth 2"
                             :createdAt "2026-05-20T00:00:00Z"
                             :embed
                             (list :$type "app.bsky.embed.recordWithMedia"
                                   :media (list :$type "app.bsky.embed.images"
                                                :images [])
                                   :record (list :$type "app.bsky.embed.record"
                                                 :record (list :uri depth3-uri
                                                               :cid "cid-3"))))))
         (depth1-view
          (list :$type "app.bsky.embed.record#viewRecord"
                :uri depth1-uri
                :cid "cid-1"
                :author (list :did "did:plc:one" :handle "one.test")
                :value (list :text "depth 1" :createdAt "2026-05-20T00:00:00Z")
                :embeds (vector (list :$type "app.bsky.embed.record#view"
                                      :record depth2-view))))
         (depth0-post
          (list :uri depth0-uri
                :cid "cid-0"
                :author (list :did "did:plc:zero" :handle "zero.test")
                :record (list :text "depth 0" :createdAt "2026-05-20T00:00:00Z")
                :embed (list :$type "app.bsky.embed.record#view"
                             :record depth1-view)))
         (depth3-view
          (list :$type "app.bsky.embed.record#viewRecord"
                :uri depth3-uri
                :cid "cid-3"
                :author (list :did "did:plc:three" :handle "three.test")
                :value (list :text "depth 3 text"
                             :createdAt "2026-05-20T00:00:00Z")))
         requested-uris)
    (cl-letf (((symbol-function 'bluesky-conn-get-posts)
               (lambda (_host _handle uris)
                 (setq requested-uris uris)
                 (futur-done
                  (list :posts
                        (vector
                         (list :uri depth2-uri
                               :embed
                               (list :$type "app.bsky.embed.recordWithMedia#view"
                                     :media (list :$type "app.bsky.embed.images#view"
                                                  :images [])
                                     :record (list :record depth3-view)))))))))
      (let* ((resolved (futur-blocking-wait-to-get-result
                        (bluesky--posts-resolve-unhydrated-embeds
                         "host" "handle" (list depth0-post))))
             (items (bluesky-model-flatten-posts resolved 0 t)))
        (should (equal requested-uris (list depth2-uri)))
        (should (equal (mapcar (lambda (item)
                                 (plist-get (plist-get item :post) :uri))
                               items)
                       (list depth0-uri depth1-uri depth2-uri depth3-uri)))))))

(ert-deftest bluesky-posts-resolve-unhydrated-embeds-skips-when-hydrated ()
  (let ((called nil)
        (post (list :uri "at://did:plc:zero/app.bsky.feed.post/0"
                    :author (list :did "did:plc:zero")
                    :record (list :text "plain"))))
    (cl-letf (((symbol-function 'bluesky-conn-get-posts)
               (lambda (&rest _args)
                 (setq called t)
                 (futur-done (list :posts [])))))
      (should (equal (futur-blocking-wait-to-get-result
                      (bluesky--posts-resolve-unhydrated-embeds
                       "host" "handle" (list post)))
                     (list post)))
      (should-not called))))

(ert-deftest bluesky-notifications-hydrate-quote-notification-embed ()
  (let* ((quote-uri "at://did:plc:quoter/app.bsky.feed.post/q1")
         (quoted-uri "at://did:plc:me/app.bsky.feed.post/orig")
         (notification
          (list :uri quote-uri
                :cid "q1-cid"
                :author (list :did "did:plc:quoter")
                :reason "quote"
                :reasonSubject quoted-uri
                :record (list :$type "app.bsky.feed.post"
                              :text "quoting you"
                              :embed (list :$type "app.bsky.embed.record"
                                           :record (list :uri quoted-uri
                                                         :cid "orig-cid")))))
         (hydrated-post
          (list :uri quote-uri
                :cid "q1-cid"
                :author (list :did "did:plc:quoter")
                :record (plist-get notification :record)
                :embed (list :$type "app.bsky.embed.record#view"
                             :record (list :$type "app.bsky.embed.record#viewRecord"
                                           :uri quoted-uri
                                           :author (list :did "did:plc:me")
                                           :value (list :text "original"))))))
    (cl-letf (((symbol-function 'bluesky-conn-get-posts)
               (lambda (_host _handle uris)
                 (should (equal uris (list quote-uri)))
                 (futur-done (list :posts (vector hydrated-post))))))
      (let* ((response (futur-blocking-wait-to-get-result
                        (bluesky--notifications-response-resolve-subject-posts
                         "host" "handle"
                         (list :notifications (vector notification)))))
             (resolved (aref (plist-get response :notifications) 0)))
        (should (equal (bluesky--notification-post resolved) hydrated-post))))))

(ert-deftest bluesky-post-open-targets-includes-unhydrated-quoted-post ()
  (let* ((quoted-uri "at://did:plc:q/app.bsky.feed.post/1")
         (unhydrated-post
          (list :uri "at://did:plc:a/app.bsky.feed.post/2"
                :author (list :did "did:plc:a" :handle "a.test")
                :record (list :text "quoting"
                              :embed (list :$type "app.bsky.embed.recordWithMedia"
                                           :media (list :$type "app.bsky.embed.images"
                                                        :images [])
                                           :record (list :$type "app.bsky.embed.record"
                                                         :record (list :uri quoted-uri
                                                                       :cid "cid-1"))))))
         (hydrated-post
          (append unhydrated-post
                  (list :embed
                        (list :$type "app.bsky.embed.record#view"
                              :record (list :$type "app.bsky.embed.record#viewRecord"
                                            :uri quoted-uri
                                            :author (list :did "did:plc:q")
                                            :value (list :text "quoted"))))))
         (unhydrated-targets (bluesky--post-open-targets unhydrated-post))
         (hydrated-targets (bluesky--post-open-targets hydrated-post)))
    (should (assoc (format "Quoted post: %s" quoted-uri) unhydrated-targets))
    (should-not (assoc (format "Quoted post: %s" quoted-uri) hydrated-targets))))

(ert-deftest bluesky-post-action-update-finds-nested-view-record-embeds ()
  (let* ((depth3-uri "at://did:plc:three/app.bsky.feed.post/3")
         (depth3 (list :$type "app.bsky.embed.record#viewRecord"
                       :uri depth3-uri
                       :author (list :did "did:plc:three")
                       :value (list :text "depth 3")
                       :likeCount 4))
         (depth2 (list :$type "app.bsky.embed.record#viewRecord"
                       :uri "at://did:plc:two/app.bsky.feed.post/2"
                       :author (list :did "did:plc:two")
                       :value (list :text "depth 2")
                       :embeds (vector (list :$type "app.bsky.embed.recordWithMedia#view"
                                             :record (list :record depth3)))))
         (root (list :uri "at://did:plc:one/app.bsky.feed.post/1"
                     :author (list :did "did:plc:one")
                     :record (list :text "depth 1")
                     :embed (list :$type "app.bsky.embed.record#view"
                                  :record depth2)))
         (updated (bluesky--update-post-view
                   root depth3-uri
                   (lambda (post)
                     (bluesky--post-with-updated-action
                      post 'like t "at://did/like/3"))))
         (updated-depth2 (plist-get (plist-get updated :embed) :record))
         (updated-depth3 (plist-get
                          (plist-get (aref (plist-get updated-depth2 :embeds) 0)
                                     :record)
                          :record)))
    (should (= (plist-get updated-depth3 :likeCount) 5))
    (should (equal (plist-get (plist-get updated-depth3 :viewer) :like)
                   "at://did/like/3"))))

(ert-deftest bluesky-posts-resolve-unhydrated-embeds-continues-bounded-rounds ()
  (let* ((uri0 "at://did:plc:0/app.bsky.feed.post/0")
         (uri1 "at://did:plc:1/app.bsky.feed.post/1")
         (uri2 "at://did:plc:2/app.bsky.feed.post/2")
         (uri3 "at://did:plc:3/app.bsky.feed.post/3")
         (uri4 "at://did:plc:4/app.bsky.feed.post/4")
         (uri5 "at://did:plc:5/app.bsky.feed.post/5")
         (uri6 "at://did:plc:6/app.bsky.feed.post/6")
         (uri7 "at://did:plc:7/app.bsky.feed.post/7")
         (make-raw-view
          (lambda (uri target-uri)
            (list :$type "app.bsky.embed.record#viewRecord"
                  :uri uri
                  :cid (concat uri "-cid")
                  :author (list :did "did:plc:x")
                  :value (list :text uri
                               :createdAt "2026-05-20T00:00:00Z"
                               :embed (list :$type "app.bsky.embed.record"
                                            :record (list :uri target-uri
                                                          :cid "c"))))))
         (make-view
          (lambda (uri child-view)
            (list :$type "app.bsky.embed.record#viewRecord"
                  :uri uri
                  :cid (concat uri "-cid")
                  :author (list :did "did:plc:x")
                  :value (list :text uri :createdAt "2026-05-20T00:00:00Z")
                  :embeds (vector (list :$type "app.bsky.embed.record#view"
                                        :record child-view)))))
         (post0
          (list :uri uri0
                :author (list :did "did:plc:0")
                :record (list :text "0" :createdAt "2026-05-20T00:00:00Z")
                :embed (list :$type "app.bsky.embed.record#view"
                             :record (funcall make-view uri1
                                              (funcall make-raw-view uri2 uri3)))))
         (leaf7 (list :$type "app.bsky.embed.record#viewRecord"
                      :uri uri7
                      :cid "cid-7"
                      :author (list :did "did:plc:7")
                      :value (list :text "7" :createdAt "2026-05-20T00:00:00Z")))
         (responses
          (list
           (cons uri2
                 (list :uri uri2
                       :embed (list :$type "app.bsky.embed.record#view"
                                    :record (funcall make-view uri3
                                                     (funcall make-raw-view uri4 uri5)))))
           (cons uri4
                 (list :uri uri4
                       :embed (list :$type "app.bsky.embed.record#view"
                                    :record (funcall make-view uri5
                                                     (funcall make-raw-view uri6 uri7)))))
           (cons uri6
                 (list :uri uri6
                       :embed (list :$type "app.bsky.embed.record#view"
                                    :record leaf7)))))
         requests)
    (cl-letf (((symbol-function 'bluesky-conn-get-posts)
               (lambda (_host _handle uris)
                 (push uris requests)
                 (futur-done
                  (list :posts
                        (vconcat
                         (delq nil
                               (mapcar (lambda (u) (cdr (assoc u responses)))
                                       uris))))))))
      (let* ((resolved (futur-blocking-wait-to-get-result
                        (bluesky--posts-resolve-unhydrated-embeds
                         "host" "handle" (list post0))))
             (items (bluesky-model-flatten-posts resolved 0 t)))
        (should (equal (nreverse requests)
                       (list (list uri2) (list uri4) (list uri6))))
        (should (equal (mapcar (lambda (item)
                                 (plist-get (plist-get item :post) :uri))
                               items)
                       (list uri0 uri1 uri2 uri3 uri4 uri5 uri6 uri7)))
        (should-not (bluesky-model-unhydrated-embed-post-uris resolved)))
      ;; Bound to 2 rounds: stops after fetching uri2 and uri4.
      (setq requests nil)
      (let* ((bounded (futur-blocking-wait-to-get-result
                       (bluesky--posts-resolve-unhydrated-embeds
                        "host" "handle" (list post0) 2)))
             (items (bluesky-model-flatten-posts bounded 0 t)))
        (should (equal (nreverse requests)
                       (list (list uri2) (list uri4))))
        (should (equal (mapcar (lambda (item)
                                 (plist-get (plist-get item :post) :uri))
                               items)
                       (list uri0 uri1 uri2 uri3 uri4 uri5 uri6)))
        (should (equal (bluesky-model-unhydrated-embed-post-uris bounded)
                       (list uri6)))))))

(ert-deftest bluesky-posts-resolve-unhydrated-embeds-skips-attempted-uris ()
  (let* ((missing-uri "at://did:plc:2/app.bsky.feed.post/missing")
         (post0
          (list :uri "at://did:plc:0/app.bsky.feed.post/0"
                :author (list :did "did:plc:0")
                :record (list :text "0")
                :embed (list :$type "app.bsky.embed.record#view"
                             :record
                             (list :$type "app.bsky.embed.record#viewRecord"
                                   :uri missing-uri
                                   :author (list :did "did:plc:2")
                                   :value
                                   (list :text "missing"
                                         :embed
                                         (list :$type "app.bsky.embed.record"
                                               :record
                                               (list :uri "at://did:plc:3/app.bsky.feed.post/3"
                                                     :cid "c3")))))))
         (call-count 0))
    (cl-letf (((symbol-function 'bluesky-conn-get-posts)
               (lambda (_host _handle uris)
                 (cl-incf call-count)
                 (should (equal uris (list missing-uri)))
                 (futur-done (list :posts [])))))
      (futur-blocking-wait-to-get-result
       (bluesky--posts-resolve-unhydrated-embeds "host" "handle" (list post0)))
      (should (= call-count 1)))))

(ert-deftest bluesky-thread-resolve-unhydrated-embeds-continues-bounded-rounds ()
  (let* ((uri-root "at://did:plc:r/app.bsky.feed.post/r")
         (uri2 "at://did:plc:2/app.bsky.feed.post/2")
         (uri3 "at://did:plc:3/app.bsky.feed.post/3")
         (uri4 "at://did:plc:4/app.bsky.feed.post/4")
         (uri5 "at://did:plc:5/app.bsky.feed.post/5")
         (raw4 (list :$type "app.bsky.embed.record#viewRecord"
                     :uri uri4
                     :author (list :did "did:plc:4")
                     :value (list :text "4"
                                  :embed (list :$type "app.bsky.embed.record"
                                               :record (list :uri uri5
                                                             :cid "c5")))))
         (raw2 (list :$type "app.bsky.embed.record#viewRecord"
                     :uri uri2
                     :author (list :did "did:plc:2")
                     :value (list :text "2"
                                  :embed (list :$type "app.bsky.embed.record"
                                               :record (list :uri uri3
                                                             :cid "c3")))))
         (root-post (list :uri uri-root
                          :author (list :did "did:plc:r")
                          :record (list :text "root")
                          :embed (list :$type "app.bsky.embed.record#view"
                                       :record raw2)))
         (thread (list :post root-post))
         requests)
    (cl-letf (((symbol-function 'bluesky-conn-get-posts)
               (lambda (_host _handle uris)
                 (push uris requests)
                 (futur-done
                  (list :posts
                        (vconcat
                         (mapcar
                          (lambda (u)
                            (cond
                             ((equal u uri2)
                              (list :uri uri2
                                    :embed
                                    (list :$type "app.bsky.embed.record#view"
                                          :record
                                          (list :$type "app.bsky.embed.record#viewRecord"
                                                :uri uri3
                                                :author (list :did "did:plc:3")
                                                :value (list :text "3")
                                                :embeds
                                                (vector
                                                 (list :$type "app.bsky.embed.record#view"
                                                       :record raw4))))))
                             ((equal u uri4)
                              (list :uri uri4
                                    :embed
                                    (list :$type "app.bsky.embed.record#view"
                                          :record
                                          (list :$type "app.bsky.embed.record#viewRecord"
                                                :uri uri5
                                                :author (list :did "did:plc:5")
                                                :value (list :text "5")))))))
                          uris)))))))
      (let* ((resolved (futur-blocking-wait-to-get-result
                        (bluesky--thread-resolve-unhydrated-embeds
                         "host" "handle" thread)))
             (items (bluesky-model-thread-items resolved)))
        (should (equal (nreverse requests)
                       (list (list uri2) (list uri4))))
        (should (equal (mapcar (lambda (item)
                                 (plist-get (plist-get item :post) :uri))
                               items)
                       (list uri-root uri2 uri3 uri4 uri5)))
        (should-not (bluesky-model-thread-unhydrated-embed-post-uris resolved))))))

(ert-deftest bluesky-notifications-hydrate-nested-embeds-before-attaching ()
  (let* ((quote-uri "at://did:plc:quoter/app.bsky.feed.post/q1")
         (depth1-uri "at://did:plc:one/app.bsky.feed.post/1")
         (depth2-uri "at://did:plc:two/app.bsky.feed.post/2")
         (depth3-uri "at://did:plc:three/app.bsky.feed.post/3")
         (notification
          (list :uri quote-uri
                :cid "q1-cid"
                :author (list :did "did:plc:quoter")
                :reason "quote"
                :reasonSubject depth1-uri
                :record (list :$type "app.bsky.feed.post"
                              :text "quoting chain"
                              :embed (list :$type "app.bsky.embed.record"
                                           :record (list :uri depth1-uri
                                                         :cid "c1")))))
         (depth2-raw
          (list :$type "app.bsky.embed.record#viewRecord"
                :uri depth2-uri
                :author (list :did "did:plc:two")
                :value (list :text "depth 2"
                             :embed (list :$type "app.bsky.embed.record"
                                          :record (list :uri depth3-uri
                                                        :cid "c3")))))
         (hydrated-q1
          (list :uri quote-uri
                :cid "q1-cid"
                :author (list :did "did:plc:quoter")
                :record (plist-get notification :record)
                :embed (list :$type "app.bsky.embed.record#view"
                             :record
                             (list :$type "app.bsky.embed.record#viewRecord"
                                   :uri depth1-uri
                                   :author (list :did "did:plc:one")
                                   :value (list :text "depth 1")
                                   :embeds
                                   (vector (list :$type "app.bsky.embed.record#view"
                                                 :record depth2-raw))))))
         (hydrated-depth2
          (list :uri depth2-uri
                :embed (list :$type "app.bsky.embed.record#view"
                             :record
                             (list :$type "app.bsky.embed.record#viewRecord"
                                   :uri depth3-uri
                                   :author (list :did "did:plc:three")
                                   :value (list :text "depth 3")))))
         requests)
    (cl-letf (((symbol-function 'bluesky-conn-get-posts)
               (lambda (_host _handle uris)
                 (push uris requests)
                 (futur-done
                  (list :posts
                        (vconcat
                         (delq nil
                               (mapcar (lambda (u)
                                         (cond
                                          ((equal u quote-uri) hydrated-q1)
                                          ((equal u depth2-uri) hydrated-depth2)))
                                       uris))))))))
      (let* ((response (futur-blocking-wait-to-get-result
                        (bluesky--notifications-response-resolve-subject-posts
                         "host" "handle"
                         (list :notifications (vector notification)))))
             (resolved (aref (plist-get response :notifications) 0))
             (post (bluesky--notification-post resolved))
             (items (bluesky--notification-items (list resolved))))
        (should (equal (nreverse requests)
                       (list (list quote-uri) (list depth2-uri))))
        (should-not (bluesky-model-unhydrated-embed-post-uris (list post)))
        (should (equal (mapcar (lambda (item)
                                 (plist-get (plist-get item :post) :uri))
                               items)
                       (list quote-uri depth1-uri depth2-uri depth3-uri)))))))

(ert-deftest bluesky-notification-items-register-quoted-posts-for-navigation ()
  (let* ((first-uri "at://did:plc:first/app.bsky.feed.post/first")
         (quote-uri "at://did:plc:quoter/app.bsky.feed.post/q1")
         (quoted-uri "at://did:plc:orig/app.bsky.feed.post/orig")
         (first-notif
          (list :uri first-uri
                :cid "first-cid"
                :author (list :did "did:plc:first" :handle "first.test")
                :reason "reply"
                :record (list :$type "app.bsky.feed.post"
                              :text "first notification"
                              :createdAt "2026-05-20T00:00:00Z")))
         (quoted-view
          (list :$type "app.bsky.embed.record#viewRecord"
                :uri quoted-uri
                :cid "orig-cid"
                :author (list :did "did:plc:orig" :handle "orig.test")
                :value (list :text "quoted body text"
                             :createdAt "2026-05-20T00:00:00Z")
                :likeCount 3))
         (quote-post
          (list :uri quote-uri
                :cid "q1-cid"
                :author (list :did "did:plc:quoter" :handle "quoter.test")
                :record (list :$type "app.bsky.feed.post"
                              :text "quoting you"
                              :createdAt "2026-05-20T00:00:00Z")
                :embed (list :$type "app.bsky.embed.record#view"
                             :record quoted-view)))
         (quote-notif
          (list :uri quote-uri
                :cid "q1-cid"
                :author (list :did "did:plc:quoter" :handle "quoter.test")
                :reason "quote"
                :reasonSubject quoted-uri
                :record (plist-get quote-post :record)
                :bluesky-hydrated-post quote-post))
         (notifications (list first-notif quote-notif))
         (items (bluesky--notification-items notifications))
         (expected-quote-id
          (format "%s/quote/%s"
                  (bluesky--notification-item-id quote-notif)
                  quoted-uri)))
    (should (= (length items) 3))
    (should (equal (mapcar (lambda (item) (plist-get item :render)) items)
                   '(t t nil)))
    (should (equal (plist-get (nth 2 items) :id) expected-quote-id))
    (should (equal (plist-get (plist-get (nth 2 items) :post) :uri)
                   quoted-uri))
    ;; Verify rendered item IDs match registered navigation items and selection
    ;; does not fall back to the first notification.
    (with-temp-buffer
      (bluesky-mode)
      (vui-render
       (vui-list (seq-filter (lambda (item) (plist-get item :render)) items)
                 (lambda (item)
                   (let ((notification (plist-get item :notification))
                         (item-id (plist-get item :id)))
                     (if-let* ((post (plist-get item :post)))
                         (vui-fragment
                          (bluesky-ui-notification "host" notification item-id)
                          (bluesky-ui-post "host" post item-id nil t))
                       (bluesky-ui-notification "host" notification item-id))))
                 (lambda (item) (plist-get item :id))
                 :spacing 0)
       (current-buffer))
      (setq-local bluesky-feed-root
                  (vui-instance--create
                   :state (list :items items
                                :selected-id (plist-get (car items) :id))))
      (setq-local bluesky--selected-id (plist-get (car items) :id))
      ;; Quoted post should be rendered once (inline under quote-notif), not duplicated.
      (goto-char (point-min))
      (should (search-forward "quoted body text" nil t))
      (should-not (search-forward "quoted body text" nil t))
      ;; Selecting point inside the rendered quote selects the quoted post.
      (goto-char (point-min))
      (search-forward "quoted body text")
      (backward-char 1)
      (should (equal (bluesky--item-id-at-point) expected-quote-id))
      (bluesky--sync-selection-from-point)
      (should (equal bluesky--selected-id expected-quote-id))
      (should (equal (plist-get (bluesky--selected-post) :uri) quoted-uri)))
    ;; Liking the quoted post updates the nested quote inside :bluesky-hydrated-post.
    (let* ((updated (bluesky--update-notification-post
                     quote-notif quoted-uri
                     (lambda (post)
                       (bluesky--post-with-updated-action
                        post 'like t "at://did/like/orig"))))
           (updated-quote
            (plist-get (plist-get (plist-get updated :bluesky-hydrated-post)
                                  :embed)
                       :record)))
      (should (= (plist-get updated-quote :likeCount) 4))
      (should (equal (plist-get (plist-get updated-quote :viewer) :like)
                     "at://did/like/orig")))))

(ert-deftest bluesky-mount-feed-buffer-sets-feed-source ()
  (let ((session (list :handle "user.test"))
        (host "https://bsky.social")
        (buffers nil))
    (cl-letf (((symbol-function 'vui-mount)
               (lambda (_component buffer-name)
                 (let ((buf (get-buffer-create buffer-name)))
                   (push buf buffers)
                   (vui-instance--create :buffer buf))))
              ((symbol-function 'pop-to-buffer) #'ignore)
              ((symbol-function 'bluesky--authenticate)
               (lambda (callback &rest _args)
                 (funcall callback host session))))
      (unwind-protect
          (progn
            (bluesky--mount-feed-buffer
             " *bluesky-source-nil*" 'dummy-component host session)
            (with-current-buffer " *bluesky-source-nil*"
              (should-not bluesky-feed-source))
            (bluesky)
            (with-current-buffer bluesky-timeline-buffer-name
              (should (equal bluesky-feed-source '(:type timeline))))
            (bluesky--open-author-timeline "@alice.test" host session)
            (with-current-buffer (bluesky--author-timeline-buffer-name "alice.test")
              (should (equal bluesky-feed-source
                             '(:type author :actor "alice.test"))))
            (bluesky--open-search-timeline "emacs" host session ["elisp"])
            (with-current-buffer (bluesky--search-timeline-buffer-name "emacs")
              (should (equal bluesky-feed-source
                             (list :type 'search
                                   :query "emacs"
                                   :tags ["elisp"]
                                   :title "Search for emacs"))))
            (bluesky--open-custom-feed-timeline
             "at://did:plc:abc/app.bsky.feed.generator/test"
             host session "My Feed")
            (with-current-buffer (bluesky--feed-timeline-buffer-name "My Feed")
              (should (equal bluesky-feed-source
                             '(:type feed
                               :uri "at://did:plc:abc/app.bsky.feed.generator/test"
                               :title "My Feed")))))
        (dolist (buf buffers)
          (when (buffer-live-p buf)
            (kill-buffer buf)))))))

(ert-deftest bluesky-edit-post-keybinding-is-installed ()
  (should (eq (lookup-key bluesky-mode-map (kbd "e"))
              #'bluesky-edit-post))
  (should (eq (lookup-key bluesky--navigation-override-map (kbd "e"))
              #'bluesky-edit-post)))

(ert-deftest bluesky-edit-post-opens-editor-for-selected-post ()
  (let ((post (list :uri "at://did:plc:user/app.bsky.feed.post/rkey1"
                    :cid "cid-1"
                    :indexedAt (format-time-string "%FT%TZ" (current-time) t)
                    :author (list :did "did:plc:user" :handle "user.test")
                    :record (list :text "Hello")))
        edit-args)
    (cl-letf (((symbol-function 'bluesky--selected-post) (lambda () post))
              ((symbol-function 'bluesky-post-edit)
               (lambda (&rest args) (setq edit-args args))))
      (with-temp-buffer
        (bluesky-mode)
        (setq-local bluesky-host "bsky.social")
        (setq-local bluesky-feed-session
                    (list :did "did:plc:user" :handle "user.test"))
        (bluesky-edit-post)
        (should (equal (car edit-args) post))
        (should (equal (plist-get (cdr edit-args) :host) "bsky.social"))
        (should (equal (plist-get (cdr edit-args) :session)
                       (list :did "did:plc:user" :handle "user.test")))
        (should (eq (plist-get (cdr edit-args) :source-buffer)
                    (current-buffer)))))))

(ert-deftest bluesky-edit-post-rejects-missing-or-ineligible-post ()
  ;; No post selected.
  (cl-letf (((symbol-function 'bluesky--selected-post) (lambda () nil)))
    (with-temp-buffer
      (bluesky-mode)
      (should-error (bluesky-edit-post) :type 'user-error)))
  ;; Another user's post.
  (let ((other-post (list :uri "at://did:plc:other/app.bsky.feed.post/rkey1"
                          :cid "cid-1"
                          :indexedAt (format-time-string "%FT%TZ" (current-time) t)
                          :author (list :did "did:plc:other" :handle "other.test")
                          :record (list :text "Not mine"))))
    (cl-letf (((symbol-function 'bluesky--selected-post) (lambda () other-post)))
      (with-temp-buffer
        (bluesky-mode)
        (setq-local bluesky-host "bsky.social")
        (setq-local bluesky-feed-session
                    (list :did "did:plc:user" :handle "user.test"))
        (should-error (bluesky-edit-post) :type 'user-error)))))

(ert-deftest bluesky-highlight-covers-full-post-block-without-gaps ()
  (let* ((post1 (list :uri "at://did/post/1"
                      :cid "cid-1"
                      :author (list :did "did:1"
                                    :handle "one.test"
                                    :displayName "One")
                      :record (list :text "First post\n\nSecond paragraph"
                                    :createdAt "2026-05-20T00:00:00Z")
                      :replyCount 0 :repostCount 0 :quoteCount 0 :likeCount 0))
         (quote-rec (list :$type "app.bsky.embed.record#viewRecord"
                          :uri "at://did/post/q1"
                          :cid "cid-q1"
                          :author (list :did "did:q"
                                        :handle "quoted.test"
                                        :displayName "Quoted")
                          :value (list :text "Quoted text"
                                       :createdAt "2026-05-20T00:00:00Z")))
         (post2 (list :uri "at://did/post/2"
                      :cid "cid-2"
                      :author (list :did "did:2"
                                    :handle "two.test"
                                    :displayName "Two")
                      :record (list :text "Second post"
                                    :createdAt "2026-05-20T00:00:00Z")
                      :embed (list :$type "app.bsky.embed.record#view"
                                   :record quote-rec)))
         (quote-id (bluesky-model-quoted-post-item-id
                    "p2" (bluesky-model-record-view-as-post quote-rec))))
    (with-temp-buffer
      (bluesky-mode)
      (vui-render
       (bluesky-ui-post-list
        nil
        (list (list :id "p1" :post post1 :depth 0 :render t)
              (list :id "p2" :post post2 :depth 0 :render t)))
       (current-buffer))
      ;; Highlighting a regular post produces a single overlay covering every
      ;; line including its trailing newline, leaving the separator outside.
      (bluesky--highlight-selected "p1")
      (should (= (length bluesky-current-post-overlay) 1))
      (let ((ov (car bluesky-current-post-overlay)))
        (should (> (overlay-start ov) (point-min)))
        (should (= (char-before (overlay-end ov)) ?\n))
        (should-not (get-text-property (overlay-end ov) 'bluesky-item-id)))
      ;; Highlighting a newly loaded parent post and selecting its quoted post
      ;; at EOF each produce a single contiguous overlay ending with a newline.
      (bluesky--highlight-new-posts '("p2"))
      (should (= (length bluesky-new-post-overlays) 1))
      (let ((new-ov (car bluesky-new-post-overlays)))
        (should (= (char-before (overlay-end new-ov)) ?\n)))
      (bluesky--highlight-selected quote-id)
      (should (= (length bluesky-current-post-overlay) 1))
      (let ((quote-ov (car bluesky-current-post-overlay)))
        (should (= (overlay-end quote-ov) (point-max)))
        (should (= (char-before (overlay-end quote-ov)) ?\n))))))

(ert-deftest bluesky-arrange-post-tree-combines-self-threads ()
  (let* ((ada "did:plc:ada")
         (bob "did:plc:bob")
         (carol "did:plc:carol")
         (p1 (bluesky-test--post-view "at://ada/1" ada))
         (p2 (bluesky--post-with-context-parent
              (bluesky-test--reply-post-view "at://ada/2" "at://ada/1" "at://ada/1" ada)
              "at://ada/1"))
         (p3 (bluesky--post-with-context-parent
              (bluesky-test--reply-post-view "at://ada/3" "at://ada/1" "at://ada/2" ada)
              "at://ada/2"))
         (bob-reply (bluesky--post-with-context-parent
                     (bluesky-test--reply-post-view "at://bob/1" "at://ada/1" "at://ada/3" bob)
                     "at://ada/3"))
         (carol-reply (bluesky--post-with-context-parent
                       (bluesky-test--reply-post-view "at://carol/1" "at://ada/1" "at://ada/1" carol)
                       "at://ada/1")))
    (let* ((bluesky-combine-self-threads t)
           (arranged (bluesky--arrange-post-tree
                      (list p1 carol-reply p2 p3 bob-reply)))
           (laid-out (bluesky-ui--layout-post-items
                      (bluesky--flatten-feed-posts arranged))))
      (should (equal (mapcar #'bluesky--post-uri arranged)
                     '("at://ada/1" "at://ada/2" "at://ada/3"
                       "at://bob/1" "at://carol/1")))
      (should (equal (mapcar #'bluesky--feed-post-depth arranged)
                     '(0 1 2 3 1)))
      (should (equal (mapcar (lambda (it) (plist-get it :visual-depth)) laid-out)
                     '(0 0 0 1 1)))
      (should (equal (mapcar (lambda (it) (plist-get it :continuation)) laid-out)
                     '(nil t t nil nil))))
    (let* ((bluesky-combine-self-threads nil)
           (arranged (bluesky--arrange-post-tree
                      (list p1 p2 p3 bob-reply)))
           (laid-out (bluesky-ui--layout-post-items
                      (bluesky--flatten-feed-posts arranged))))
      (should (equal (mapcar #'bluesky--feed-post-depth arranged)
                     '(0 1 2 3)))
      (should (equal (mapcar (lambda (it) (plist-get it :visual-depth)) laid-out)
                     '(0 1 2 3)))
      (should (equal (mapcar (lambda (it) (plist-get it :continuation)) laid-out)
                     '(nil nil nil nil))))))

(ert-deftest bluesky-arrange-post-tree-keeps-header-after-quoted-self-thread ()
  (let* ((ada "did:plc:ada")
         (quote-rec (list :$type "app.bsky.embed.record#viewRecord"
                          :uri "at://other/q1" :cid "cid-q1"
                          :author (list :did "did:plc:other" :handle "other.test")
                          :value (list :text "quoted" :createdAt "2026-05-20T00:00:00Z")))
         (p1 (append (bluesky-test--post-view "at://ada/1" ada)
                     (list :embed (list :$type "app.bsky.embed.record#view"
                                        :record quote-rec))))
         (p2 (bluesky--post-with-context-parent
              (bluesky-test--reply-post-view "at://ada/2" "at://ada/1" "at://ada/1" ada)
              "at://ada/1"))
         (bluesky-combine-self-threads t)
         (arranged (bluesky--arrange-post-tree (list p1 p2)))
         (laid-out (bluesky-ui--layout-post-items
                    (seq-filter (lambda (it) (plist-get it :render))
                                (bluesky--flatten-feed-posts arranged)))))
    ;; Stays unindented at visual depth 0 while keeping logical depth 1,
    ;; and keeps its author header since p1 ends with another author's quote.
    (should (equal (mapcar #'bluesky--feed-post-depth arranged) '(0 1)))
    (should (equal (mapcar (lambda (it) (plist-get it :visual-depth)) laid-out)
                   '(0 0)))
    (should (equal (mapcar (lambda (it) (plist-get it :continuation)) laid-out)
                   '(nil nil)))))

(ert-deftest bluesky-arrange-post-tree-requires-direct-reply-to-combine ()
  (let* ((ada "did:plc:ada")
         (p1 (bluesky-test--post-view "at://ada/1" ada))
         ;; Same author attached to p1 via fallback context hint because its
         ;; actual record parent ("at://bob/missing") is absent from the feed.
         (p2 (bluesky--post-with-context-parent
              (bluesky-test--reply-post-view
               "at://ada/2" "at://ada/1" "at://bob/missing" ada)
              "at://ada/1"))
         (bluesky-combine-self-threads t)
         (arranged (bluesky--arrange-post-tree (list p1 p2)))
         (laid-out (bluesky-ui--layout-post-items
                    (bluesky--flatten-feed-posts arranged))))
    ;; Context hint still places p2 under p1, but it is NOT combined.
    (should (equal (mapcar #'bluesky--post-uri arranged)
                   '("at://ada/1" "at://ada/2")))
    (should (equal (mapcar #'bluesky--feed-post-depth arranged) '(0 1)))
    (should (equal (mapcar (lambda (it) (plist-get it :visual-depth)) laid-out)
                   '(0 1)))
    (should (equal (mapcar (lambda (it) (plist-get it :continuation)) laid-out)
                   '(nil nil)))))

(ert-deftest bluesky-fold-and-navigation-preserve-ancestry-for-self-replies ()
  (let* ((ada "did:plc:ada")
         (bob "did:plc:bob")
         (carol "did:plc:carol")
         (a1 (bluesky-test--post-view "at://ada/1" ada))
         (a2 (bluesky--post-with-context-parent
              (bluesky-test--reply-post-view "at://ada/2" "at://ada/1" "at://ada/1" ada)
              "at://ada/1"))
         (c1 (bluesky--post-with-context-parent
              (bluesky-test--reply-post-view "at://carol/1" "at://ada/1" "at://ada/2" carol)
              "at://ada/2"))
         (b1 (bluesky--post-with-context-parent
              (bluesky-test--reply-post-view "at://bob/1" "at://ada/1" "at://ada/1" bob)
              "at://ada/1"))
         (bluesky-combine-self-threads t)
         (thread-items
          (bluesky-model-flatten-thread
           (list :post a1
                 :replies (vector
                           (list :post b1)
                           (list :post a2
                                 :replies (vector (list :post c1)))))))
         (timeline-items
          (bluesky--flatten-feed-posts
           (bluesky--arrange-post-tree (list a1 b1 a2 c1)))))
    (dolist (items (list thread-items timeline-items))
      (let* ((id-a1 (plist-get (nth 0 items) :id))
             (id-a2 (plist-get (nth 1 items) :id))
             (id-c1 (plist-get (nth 2 items) :id))
             (id-b1 (plist-get (nth 3 items) :id))
             (laid-out (bluesky-ui--layout-post-items items)))
        (should (equal (mapcar (lambda (it) (plist-get it :depth)) items)
                       '(0 1 2 1)))
        (should (equal (mapcar (lambda (it) (plist-get it :visual-depth)) laid-out)
                       '(0 0 1 1)))
        (with-temp-buffer
          (bluesky-mode)
          (setq-local bluesky-feed-root
                      (vui-instance--create
                       :state (list :items items :selected-id id-a1)))
          ;; Folding root A1 covers its self-reply A2, A2's child C1, and B1.
          (should (equal (bluesky--thread-descendant-item-ids id-a1)
                         (list id-a2 id-c1 id-b1)))
          (let ((bluesky-thread-folded-item-ids (list id-a1)))
            (should (equal (bluesky--visible-item-ids items)
                           (list id-a1))))
          ;; Folding self-reply A2 covers only C1, never sibling reply B1.
          (should (equal (bluesky--thread-descendant-item-ids id-a2)
                         (list id-c1)))
          (let ((bluesky-thread-folded-item-ids (list id-a2)))
            (should (equal (bluesky--visible-item-ids items)
                           (list id-a1 id-a2 id-b1)))))))))

(ert-deftest bluesky-feed-response-preserves-repost-attribution ()
  (let* ((post (bluesky-test--post-view "at://did/post/1"))
         (reposter (list :did "did:plc:ada" :handle "ada.dev"
                         :displayName "Ada Lovelace"))
         (response
          (list :feed
                (vector
                 (list :post post
                       :reason (list :$type "app.bsky.feed.defs#reasonRepost"
                                     :by reposter)))))
         (feed-posts (bluesky--feed-response-posts response))
         (timeline-posts (bluesky--timeline-response-posts response)))
    (should (equal (plist-get (car feed-posts) :bluesky-repost-by) reposter))
    (should (equal (plist-get (car timeline-posts) :bluesky-repost-by) reposter))))

(provide 'bluesky-test)

;;; bluesky-test.el ends here
