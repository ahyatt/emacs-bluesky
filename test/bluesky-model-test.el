;;; bluesky-model-test.el --- Tests for Bluesky app-view model helpers -*- lexical-binding: t; -*-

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
(require 'bluesky-model)

(defun bluesky-model-test--post (uri &optional embed)
  "Return a minimal post view with URI and EMBED."
  (append (list :uri uri
                :cid (concat uri "-cid")
                :author (list :did "did:plc:author")
                :record (list :text uri :createdAt "2026-05-20T00:00:00Z"))
          (when embed
            (list :embed embed))))

(defun bluesky-model-test--record-view (uri)
  "Return a minimal embedded record view for URI."
  (list :$type "app.bsky.embed.record#viewRecord"
        :uri uri
        :cid (concat uri "-cid")
        :author (list :did "did:plc:quoted")
        :value (list :text uri :createdAt "2026-05-20T00:00:00Z")))

(ert-deftest bluesky-model-unwraps-embedded-record-view ()
  (let* ((record (bluesky-model-test--record-view "at://did/one/post"))
         (wrapper (list :$type "app.bsky.embed.record#view"
                        :record record))
         (post (bluesky-model-embedded-record-post wrapper)))
    (should (equal (plist-get post :uri) "at://did/one/post"))
    (should (equal (plist-get (plist-get post :record) :text)
                   "at://did/one/post"))))

(ert-deftest bluesky-model-unwraps-raw-embed-record-strong-ref ()
  (let* ((ref (list :uri "at://did:plc:x/app.bsky.feed.post/three"
                    :cid "cid-three"))
         (raw-wrapper (list :$type "app.bsky.embed.record"
                            :record ref))
         (unwrapped (bluesky-model-embedded-record-unwrap raw-wrapper)))
    (should (bluesky-model-embedded-record-wrapper-p raw-wrapper))
    (should (equal unwrapped ref))
    (should (bluesky-model-record-ref-p unwrapped))
    (should-not (bluesky-model-embedded-record-post raw-wrapper))))

(ert-deftest bluesky-model-collects-and-hydrates-deep-unhydrated-embeds ()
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
          (bluesky-model-test--post
           depth0-uri
           (list :$type "app.bsky.embed.record#view"
                 :record depth1-view)))
         (depth3-view (bluesky-model-test--record-view depth3-uri))
         (posts-by-uri (make-hash-table :test #'equal)))
    (should (equal (bluesky-model-unhydrated-embed-post-uris (list depth0-post))
                   (list depth2-uri)))
    (puthash depth2-uri
             (list :uri depth2-uri
                   :embed (list :$type "app.bsky.embed.recordWithMedia#view"
                                :media (list :$type "app.bsky.embed.images#view"
                                             :images [])
                                :record (list :record depth3-view)))
             posts-by-uri)
    (let* ((hydrated (bluesky-model-apply-hydrated-embeds depth0-post
                                                          posts-by-uri))
           (items (bluesky-model-flatten-posts (list hydrated) 0 t)))
      (should (equal (mapcar (lambda (item)
                               (plist-get (plist-get item :post) :uri))
                             items)
                     (list depth0-uri depth1-uri depth2-uri depth3-uri)))
      (should-not (bluesky-model-unhydrated-embed-post-uris (list hydrated))))))

(ert-deftest bluesky-model-apply-hydrated-embeds-resolves-fetched-descendants ()
  (let* ((depth5-uri "at://did:plc:five/app.bsky.feed.post/5")
         (depth4-uri "at://did:plc:four/app.bsky.feed.post/4")
         (depth3-uri "at://did:plc:three/app.bsky.feed.post/3")
         (depth2-uri "at://did:plc:two/app.bsky.feed.post/2")
         (depth1-uri "at://did:plc:one/app.bsky.feed.post/1")
         (depth0-uri "at://did:plc:zero/app.bsky.feed.post/0")
         (depth4-view
          (list :$type "app.bsky.embed.record#viewRecord"
                :uri depth4-uri
                :cid "cid-4"
                :author (list :did "did:plc:four")
                :value (list :text "depth 4"
                             :createdAt "2026-05-20T00:00:00Z"
                             :embed (list :$type "app.bsky.embed.record"
                                          :record (list :uri depth5-uri
                                                        :cid "cid-5")))))
         (depth3-view
          (list :$type "app.bsky.embed.record#viewRecord"
                :uri depth3-uri
                :cid "cid-3"
                :author (list :did "did:plc:three")
                :value (list :text "depth 3" :createdAt "2026-05-20T00:00:00Z")
                :embeds (vector (list :$type "app.bsky.embed.record#view"
                                      :record depth4-view))))
         (depth2-view
          (list :$type "app.bsky.embed.record#viewRecord"
                :uri depth2-uri
                :cid "cid-2"
                :author (list :did "did:plc:two")
                :value (list :text "depth 2"
                             :createdAt "2026-05-20T00:00:00Z"
                             :embed (list :$type "app.bsky.embed.record"
                                          :record (list :uri depth3-uri
                                                        :cid "cid-3")))))
         (depth1-view
          (list :$type "app.bsky.embed.record#viewRecord"
                :uri depth1-uri
                :cid "cid-1"
                :author (list :did "did:plc:one")
                :value (list :text "depth 1" :createdAt "2026-05-20T00:00:00Z")
                :embeds (vector (list :$type "app.bsky.embed.record#view"
                                      :record depth2-view))))
         (depth0-post
          (bluesky-model-test--post
           depth0-uri
           (list :$type "app.bsky.embed.record#view"
                 :record depth1-view)))
         (depth5-view (bluesky-model-test--record-view depth5-uri))
         (posts-by-uri (make-hash-table :test #'equal)))
    (puthash depth2-uri
             (list :uri depth2-uri
                   :embed (list :$type "app.bsky.embed.record#view"
                                :record depth3-view))
             posts-by-uri)
    (puthash depth4-uri
             (list :uri depth4-uri
                   :embed (list :$type "app.bsky.embed.record#view"
                                :record depth5-view))
             posts-by-uri)
    (let* ((hydrated (bluesky-model-apply-hydrated-embeds depth0-post
                                                          posts-by-uri))
           (items (bluesky-model-flatten-posts (list hydrated) 0 t)))
      (should (equal (mapcar (lambda (item)
                               (plist-get (plist-get item :post) :uri))
                             items)
                     (list depth0-uri depth1-uri depth2-uri
                           depth3-uri depth4-uri depth5-uri)))
      (should-not (bluesky-model-unhydrated-embed-post-uris (list hydrated))))))

(ert-deftest bluesky-model-apply-hydrated-embeds-guards-against-cycles ()
  (let* ((uri-a "at://did:plc:a/app.bsky.feed.post/a")
         (uri-b "at://did:plc:b/app.bsky.feed.post/b")
         (record-a
          (list :$type "app.bsky.embed.record#viewRecord"
                :uri uri-a
                :author (list :did "did:plc:a")
                :value (list :text "a"
                             :embed (list :$type "app.bsky.embed.record"
                                          :record (list :uri uri-b
                                                        :cid "cid-b")))))
         (record-b
          (list :$type "app.bsky.embed.record#viewRecord"
                :uri uri-b
                :author (list :did "did:plc:b")
                :value (list :text "b"
                             :embed (list :$type "app.bsky.embed.record"
                                          :record (list :uri uri-a
                                                        :cid "cid-a")))))
         (post-a (list :uri uri-a
                       :author (list :did "did:plc:a")
                       :record (list :text "a"
                                     :embed (list :$type "app.bsky.embed.record"
                                                  :record (list :uri uri-b
                                                                :cid "cid-b")))))
         (posts-by-uri (make-hash-table :test #'equal)))
    (puthash uri-a
             (list :uri uri-a
                   :embed (list :$type "app.bsky.embed.record#view"
                                :record record-b))
             posts-by-uri)
    (puthash uri-b
             (list :uri uri-b
                   :embed (list :$type "app.bsky.embed.record#view"
                                :record record-a))
             posts-by-uri)
    (let ((hydrated (bluesky-model-apply-hydrated-embeds post-a posts-by-uri)))
      (should (plist-get hydrated :embed))
      (should-not (bluesky-model-unhydrated-embed-post-uris (list hydrated))))))

(ert-deftest bluesky-model-thread-hydrates-ancestor-and-reply-embeds ()
  (let* ((parent-uri "at://did:plc:parent/app.bsky.feed.post/p")
         (reply-uri "at://did:plc:reply/app.bsky.feed.post/r")
         (raw-embed (list :$type "app.bsky.embed.record"
                          :record (list :uri "at://did:plc:q/app.bsky.feed.post/q"
                                        :cid "q-cid")))
         (parent-post (list :uri parent-uri
                            :author (list :did "did:plc:parent")
                            :record (list :text "parent" :embed raw-embed)))
         (reply-post (list :uri reply-uri
                           :author (list :did "did:plc:reply")
                           :record (list :text "reply" :embed raw-embed)))
         (focal-post (bluesky-model-test--post "at://did:plc:f/app.bsky.feed.post/f"))
         (thread (list :post focal-post
                       :parent (list :post parent-post)
                       :replies (vector (list :post reply-post))))
         (hydrated-embed (list :$type "app.bsky.embed.record#view"
                               :record (bluesky-model-test--record-view
                                        "at://did:plc:q/app.bsky.feed.post/q")))
         (posts-by-uri (make-hash-table :test #'equal)))
    (should (equal (bluesky-model-thread-unhydrated-embed-post-uris thread)
                   (list parent-uri reply-uri)))
    (puthash parent-uri (list :uri parent-uri :embed hydrated-embed) posts-by-uri)
    (puthash reply-uri (list :uri reply-uri :embed hydrated-embed) posts-by-uri)
    (let ((updated (bluesky-model-thread-apply-hydrated-embeds thread posts-by-uri)))
      (should (equal (plist-get (plist-get (plist-get updated :parent) :post) :embed)
                     hydrated-embed))
      (should (equal (plist-get (plist-get (aref (plist-get updated :replies) 0) :post)
                                :embed)
                     hydrated-embed))
      (should-not (bluesky-model-thread-unhydrated-embed-post-uris updated)))))

(ert-deftest bluesky-model-flattens-quoted-posts-as-navigation-items ()
  (let* ((quote (bluesky-model-test--record-view "at://did/quote/post"))
         (post (bluesky-model-test--post
                "at://did/root/post"
                (list :$type "app.bsky.embed.record#view"
                      :record quote)))
         (items (bluesky-model-flatten-posts (list post) 0 t)))
    (should (= (length items) 2))
    (should (plist-get (nth 0 items) :render))
    (should-not (plist-get (nth 1 items) :render))
    (should (equal (plist-get (nth 1 items) :depth) 1))
    (should (string-match-p "/quote/at://did/quote/post"
                            (plist-get (nth 1 items) :id)))))

(ert-deftest bluesky-model-thread-items-include-ancestors ()
  (let* ((ancestor-post (bluesky-model-test--post "at://did/root/post"))
         (child-post (bluesky-model-test--post "at://did/child/post"))
         (thread (list :post child-post
                       :parent (list :post ancestor-post)))
         (items (bluesky-model-thread-items thread)))
    (should (equal (mapcar (lambda (item)
                             (plist-get (plist-get item :post) :uri))
                           items)
                   '("at://did/root/post" "at://did/child/post")))))

(ert-deftest bluesky-model-flatten-thread-combines-self-replies ()
  (let* ((ada (list :did "did:plc:ada" :handle "ada.dev"))
         (bob (list :did "did:plc:bob" :handle "bob.dev"))
         (p1 (list :uri "at://ada/1" :cid "c1" :author ada
                   :record (list :text "1/2")))
         (p2 (list :uri "at://ada/2" :cid "c2" :author ada
                   :record (list :text "2/2")))
         (p2-branch (list :uri "at://ada/2b" :cid "c2b" :author ada
                          :record (list :text "branch")))
         (bob-reply (list :uri "at://bob/1" :cid "cb1" :author bob
                          :record (list :text "reply")))
         (thread (list :post p1
                       :replies (vector
                                 (list :post bob-reply)
                                 (list :post p2)
                                 (list :post p2-branch))))
         (bluesky-combine-self-threads t)
         (items (bluesky-model-flatten-thread thread)))
    ;; Primary self-reply follows immediately at visual depth 0 as a
    ;; continuation while preserving logical depth 1; other replies and
    ;; branching self-replies are indented at visual depth 1.
    (should (equal (mapcar (lambda (it) (plist-get (plist-get it :post) :uri)) items)
                   '("at://ada/1" "at://ada/2" "at://bob/1" "at://ada/2b")))
    (should (equal (mapcar (lambda (it) (plist-get it :depth)) items)
                   '(0 1 1 1)))
    (should (equal (mapcar (lambda (it) (plist-get it :visual-depth)) items)
                   '(0 0 1 1)))
    (should (equal (mapcar (lambda (it)
                             (bluesky-model-post-continuation-p
                              (plist-get it :post)))
                           items)
                   '(nil t nil nil)))))

(provide 'bluesky-model-test)

;;; bluesky-model-test.el ends here
