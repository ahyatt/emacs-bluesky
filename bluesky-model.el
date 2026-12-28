;;; bluesky-model.el --- Bluesky app-view model helpers -*- lexical-binding: t; -*-

;; Copyright (c) 2026  Andrew Hyatt <ahyatt@gmail.com>

;; Author: Andrew Hyatt <ahyatt@gmail.com>
;; Assisted-by: ChatGPT:chatgpt-5.5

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

;;; Commentary:
;; Shared helpers for interpreting Bluesky app-view records.  These functions
;; keep navigation and rendering on the same understanding of post ids,
;; embedded records, quote posts, and flattened thread items.

;;; Code:

(require 'cl-lib)
(require 'seq)

(defun bluesky-model-post-id (post)
  "Return a stable id for POST."
  (or (plist-get post :uri)
      (plist-get post :cid)
      (secure-hash 'sha1 (prin1-to-string post))))

(defun bluesky-model-post-uri-p (uri)
  "Return non-nil when URI is an `app.bsky.feed.post' AT URI."
  (and (stringp uri)
       (string-match-p "/app\\.bsky\\.feed\\.post/" uri)))

(defun bluesky-model-post-raw-embed (post)
  "Return the raw repo embed from POST's record or value, if present."
  (plist-get (or (plist-get post :value)
                 (plist-get post :record))
             :embed))

(defun bluesky-model-post-view-embed (post)
  "Return the hydrated view embed for POST, if present."
  (or (plist-get post :embed)
      (let ((embeds (plist-get post :embeds)))
        (and (> (length embeds) 0)
             (aref embeds 0)))))

(defun bluesky-model-quoted-post-item-id (parent-id post)
  "Return the render item id for POST quoted under PARENT-ID."
  (if parent-id
      (format "%s/quote/%s" parent-id (bluesky-model-post-id post))
    (bluesky-model-post-id post)))

(defun bluesky-model-item-id (post &optional parent-id)
  "Return the navigable item id for POST, optionally quoted under PARENT-ID."
  (if parent-id
      (bluesky-model-quoted-post-item-id parent-id post)
    (bluesky-model-post-id post)))

(defun bluesky-model--unique-item-id (base-id seen)
  "Return a unique item id from BASE-ID, updating SEEN."
  (let* ((count (1+ (or (gethash base-id seen) 0)))
         (id (if (= count 1)
                 base-id
               (format "%s#%d" base-id count))))
    (puthash base-id count seen)
    id))

(defun bluesky-model-record-view-as-post (record-view)
  "Return RECORD-VIEW as a post view plist, when possible."
  (when (and record-view
             (plist-get record-view :author)
             (plist-get record-view :value))
    (let ((post (copy-sequence record-view)))
      (setq post (plist-put post :record (plist-get record-view :value)))
      (if (plist-get post :embed)
          post
        (plist-put post :embed
                   (and (> (length (plist-get post :embeds)) 0)
                        (aref (plist-get post :embeds) 0)))))))

(defun bluesky-model-embedded-record-wrapper-p (record-view)
  "Return non-nil when RECORD-VIEW is a wrapper around another record view."
  (let ((type (plist-get record-view :$type)))
    (and (plist-get record-view :record)
         (not (plist-get record-view :author))
         (not (bluesky-model-record-view-as-post record-view))
         (or (null type)
             (equal type "app.bsky.embed.record#view")
             (equal type "app.bsky.embed.record")))))

(defun bluesky-model-embedded-record-unwrap (record-view)
  "Return RECORD-VIEW with any embedded record wrapper layers stripped."
  (while (bluesky-model-embedded-record-wrapper-p record-view)
    (setq record-view (plist-get record-view :record)))
  record-view)

(defun bluesky-model-record-ref-p (record-view)
  "Return non-nil when RECORD-VIEW is an unhydrated AT Protocol strongRef."
  (and (listp record-view)
       (stringp (plist-get record-view :uri))
       (not (plist-get record-view :$type))
       (not (plist-get record-view :author))
       (not (plist-get record-view :value))
       (not (plist-get record-view :record))))

(defun bluesky-model-embedded-record-post (record-view)
  "Return the post view embedded in RECORD-VIEW, when possible."
  (when record-view
    (bluesky-model-record-view-as-post
     (bluesky-model-embedded-record-unwrap record-view))))

(defun bluesky-model-embedded-quote-posts (embed)
  "Return quoted post views embedded in EMBED."
  (let (posts)
    (when embed
      (when-let* ((media (plist-get embed :media)))
        (setq posts (append posts
                            (bluesky-model-embedded-quote-posts media))))
      (when-let* ((record (plist-get embed :record))
                  (post (bluesky-model-embedded-record-post record)))
        (push post posts)))
    (nreverse posts)))

(defun bluesky-model-post-quote-posts (post)
  "Return quoted post views embedded in POST."
  (let ((record (plist-get post :record)))
    (bluesky-model-embedded-quote-posts
     (or (plist-get post :embed)
         (plist-get record :embed)))))

(defun bluesky-model--collect-embed-unhydrated-uris (embed uris &optional visited)
  "Push post URIs inside EMBED needing embed hydration onto URIS.
VISITED tracks active ancestor post URIs to avoid cycles."
  (when embed
    (when-let* ((media (plist-get embed :media)))
      (setq uris (bluesky-model--collect-embed-unhydrated-uris
                  media uris visited)))
    (when-let* ((record (bluesky-model-embedded-record-unwrap
                         (plist-get embed :record))))
      (when (and (plist-get record :author)
                 (or (plist-get record :value)
                     (plist-get record :record)))
        (setq uris (bluesky-model--collect-unhydrated-embed-uris
                    record uris visited)))))
  uris)

(defun bluesky-model--collect-unhydrated-embed-uris (post uris &optional visited)
  "Push post URIs inside POST needing embed hydration onto URIS.
VISITED tracks active ancestor post URIs to avoid cycles."
  (when post
    (let* ((uri (plist-get post :uri))
           (next-visited (if uri (cons uri visited) visited)))
      (if-let* ((view-embed (bluesky-model-post-view-embed post)))
          (setq uris (bluesky-model--collect-embed-unhydrated-uris
                      view-embed uris next-visited))
        (when (and uri
                   (not (member uri visited))
                   (bluesky-model-post-uri-p uri)
                   (bluesky-model-post-raw-embed post))
          (push uri uris)))))
  uris)

(defun bluesky-model-unhydrated-embed-post-uris (posts)
  "Return unique post URIs in POSTS that have unhydrated embeds."
  (let (uris)
    (dolist (post posts)
      (setq uris (bluesky-model--collect-unhydrated-embed-uris post uris)))
    (seq-uniq (nreverse uris) #'equal)))

(defun bluesky-model--apply-hydrated-embed-to-embed
    (embed posts-by-uri &optional visited)
  "Return EMBED with any nested posts hydrated from POSTS-BY-URI.
VISITED tracks active ancestor post URIs to avoid cycles."
  (when embed
    (let ((updated (copy-sequence embed)))
      (when-let* ((media (plist-get embed :media)))
        (setq updated
              (plist-put updated :media
                         (bluesky-model--apply-hydrated-embed-to-embed
                          media posts-by-uri visited))))
      (when-let* ((record (plist-get embed :record)))
        (setq updated
              (plist-put updated :record
                         (bluesky-model--apply-hydrated-embed-to-record
                          record posts-by-uri visited))))
      updated)))

(defun bluesky-model--apply-hydrated-embed-to-record
    (record posts-by-uri &optional visited)
  "Return embedded RECORD hydrated from POSTS-BY-URI.
VISITED tracks active ancestor post URIs to avoid cycles."
  (cond
   ((bluesky-model-embedded-record-wrapper-p record)
    (plist-put (copy-sequence record)
               :record
               (bluesky-model--apply-hydrated-embed-to-record
                (plist-get record :record) posts-by-uri visited)))
   ((and (plist-get record :author)
         (or (plist-get record :value)
             (plist-get record :record)))
    (bluesky-model--apply-hydrated-embeds record posts-by-uri visited))
   (t record)))

(defun bluesky-model--apply-hydrated-embeds (post posts-by-uri visited)
  "Return POST with unhydrated embeds populated from POSTS-BY-URI.
VISITED tracks active ancestor post URIs to avoid cycles."
  (when post
    (let* ((uri (plist-get post :uri))
           (next-visited (if uri (cons uri visited) visited))
           (view-embed (bluesky-model-post-view-embed post)))
      (if view-embed
          (let ((updated (copy-sequence post)))
            (if (plist-get updated :embed)
                (plist-put updated :embed
                           (bluesky-model--apply-hydrated-embed-to-embed
                            (plist-get updated :embed)
                            posts-by-uri next-visited))
              (plist-put updated :embeds
                         (vconcat
                          (mapcar (lambda (embed)
                                    (bluesky-model--apply-hydrated-embed-to-embed
                                     embed posts-by-uri next-visited))
                                  (append (plist-get updated :embeds) nil))))))
        (let* ((hydrated (and uri
                              (not (member uri visited))
                              (gethash uri posts-by-uri)))
               (hydrated-embed (and hydrated
                                    (bluesky-model-post-view-embed hydrated))))
          (if (and hydrated-embed (bluesky-model-post-raw-embed post))
              (let ((resolved-embed
                     (bluesky-model--apply-hydrated-embed-to-embed
                      hydrated-embed posts-by-uri next-visited))
                    (updated (copy-sequence post)))
                (if (plist-get updated :value)
                    (plist-put updated :embeds (vector resolved-embed))
                  (plist-put updated :embed resolved-embed)))
            post))))))

(defun bluesky-model-apply-hydrated-embeds (post posts-by-uri)
  "Return POST with unhydrated embeds populated from POSTS-BY-URI."
  (bluesky-model--apply-hydrated-embeds post posts-by-uri nil))

(defun bluesky-model--collect-thread-unhydrated-embed-uris
    (thread uris include-parent include-replies)
  "Push post URIs in THREAD needing embed hydration onto URIS.
INCLUDE-PARENT non-nil walks `:parent' ancestors.
INCLUDE-REPLIES non-nil walks `:replies' descendants."
  (when thread
    (when-let* ((post (plist-get thread :post)))
      (setq uris (bluesky-model--collect-unhydrated-embed-uris post uris)))
    (when include-parent
      (when-let* ((parent (plist-get thread :parent)))
        (setq uris (bluesky-model--collect-thread-unhydrated-embed-uris
                    parent uris t nil))))
    (when include-replies
      (dolist (reply (append (plist-get thread :replies) nil))
        (setq uris (bluesky-model--collect-thread-unhydrated-embed-uris
                    reply uris nil t)))))
  uris)

(defun bluesky-model-thread-unhydrated-embed-post-uris (thread)
  "Return unique post URIs in THREAD that have unhydrated embeds."
  (seq-uniq
   (nreverse
    (bluesky-model--collect-thread-unhydrated-embed-uris thread nil t t))
   #'equal))

(defun bluesky-model--thread-apply-hydrated-embeds
    (thread posts-by-uri include-parent include-replies)
  "Return THREAD with unhydrated embeds populated from POSTS-BY-URI.
INCLUDE-PARENT non-nil walks `:parent' ancestors.
INCLUDE-REPLIES non-nil walks `:replies' descendants."
  (when thread
    (let ((updated (copy-sequence thread)))
      (when-let* ((post (plist-get updated :post)))
        (setq updated
              (plist-put updated :post
                         (bluesky-model-apply-hydrated-embeds
                          post posts-by-uri))))
      (when include-parent
        (when-let* ((parent (plist-get updated :parent)))
          (setq updated
                (plist-put updated :parent
                           (bluesky-model--thread-apply-hydrated-embeds
                            parent posts-by-uri t nil)))))
      (when include-replies
        (when-let* ((replies (plist-get updated :replies)))
          (setq updated
                (plist-put updated :replies
                           (vconcat
                            (mapcar (lambda (reply)
                                      (bluesky-model--thread-apply-hydrated-embeds
                                       reply posts-by-uri nil t))
                                    (append replies nil)))))))
      updated)))

(defun bluesky-model-thread-apply-hydrated-embeds (thread posts-by-uri)
  "Return THREAD with unhydrated embeds populated from POSTS-BY-URI."
  (bluesky-model--thread-apply-hydrated-embeds thread posts-by-uri t t))

(defcustom bluesky-combine-self-threads t
  "When non-nil, flow sequential self-replies at the same depth.
A direct reply by the same author immediately following its parent is kept at
the parent's indentation depth and rendered as a continuation instead of an
indented reply."
  :type 'boolean
  :group 'bluesky)

(defun bluesky-model-post-author-id (post)
  "Return a stable author identifier for POST, if available."
  (when-let* ((author (plist-get post :author)))
    (or (plist-get author :did)
        (plist-get author :handle))))

(defun bluesky-model-same-author-p (post-a post-b)
  "Return non-nil when POST-A and POST-B share the same author."
  (let ((author-a (bluesky-model-post-author-id post-a))
        (author-b (bluesky-model-post-author-id post-b)))
    (and author-a author-b (equal author-a author-b))))

(defun bluesky-model-post-with-continuation (post continuation)
  "Return a copy of POST annotated with `:bluesky-continuation' CONTINUATION."
  (plist-put (copy-sequence post) :bluesky-continuation (and continuation t)))

(defun bluesky-model-post-continuation-p (post)
  "Return non-nil when POST is a same-author continuation of the previous post."
  (plist-get post :bluesky-continuation))

(defun bluesky-model-flatten-posts
    (posts &optional depth render parent-id seen visual-depth)
  "Return a flat list of navigable POSTS.
DEPTH is the logical reply-tree depth for POSTS.
RENDER is non-nil when POSTS should be rendered as top-level list entries.
PARENT-ID identifies the parent navigation item.
SEEN tracks generated item identifiers.
VISUAL-DEPTH is the visual indentation depth (defaults to DEPTH)."
  (let ((depth (or depth 0))
        (visual-depth (or visual-depth depth 0))
        (seen (or seen (make-hash-table :test 'equal)))
        items)
    (dolist (post posts (nreverse items))
      (let ((id (bluesky-model--unique-item-id
                 (bluesky-model-item-id post parent-id)
                 seen)))
        (push (list :id id :post post :depth depth
                    :visual-depth visual-depth :render render)
              items)
        (dolist (quote (bluesky-model-flatten-posts
                        (bluesky-model-post-quote-posts post)
                        (1+ depth)
                        nil
                        id
                        seen
                        (1+ visual-depth)))
          (push quote items))))))

(defun bluesky-model-flatten-thread
    (thread &optional depth seen continuation visual-depth)
  "Return a flat, depth-first list of posts from THREAD.
THREAD is an `app.bsky.feed.defs#threadViewPost' shape.
DEPTH is the logical reply-tree depth for THREAD.
SEEN tracks generated item identifiers.
CONTINUATION non-nil marks THREAD's post as a same-author continuation.
VISUAL-DEPTH is the visual indentation depth (defaults to DEPTH)."
  (let* ((depth (or depth 0))
         (visual-depth (or visual-depth depth))
         (seen (or seen (make-hash-table :test 'equal)))
         (post (plist-get thread :post))
         (replies (append (plist-get thread :replies) nil))
         (self-reply
          (and bluesky-combine-self-threads
               post
               (cl-find-if (lambda (reply)
                             (bluesky-model-same-author-p
                              post (plist-get reply :post)))
                           replies)))
         (other-replies (if self-reply
                            (cl-remove self-reply replies :test #'eq :count 1)
                          replies))
         items)
    (when post
      (let ((annotated (if continuation
                           (bluesky-model-post-with-continuation post t)
                         post)))
        (dolist (item (bluesky-model-flatten-posts
                       (list annotated) depth t nil seen visual-depth))
          (push item items))))
    (when self-reply
      (dolist (child (bluesky-model-flatten-thread
                      self-reply (1+ depth) seen
                      (null (bluesky-model-post-quote-posts post))
                      visual-depth))
        (push child items)))
    (dolist (reply other-replies)
      (dolist (child (bluesky-model-flatten-thread
                      reply (1+ depth) seen nil (1+ visual-depth)))
        (push child items)))
    (nreverse items)))

(defun bluesky-model-thread-ancestors (thread)
  "Return THREAD's ancestor chain as root-first thread nodes."
  (let (ancestors)
    (while (plist-get thread :parent)
      (setq thread (plist-get thread :parent))
      (push thread ancestors))
    ancestors))

(defun bluesky-model-thread-items (thread)
  "Return a flat list of renderable items for THREAD, including ancestors."
  (let ((seen (make-hash-table :test 'equal))
        prev-post
        items)
    (dolist (ancestor (bluesky-model-thread-ancestors thread))
      (let ((post (plist-get ancestor :post)))
        (when post
          (let* ((cont (and bluesky-combine-self-threads
                            prev-post
                            (bluesky-model-same-author-p prev-post post)
                            (null (bluesky-model-post-quote-posts prev-post))))
                 (annotated (if cont
                                (bluesky-model-post-with-continuation post t)
                              post)))
            (dolist (item (bluesky-model-flatten-posts
                           (list annotated) 0 t nil seen 0))
              (push item items))
            (setq prev-post post)))))
    (let* ((root-post (plist-get thread :post))
           (root-cont (and bluesky-combine-self-threads
                           prev-post root-post
                           (bluesky-model-same-author-p prev-post root-post)
                           (null (bluesky-model-post-quote-posts prev-post)))))
      (append (nreverse items)
              (bluesky-model-flatten-thread thread 0 seen root-cont 0)))))

(provide 'bluesky-model)

;;; bluesky-model.el ends here
