;;; bluesky-ui.el --- Bluesky UI functions -*- lexical-binding: t; -*-

;; Copyright (c) 2024, 2026  Andrew Hyatt <ahyatt@gmail.com>

;; Author: Andrew Hyatt <ahyatt@gmail.com>
;; Assisted-by: ChatGPT:chatgpt-5.5
;; Homepage: https://github.com/ahyatt/emacs-bluesky
;; SPDX-License-Identifier: GPL-3.0-or-later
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

;;; Commentary:
;; This file renders atproto objects.  Rendering is done by inserting directly
;; into the buffer.  Overlays are used to both store the underlying objects when
;; needed, but also to stylize text.

(require 'bluesky-conn)
(require 'bluesky-model)
(require 'plz)
(require 'seq)
(require 'subr-x)
(require 'url-parse)
(require 'url-util)
(require 'vui)

;;; Code:

(defgroup bluesky nil
  "Bluesky client for Emacs."
  :group 'applications)

(defcustom bluesky-image-max-width 250
  "The maximum width of images in the Bluesky UI."
  :type 'integer)

(defcustom bluesky-image-max-height 0.4
  "Maximum thumbnail height as a fraction of the window's text area.
Applies to post images, video thumbnails, and link previews.  When several
windows show a buffer, use the smallest height so thumbnails fit in each."
  :type 'float)

(defcustom bluesky-ui-render-images t
  "Whether to render remote images in Bluesky buffers.
Images are loaded asynchronously through `bluesky-ui--image-queue'."
  :type 'boolean)

(defcustom bluesky-ui-image-loads-per-second 2
  "Maximum number of image downloads to start per second."
  :type 'number)

(defcustom bluesky-ui-use-unicode t
  "Whether to use Unicode symbols in Bluesky buffers when displayable."
  :type 'boolean)

(defvar-local bluesky-ui-after-rerender-hook nil
  "Hook run after `bluesky-ui' rerenders a buffer for async media.")

(defvar-local bluesky-ui--thumbnail-height nil
  "Thumbnail height limit used by the most recent render, in pixels.")

(defface bluesky-author-name
  '((t :inherit bold))
  "Face for author names in Bluesky.")

(defface bluesky-author-handle
  '((t :inherit shadow :height 0.92))
  "Face for author handles in Bluesky.")

(defface bluesky-author-attribute
  '((((type graphic) (background dark))
     :background "#2a303c" :foreground "#9aa5b8" :height 0.84)
    (((type graphic) (background light))
     :background "#eef2f6" :foreground "#57606a" :height 0.84)
    (t :inherit shadow))
  "Face for author attributes in Bluesky.")

(defface bluesky-repost-header
  '((t :inherit (italic shadow) :height 0.86))
  "Face for repost attribution lines in Bluesky.")

(defface bluesky-label
  '((t :inherit warning :height 0.88))
  "Face for labels and content warnings in Bluesky.")

(defface bluesky-time
  '((t :inherit shadow :height 0.92))
  "Face for time in Bluesky UI.")

(defface bluesky-post-separator
  '((((type graphic) (background dark))
     :foreground "#2f3542" :background "#2f3542" :height 10 :extend t)
    (((type graphic) (background light))
     :foreground "#e5e7eb" :background "#e5e7eb" :height 10 :extend t)
    (t :inherit shadow))
  "Face for separators between Bluesky posts.")

(defface bluesky-reply-separator
  '((((type graphic) (background dark))
     :strike-through "#2f3542" :height 0.4)
    (((type graphic) (background light))
     :strike-through "#e5e7eb" :height 0.4)
    (t :inherit shadow))
  "Face for subtle separators before indented Bluesky replies.")

(defface bluesky-post-stats
  '((t :inherit shadow :height 0.88))
  "Face for Bluesky post engagement counts.")

(defface bluesky-post-stats-active
  '((((class color) (background dark))
     :foreground "#bf616a" :weight semi-bold :height 0.88)
    (((class color) (background light))
     :foreground "#cf222e" :weight semi-bold :height 0.88)
    (t :inherit (bold shadow)))
  "Face for active viewer engagement states such as liked or reposted.")

(defface bluesky-thread-bar
  '((((type graphic) (background dark))
     :background "#3b4252")
    (((type graphic) (background light))
     :background "#d1d5db")
    (t :inherit shadow))
  "Face for vertical reply-thread guide bars.")

(defface bluesky-quote-label
  '((t :inherit (bold shadow) :height 0.84))
  "Face for quoted-post labels.")

(defface bluesky-quote-bar
  '((((type graphic) (background dark))
     :background "#5e81ac")
    (((type graphic) (background light))
     :background "#94a3b8")
    (t :inherit shadow))
  "Face for the vertical quote indentation marker.")

(defface bluesky-quote
  '((((type graphic) (background dark))
     :background "#222631" :extend t)
    (((type graphic) (background light))
     :background "#f6f8fa" :extend t)
    (t :inherit default))
  "Background face for quoted Bluesky posts.")

(defface bluesky-mention
  '((t :inherit link))
  "Face for mentions in Bluesky.")

(defface bluesky-hashtag
  '((t :inherit link))
  "Face for hashtags in Bluesky.")

(defface bluesky-link
  '((t :inherit link))
  "Face for links in Bluesky.")

(defface bluesky-external-bar
  '((((type graphic) (background dark))
     :background "#4c566a")
    (((type graphic) (background light))
     :background "#cbd5e1")
    (t :inherit shadow))
  "Face for the vertical accent bar on external link previews.")

(defface bluesky-external-card
  '((((type graphic) (background dark))
     :background "#20242e" :extend t)
    (((type graphic) (background light))
     :background "#f8fafc" :extend t)
    (t :inherit default))
  "Background face for external link preview cards.")

(defface bluesky-external-domain
  '((t :inherit shadow :height 0.84))
  "Face for external website domains.")

(defface bluesky-external-title
  '((t :inherit bold :height 0.96))
  "Face for external website titles.")

(defface bluesky-external-description
  '((t :inherit shadow :height 0.9))
  "Face for external website descriptions.")

(defface bluesky-media
  '((t :inherit font-lock-doc-face :height 0.9))
  "Face for media metadata.")

(defface bluesky-image-placeholder
  '((t :inherit shadow))
  "Face for image placeholders.")

(defface bluesky-filter-banner
  '((t :inherit font-lock-comment-face))
  "Face for filter banner lines rendered above filtered Bluesky posts.")

(defvar bluesky-ui--item-id nil
  "Current navigable Bluesky item id while rendering.")

(defvar bluesky-ui--line-prefix nil
  "Display prefix applied to text nodes in the current render scope.")

(defvar bluesky-ui--thread-depth nil
  "Thread depth applied to text nodes in the current render scope.")

(defvar bluesky-ui--thread-block-id nil
  "Identifier for the rendered post block containing current text nodes.")

(defvar bluesky-ui--quoted-post nil
  "Non-nil while rendering a quoted post.")

(defvar bluesky-ui--base-face nil
  "Background face merged beneath text nodes in the current render scope.")

(defvar bluesky-ui--image-cache (make-hash-table :test 'equal)
  "Image cache keyed by URL.
Values are plists with :status, :image, :url, :buffers, and :error.")

(defvar bluesky-ui--image-queue nil
  "Queue of image keys waiting to be loaded.")

(defvar bluesky-ui--image-timer nil
  "Timer used to drain `bluesky-ui--image-queue'.")

(defun bluesky-ui--graphic-p ()
  "Return non-nil when rendering for a graphical display."
  (display-graphic-p))

(defun bluesky-ui--unicode-p (char)
  "Return non-nil when Unicode CHAR should be used on the current display."
  (and bluesky-ui-use-unicode (char-displayable-p char)))

(defun bluesky-ui--header-separator ()
  "Return the delimiter between author metadata fields."
  (if (bluesky-ui--unicode-p ?·) " · " " | "))

(defun bluesky-ui--stats-separator ()
  "Return the delimiter between engagement stats fields."
  (if (bluesky-ui--unicode-p ?·) "  ·  " "  |  "))

(defun bluesky-ui--merge-face (face base-face)
  "Return FACE with BASE-FACE merged underneath it."
  (cond
   ((null base-face) face)
   ((null face) base-face)
   ((and (listp face) (not (keywordp (car face))))
    (append face (list base-face)))
   (t (list face base-face))))

(defun bluesky-ui--plist-replace-face (props face)
  "Return a copy of PROPS with `:face' set to FACE."
  (let (result replaced)
    (while props
      (let ((k (pop props))
            (v (pop props)))
        (if (eq k :face)
            (progn
              (setq result (nconc result (list :face face)))
              (setq replaced t))
          (setq result (nconc result (list k v))))))
    (unless replaced
      (setq result (nconc result (list :face face))))
    result))

(defun bluesky-ui--plist-without (plist key)
  "Return a copy of PLIST with KEY removed."
  (let (result)
    (while plist
      (let ((k (pop plist))
            (v (pop plist)))
        (unless (eq k key)
          (setq result (nconc result (list k v))))))
    result))

(defun bluesky-ui--text (content &rest props)
  "Return a VUI text node for CONTENT with PROPS.
When `bluesky-ui--item-id' is non-nil, mark the text as belonging to
that navigable item."
  (let ((effective-props
         (if bluesky-ui--base-face
             (bluesky-ui--plist-replace-face
              props
              (bluesky-ui--merge-face (plist-get props :face)
                                      bluesky-ui--base-face))
           props)))
    (apply #'vui-text content
           (append effective-props
                   (when bluesky-ui--line-prefix
                     (list 'line-prefix bluesky-ui--line-prefix
                           'wrap-prefix bluesky-ui--line-prefix))
                   (when bluesky-ui--thread-depth
                     (list 'bluesky-thread-depth
                           bluesky-ui--thread-depth))
                   (when bluesky-ui--thread-block-id
                     (list 'bluesky-thread-block-id
                           bluesky-ui--thread-block-id))
                   (when bluesky-ui--item-id
                     (list 'bluesky-item-id bluesky-ui--item-id))))))

(defun bluesky-ui--chrome-text (content &rest props)
  "Return a non-navigable chrome text node for CONTENT with PROPS.
Carries active thread-folding and prefix properties without
`bluesky-item-id', so separators sit outside post highlight blocks."
  (let ((bluesky-ui--item-id nil)
        (bluesky-ui--base-face nil))
    (apply #'bluesky-ui--text content props)))

(defun bluesky-ui--space (&optional width)
  "Return an item-scoped space node of WIDTH spaces (default 1)."
  (bluesky-ui--text (make-string (or width 1) ?\s)))

(defun bluesky-ui--newline ()
  "Return an item-scoped newline node."
  (bluesky-ui--text "\n"))

(defun bluesky-ui--pad (height)
  "Return an item-scoped vertical padding newline of HEIGHT on graphical frames."
  (when (bluesky-ui--graphic-p)
    (bluesky-ui--text "\n" :face (list :height height))))

(defun bluesky-ui--chrome-pad (height)
  "Return a non-item vertical spacer of HEIGHT on graphical frames."
  (when (bluesky-ui--graphic-p)
    (bluesky-ui--chrome-text "\n" :face (list :height height))))

(defun bluesky-ui--pixel-bar (left-px bar-px right-px bar-face)
  "Return a graphical prefix with LEFT-PX, BAR-PX of BAR-FACE, and RIGHT-PX."
  (concat
   (if (> left-px 0)
       (propertize " " 'display `(space :width (,left-px)))
     "")
   (propertize " " 'display `(space :width (,bar-px)) 'face bar-face)
   (if (> right-px 0)
       (propertize " " 'display `(space :width (,right-px)))
     "")))

(defun bluesky-ui--thread-prefix (depth)
  "Return the line/wrap prefix for a thread reply at DEPTH."
  (when (and depth (> depth 0))
    (if (bluesky-ui--graphic-p)
        (apply #'concat
               (make-list depth
                          (bluesky-ui--pixel-bar 10 2 10 'bluesky-thread-bar)))
      (let ((bar (propertize (if (bluesky-ui--unicode-p ?│) "│ " "| ")
                             'face 'bluesky-thread-bar)))
        (apply #'concat (make-list depth (concat "  " bar)))))))

(defun bluesky-ui--quote-prefix (depth)
  "Return the line/wrap prefix for a quoted post at thread DEPTH."
  (let ((thread-prefix (or (bluesky-ui--thread-prefix depth) "")))
    (if (bluesky-ui--graphic-p)
        (concat thread-prefix
                (bluesky-ui--pixel-bar 10 3 6 'bluesky-quote-bar))
      (concat thread-prefix
              "  "
              (propertize (if (bluesky-ui--unicode-p ?│) "│ " "| ")
                          'face 'bluesky-quote-bar)))))

(defun bluesky-ui--external-prefix (base-prefix)
  "Return the line/wrap prefix for an external link card under BASE-PREFIX."
  (let ((base (or base-prefix "")))
    (if (bluesky-ui--graphic-p)
        (concat base (bluesky-ui--pixel-bar 2 2 8 'bluesky-external-bar))
      (concat base
              (propertize (if (bluesky-ui--unicode-p ?│) "│ " "| ")
                          'face 'bluesky-external-bar)))))

(defun bluesky-ui-relative-time (timestr)
  "Transform TIMESTR to a relative time string for showing users.
TIMESTR is a string such as 2024-11-29T22:31:30.465Z."
  (if (not timestr)
      "unknown time"
    (let* ((time (date-to-time timestr))
           (now (current-time))
           (diff (time-subtract now time))
           (diff-seconds (time-to-seconds diff)))
      (cond
       ((< diff-seconds 60) "just now")
       ((< diff-seconds 120) "1 minute ago")
       ((< diff-seconds 3600) (format "%d minutes ago" (/ diff-seconds 60)))
       ((< diff-seconds 7200) "1 hour ago")
       ((< diff-seconds 86400) (format "%d hours ago" (/ diff-seconds 3600)))
       ((< diff-seconds 172800) "yesterday")
       ((< diff-seconds 604800) (format "%d days ago" (/ diff-seconds 86400)))
       (t (format-time-string "%F" time))))))

(defun bluesky-ui--nodes (&rest items)
  "Return a flat list of non-nil VUI nodes from ITEMS."
  (let (result)
    (dolist (item items (nreverse result))
      (cond
       ((null item) nil)
       ((and (listp item) (not (vui-vnode-p item)))
        (dolist (node item)
          (when node
            (push node result))))
       (t
        (push item result))))))

(defun bluesky-ui--fragment (&rest children)
  "Return a VUI fragment with nil CHILDREN removed."
  (apply #'vui-fragment (apply #'bluesky-ui--nodes children)))

(defun bluesky-ui-item-list (items render-fn key-fn)
  "Render ITEMS with RENDER-FN and KEY-FN into a keyed VUI fragment.
Unlike `vui-list', no unpropertized blank lines are injected between items,
keeping vertical thread guides and self-thread continuations seamless."
  (let (children)
    (dolist (item items)
      (when-let* ((vnode (funcall render-fn item)))
        (when (and key-fn (vui-vnode-p vnode))
          (setf (vui-vnode-key vnode) (funcall key-fn item)))
        (push vnode children)))
    (apply #'vui-fragment (nreverse children))))

(defun bluesky-ui--non-empty-node-p (node)
  "Return non-nil when VUI NODE renders visible content."
  (cond
   ((null node) nil)
   ((vui-vnode-text-p node)
    (let ((content (vui-vnode-text-content node)))
      (and (stringp content) (not (string-empty-p content)))))
   ((vui-vnode-fragment-p node)
    (seq-some #'bluesky-ui--non-empty-node-p
              (vui-vnode-fragment-children node)))
   ((listp node)
    (seq-some #'bluesky-ui--non-empty-node-p node))
   (t t)))

(defun bluesky-ui--node-ends-with-newline-p (node)
  "Return non-nil when VUI NODE ends with a newline."
  (cond
   ((null node) nil)
   ((vui-vnode-newline-p node) t)
   ((vui-vnode-text-p node)
    (let ((content (vui-vnode-text-content node)))
      (and (stringp content) (string-suffix-p "\n" content))))
   ((vui-vnode-fragment-p node)
    (let ((children (seq-filter #'bluesky-ui--non-empty-node-p
                                (vui-vnode-fragment-children node))))
      (and children
           (bluesky-ui--node-ends-with-newline-p (car (last children))))))
   ((listp node)
    (let ((children (seq-filter #'bluesky-ui--non-empty-node-p node)))
      (and children
           (bluesky-ui--node-ends-with-newline-p (car (last children))))))
   (t nil)))

(defun bluesky-ui--vstack (&rest children)
  "Stack non-empty CHILDREN vertically using item-scoped newlines.
Unlike `vui-vstack', the separating newlines carry the active
`bluesky-ui--item-id' and prefix properties so highlight overlays extend
uniformly across every line of a post."
  (let ((items (seq-filter #'bluesky-ui--non-empty-node-p
                           (apply #'bluesky-ui--nodes children)))
        result)
    (while items
      (push (pop items) result)
      (when items
        (push (bluesky-ui--newline) result)))
    (apply #'vui-fragment (nreverse result))))

(defun bluesky-ui--image-interval ()
  "Return the image queue polling interval."
  (/ 1.0 (max 0.1 bluesky-ui-image-loads-per-second)))

(defun bluesky-ui--image-entry-put (key &rest props)
  "Update image cache entry KEY with PROPS."
  (let ((entry (copy-sequence (or (gethash key bluesky-ui--image-cache)
                                  (list :status 'queued :url key)))))
    (while props
      (setq entry (plist-put entry (pop props) (pop props))))
    (puthash key entry bluesky-ui--image-cache)
    entry))

(defun bluesky-ui--rerender-preserving-position ()
  "Rerender the current VUI buffer while preserving point and window starts."
  ;; VUI restores positions relative to the rendered content.  Keeping old
  ;; character offsets would move point when an image replaces its placeholder.
  (vui-rerender vui--root-instance)
  (save-excursion
    (run-hooks 'bluesky-ui-after-rerender-hook)))

(defun bluesky-ui--image-rerender-buffers (buffers)
  "Rerender live VUI BUFFERS that requested an image."
  (dolist (buffer buffers)
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (when (bound-and-true-p vui--root-instance)
          (bluesky-ui--rerender-preserving-position))))))

(defun bluesky-ui--image-queue-running-p ()
  "Return non-nil if the image queue timer is active."
  (and bluesky-ui--image-timer
       (memq bluesky-ui--image-timer timer-list)))

(defun bluesky-ui--ensure-image-timer ()
  "Ensure the image queue timer is running."
  (unless (bluesky-ui--image-queue-running-p)
    (setq bluesky-ui--image-timer
          (run-with-timer 0
                          (bluesky-ui--image-interval)
                          #'bluesky-ui--image-queue-tick))))

(defun bluesky-ui--image-queue-tick ()
  "Start the next queued image download, respecting the timer rate."
  (let (key entry)
    (while (and bluesky-ui--image-queue (not key))
      (let* ((candidate (pop bluesky-ui--image-queue))
             (candidate-entry (gethash candidate bluesky-ui--image-cache)))
        (when (eq (plist-get candidate-entry :status) 'queued)
          (setq key candidate
                entry candidate-entry))))
    (if (not key)
        (when (and bluesky-ui--image-timer
                   (not bluesky-ui--image-queue))
          (cancel-timer bluesky-ui--image-timer)
          (setq bluesky-ui--image-timer nil))
      (bluesky-ui--image-entry-put key :status 'loading)
      (plz 'get (plist-get entry :url)
        :as 'binary
        :then (lambda (data)
                (let* ((image (ignore-errors (create-image data nil 'data)))
                       (updated (bluesky-ui--image-entry-put
                                 key
                                 :status (if image 'ready 'error)
                                 :image image
                                 :error (unless image "Unable to create image"))))
                  (bluesky-ui--image-rerender-buffers
                   (plist-get updated :buffers))))
        :else (lambda (err)
                (let ((updated (bluesky-ui--image-entry-put
                                key
                                :status 'error
                                :error err)))
                  (bluesky-ui--image-rerender-buffers
                   (plist-get updated :buffers))))))))

(defun bluesky-ui--enqueue-image (key url)
  "Record that the current buffer wants image KEY from URL."
  (let* ((buffer (current-buffer))
         (entry (or (gethash key bluesky-ui--image-cache)
                    (bluesky-ui--image-entry-put key
                                                 :status 'queued
                                                 :url url
                                                 :buffers nil)))
         (buffers (plist-get entry :buffers)))
    (unless (memq buffer buffers)
      (setq entry (bluesky-ui--image-entry-put key :buffers (cons buffer buffers))))
    (when (eq (plist-get entry :status) 'queued)
      (unless (member key bluesky-ui--image-queue)
        (setq bluesky-ui--image-queue
              (append bluesky-ui--image-queue (list key))))
      (bluesky-ui--ensure-image-timer))
    entry))

(defun bluesky-ui--blob-url (host did cid)
  "Return the Bluesky blob URL for CID from DID on HOST."
  (format "https://%s/xrpc/com.atproto.sync.getBlob?did=%s&cid=%s"
          host
          (url-hexify-string did)
          (url-hexify-string cid)))

(defun bluesky-ui--image-node (image &rest properties)
  "Return a VUI text node displaying IMAGE with PROPERTIES."
  (when image
    (bluesky-ui--text " " 'display (append image properties))))

(defun bluesky-ui--async-image-node (key url &rest properties)
  "Return a VUI node for image KEY loaded from URL with PROPERTIES."
  (when (and bluesky-ui-render-images key url)
    (let ((entry (bluesky-ui--enqueue-image key url)))
      (pcase (plist-get entry :status)
        ('ready
         (apply #'bluesky-ui--image-node (plist-get entry :image) properties))
        ('error
         (bluesky-ui--text "[image failed]" :face 'bluesky-image-placeholder))
        (_
         (bluesky-ui--text "[image]" :face 'bluesky-image-placeholder))))))

(defun bluesky-ui--image-by-url-node (url &rest properties)
  "Return a VUI image node for URL with PROPERTIES, or nil if URL is missing."
  (when url
    (apply #'bluesky-ui--async-image-node url url properties)))

(defun bluesky-ui--thumbnail-max-height ()
  "Return the thumbnail height limit for the current buffer, in pixels."
  (let ((windows (or (get-buffer-window-list (current-buffer) nil t)
                     (list (selected-window)))))
    (max 1 (floor (* bluesky-image-max-height
                     (apply #'min (mapcar (lambda (window)
                                            (window-body-height window t))
                                          windows)))))))

(defun bluesky-ui--resize-thumbnails (_window-or-frame)
  "Update thumbnails when a window's height limit changes."
  (when (and bluesky-ui-render-images
             bluesky-ui--thumbnail-height
             (bound-and-true-p vui--root-instance)
             (/= bluesky-ui--thumbnail-height
                 (bluesky-ui--thumbnail-max-height)))
    (bluesky-ui--rerender-preserving-position)))

(defun bluesky-ui--thumbnail-node (url)
  "Return an asynchronous thumbnail for URL, bounded by the viewport."
  (when (and url bluesky-ui-render-images)
    (setq bluesky-ui--thumbnail-height (bluesky-ui--thumbnail-max-height))
    ;; VUI's resize handling can skip height-only changes.  Rerender only
    ;; when the thumbnail limit actually changes, preserving content position.
    (add-hook 'window-size-change-functions
              #'bluesky-ui--resize-thumbnails nil t)
    (bluesky-ui--async-image-node
     url url :max-width bluesky-image-max-width
     :max-height bluesky-ui--thumbnail-height)))

(defun bluesky-ui--lines (&rest children)
  "Stack non-empty CHILDREN onto separate lines with item-scoped newlines.
Each child that does not already end with a newline receives one."
  (let ((items (seq-filter #'bluesky-ui--non-empty-node-p
                           (apply #'bluesky-ui--nodes children)))
        result)
    (dolist (item items)
      (push item result)
      (unless (bluesky-ui--node-ends-with-newline-p item)
        (push (bluesky-ui--newline) result)))
    (apply #'vui-fragment (nreverse result))))

(defun bluesky-ui--section-gap (height)
  "Return a subtle vertical section gap of HEIGHT in GUI or blank line in TTY."
  (if (bluesky-ui--graphic-p)
      (bluesky-ui--pad height)
    (bluesky-ui--newline)))

(defun bluesky-ui--avatar-gap ()
  "Return horizontal spacing between an author avatar and display name."
  (if (bluesky-ui--graphic-p)
      (bluesky-ui--text " " 'display '(space :width (7)))
    (bluesky-ui--space)))

(defun bluesky-ui--avatar-node (url)
  "Return a VUI node for an author avatar loaded from URL.
Pending or failed avatars are omitted so they do not clutter the author line."
  (when (and bluesky-ui-render-images url)
    (let ((entry (bluesky-ui--enqueue-image url url)))
      (when (eq (plist-get entry :status) 'ready)
        (bluesky-ui--fragment
         (bluesky-ui--image-node (plist-get entry :image)
                                 :height '(1.2 . em)
                                 :ascent 'center)
         (bluesky-ui--avatar-gap))))))

(defun bluesky-ui--author-attributes-node (author)
  "Return a VUI node for AUTHOR's relationship badges, or nil."
  (let* ((viewer (plist-get author :viewer))
         (muted (and viewer (not (eq (plist-get viewer :muted) :json-false))
                     (plist-get viewer :muted)))
         (blocked (and viewer (not (eq (plist-get viewer :blockedBy) :json-false))
                       (plist-get viewer :blockedBy)))
         (following (plist-get viewer :following))
         (attributes (append
                      (when muted '("Muted"))
                      (when blocked '("Blocked"))
                      (when following '("Following")))))
    (when attributes
      (let ((label (string-join attributes ", ")))
        (bluesky-ui--fragment
         (bluesky-ui--space (if (bluesky-ui--graphic-p) 2 1))
         (bluesky-ui--text (if (bluesky-ui--graphic-p)
                               (format " %s " label)
                             (format "[%s]" label))
                           :face 'bluesky-author-attribute))))))

(defun bluesky-ui-author (author &optional omit-attributes)
  "Return a VUI node for AUTHOR.
When OMIT-ATTRIBUTES is non-nil, omit relationship badges such as Following."
  (bluesky-ui--fragment
   (bluesky-ui--avatar-node (plist-get author :avatar))
   (bluesky-ui--text (or (plist-get author :displayName) (plist-get author :handle) "")
                     :face 'bluesky-author-name)
   (bluesky-ui--space)
   (bluesky-ui--text (concat "@" (or (plist-get author :handle) ""))
                     :face 'bluesky-author-handle)
   (unless omit-attributes
     (bluesky-ui--author-attributes-node author))))

(defun bluesky-ui--repost-header (reposter)
  "Return a VUI node attributing a repost to REPOSTER."
  (when reposter
    (let ((name (or (plist-get reposter :displayName)
                    (when-let* ((handle (plist-get reposter :handle)))
                      (concat "@" handle))
                    "someone"))
          (icon (if (bluesky-ui--unicode-p ?↻) "↻ " "")))
      (bluesky-ui--text (format "%sReposted by %s" icon name)
                        :face 'bluesky-repost-header))))

(defun bluesky-ui-byte-to-char-index (text byte-offset)
  "Convert UTF-8 BYTE-OFFSET into a zero-based character index in TEXT."
  (if (eq (length text) (string-bytes text))
      byte-offset
    (length
     (decode-coding-string
      (substring (encode-coding-string text 'utf-8) 0 byte-offset)
      'utf-8 t))))

(defun bluesky-ui--facet-face (facet)
  "Return the face for FACET."
  (when-let* ((features (plist-get facet :features))
              (feature (and (> (length features) 0) (aref features 0)))
              (type (cadr (split-string (plist-get feature :$type) "#"))))
    (pcase type
      ("mention" 'bluesky-mention)
      ("hashtag" 'bluesky-hashtag)
      ("link" 'bluesky-link))))

(defun bluesky-ui-text-with-facets (text facets)
  "Return VUI nodes for TEXT styled according to FACETS."
  (let ((pos 0)
        nodes)
    (dolist (facet (sort (append facets nil)
                         (lambda (a b)
                           (< (plist-get (plist-get a :index) :byteStart)
                              (plist-get (plist-get b :index) :byteStart)))))
      (let* ((index (plist-get facet :index))
             (start (bluesky-ui-byte-to-char-index text
                                                   (plist-get index :byteStart)))
             (end (bluesky-ui-byte-to-char-index text
                                                 (plist-get index :byteEnd))))
        (when (< pos start)
          (push (bluesky-ui--text (substring text pos start)) nodes))
        (push (bluesky-ui--text (substring text start end)
                                :face (bluesky-ui--facet-face facet)
                                'bluesky facet)
              nodes)
        (setq pos end)))
    (when (< pos (length text))
      (push (bluesky-ui--text (substring text pos)) nodes))
    (nreverse nodes)))

(defun bluesky-ui--image-url-for-reference (host ref author-did)
  "Return image URL for REF from HOST.
REF can be a URL or a blob reference.  AUTHOR-DID is the uploading DID."
  (cond
   ((null ref) nil)
   ((stringp ref) ref)
   (t (bluesky-ui--blob-url
       host author-did
       (plist-get (plist-get ref :ref) :$link)))))

(defun bluesky-ui--external-domain (uri)
  "Return a clean host name for external link URI, or nil."
  (when (and (stringp uri) (not (string-empty-p uri)))
    (when-let* ((host (url-host (url-generic-parse-url uri))))
      (unless (string-empty-p host)
        (string-remove-prefix "www." host)))))

(defun bluesky-ui-external (host external author-did)
  "Return a VUI node for EXTERNAL on HOST.
AUTHOR-DID is the DID of the post author."
  (let* ((thumb-url (bluesky-ui--image-url-for-reference
                     host (plist-get external :thumb) author-did))
         (domain (bluesky-ui--external-domain (plist-get external :uri)))
         (title (or (plist-get external :title) ""))
         (description (or (plist-get external :description) ""))
         (bluesky-ui--line-prefix
          (bluesky-ui--external-prefix bluesky-ui--line-prefix))
         (bluesky-ui--base-face
          (if (bluesky-ui--graphic-p)
              'bluesky-external-card
            bluesky-ui--base-face))
         (thumb-node (bluesky-ui--thumbnail-node thumb-url)))
    (bluesky-ui--lines
     (bluesky-ui--pad 0.25)
     thumb-node
     (when thumb-node
       (bluesky-ui--pad 0.2))
     (when domain
       (bluesky-ui--text domain
                         :face 'bluesky-external-domain
                         'bluesky external))
     (unless (string-empty-p title)
       (bluesky-ui--text title
                         :face 'bluesky-external-title
                         'bluesky external))
     (unless (string-empty-p description)
       (bluesky-ui--text description
                         :face 'bluesky-external-description
                         'bluesky external))
     (bluesky-ui--pad 0.25))))

(defun bluesky-ui--aspect-ratio-text (aspect-ratio)
  "Return a readable string for ASPECT-RATIO."
  (when aspect-ratio
    (let ((width (plist-get aspect-ratio :width))
          (height (plist-get aspect-ratio :height)))
      (when (and width height)
        (format (if (bluesky-ui--unicode-p ?×) "%s×%s" "%sx%s")
                width height)))))

(defun bluesky-ui--json-truthy-p (value)
  "Return non-nil when VALUE represents true in Bluesky JSON data."
  (and value (not (eq value :json-false))))

(defun bluesky-ui--viewer-state-text (viewer)
  "Return readable action state text for VIEWER."
  (let ((states (delq nil
                      (list (when (plist-get viewer :like)
                              (if (bluesky-ui--unicode-p ?♥) "♥ liked" "liked"))
                            (when (plist-get viewer :repost)
                              (if (bluesky-ui--unicode-p ?↻) "↻ reposted" "reposted"))
                            (when (bluesky-ui--json-truthy-p
                                   (plist-get viewer :bookmarked))
                              (if (bluesky-ui--unicode-p ?★) "★ bookmarked" "bookmarked"))))))
    (when states
      (string-join states ", "))))

(defun bluesky-ui--viewer-flags (viewer)
  "Return readable moderation/action flags from VIEWER."
  (delq nil
        (list (when (bluesky-ui--json-truthy-p
                     (plist-get viewer :threadMuted))
                "thread muted")
              (when (bluesky-ui--json-truthy-p
                     (plist-get viewer :replyDisabled))
                "replies disabled")
              (when (bluesky-ui--json-truthy-p
                     (plist-get viewer :embeddingDisabled))
                "embedding disabled"))))

(defun bluesky-ui--label-text (label)
  "Return readable text for LABEL."
  (or (plist-get label :val)
      (plist-get label :uri)
      (plist-get label :cid)
      (plist-get label :src)
      "unknown"))

(defun bluesky-ui-labels (post)
  "Return a VUI node for POST labels and moderation flags."
  (let* ((labels (seq-filter #'identity (append (plist-get post :labels) nil)))
         (label-texts (mapcar #'bluesky-ui--label-text labels))
         (flags (bluesky-ui--viewer-flags (plist-get post :viewer)))
         (all (append label-texts flags)))
    (when all
      (bluesky-ui--text (format "[%s]" (string-join all ", "))
                        :face 'bluesky-label))))

(defun bluesky-ui--count-label (count singular &optional plural)
  "Return COUNT followed by SINGULAR or PLURAL."
  (format "%d %s" count (if (= count 1) singular (or plural (concat singular "s")))))

(defun bluesky-ui--stats-counts-text (post)
  "Return the engagement counts string for POST without viewer state."
  (string-join
   (list
    (bluesky-ui--count-label (or (plist-get post :replyCount) 0) "reply" "replies")
    (bluesky-ui--count-label (or (plist-get post :repostCount) 0) "repost")
    (bluesky-ui--count-label (or (plist-get post :quoteCount) 0) "quote")
    (bluesky-ui--count-label (or (plist-get post :likeCount) 0) "like"))
   (bluesky-ui--stats-separator)))

(defun bluesky-ui--stats-text (post)
  "Return a compact, readable stats string for POST."
  (let ((counts (bluesky-ui--stats-counts-text post))
        (viewer (bluesky-ui--viewer-state-text (plist-get post :viewer))))
    (if viewer
        (concat counts (bluesky-ui--stats-separator) viewer)
      counts)))

(defun bluesky-ui--stats-node (post)
  "Return a VUI node for POST's engagement stats."
  (let ((counts (bluesky-ui--stats-counts-text post))
        (viewer (bluesky-ui--viewer-state-text (plist-get post :viewer)))
        (stats-props (append
                      (when bluesky-ui--item-id
                        (list 'bluesky-stats-item-id bluesky-ui--item-id))
                      (when bluesky-ui--base-face
                        (list 'bluesky-stats-base-face
                              bluesky-ui--base-face)))))
    (if viewer
        (bluesky-ui--fragment
         (apply #'bluesky-ui--text
                (concat counts (bluesky-ui--stats-separator))
                :face 'bluesky-post-stats
                stats-props)
         (apply #'bluesky-ui--text
                viewer
                :face 'bluesky-post-stats-active
                stats-props))
      (apply #'bluesky-ui--text
             counts
             :face 'bluesky-post-stats
             stats-props))))

(defun bluesky-ui--stats-bounds (item-id)
  "Return rendered stats (START . END) spans for ITEM-ID in reverse order."
  (let ((pos (point-min))
        ranges)
    (while (< pos (point-max))
      (let ((next (or (next-single-property-change
                       pos 'bluesky-stats-item-id nil (point-max))
                      (point-max))))
        (when (equal (get-text-property pos 'bluesky-stats-item-id) item-id)
          (push (cons pos next) ranges))
        (setq pos next)))
    ranges))

(defun bluesky-ui--format-stats-string (post props)
  "Return a propertized stats string for POST preserving context PROPS."
  (let* ((base-face (plist-get props 'bluesky-stats-base-face))
         (clean-props (bluesky-ui--plist-without props 'face))
         (counts-face (bluesky-ui--merge-face 'bluesky-post-stats base-face))
         (active-face (bluesky-ui--merge-face 'bluesky-post-stats-active
                                              base-face))
         (counts (bluesky-ui--stats-counts-text post))
         (viewer (bluesky-ui--viewer-state-text (plist-get post :viewer))))
    (if viewer
        (concat
         (apply #'propertize
                (concat counts (bluesky-ui--stats-separator))
                'face counts-face
                clean-props)
         (apply #'propertize viewer 'face active-face clean-props))
      (apply #'propertize counts 'face counts-face clean-props))))

(defun bluesky-ui-update-post-stats (item-id post)
  "Update the rendered engagement stats for ITEM-ID in place from POST.
Return non-nil when at least one rendered stats span was updated."
  (let ((ranges (bluesky-ui--stats-bounds item-id)))
    (when ranges
      (let ((inhibit-read-only t))
        (save-excursion
          (dolist (bounds ranges)
            (let* ((start (car bounds))
                   (end (cdr bounds))
                   (props (text-properties-at start))
                   (replacement (bluesky-ui--format-stats-string post props)))
              (goto-char start)
              (insert replacement)
              (delete-region (point) (+ (point) (- end start)))))))
      t)))

(defun bluesky-ui--notification-reason-text (reason)
  "Return a readable notification phrase for REASON."
  (pcase reason
    ("like" "liked your post")
    ("repost" "reposted your post")
    ("follow" "followed you")
    ("mention" "mentioned you")
    ("reply" "replied to you")
    ("quote" "quoted your post")
    ("starterpack-joined" "joined from your starter pack")
    ("verified" "verified you")
    ("unverified" "removed your verification")
    ("like-via-repost" "liked a post you reposted")
    ("repost-via-repost" "reposted a post you reposted")
    ("subscribed-post" "posted")
    ("contact-match" "matched a contact")
    (_ (or reason "notified you"))))

(defun bluesky-ui-notification (host notification &optional item-id)
  "Return a VUI node for NOTIFICATION from HOST.
HOST is accepted for symmetry with post rendering and future media handling."
  (ignore host)
  (let* ((author (plist-get notification :author))
         (reason (plist-get notification :reason))
         (is-read (bluesky-ui--json-truthy-p
                   (plist-get notification :isRead)))
         (bluesky-ui--item-id (or item-id (plist-get notification :uri))))
    (bluesky-ui--fragment
     (bluesky-ui--separator 0)
     (bluesky-ui--lines
      (bluesky-ui--pad 0.35)
      (bluesky-ui--fragment
       (bluesky-ui-author author t)
       (bluesky-ui--space)
       (bluesky-ui--text (bluesky-ui--notification-reason-text reason)
                         :face 'bluesky-repost-header)
       (bluesky-ui--text (bluesky-ui--header-separator) :face 'bluesky-time)
       (bluesky-ui--text (bluesky-ui-relative-time
                          (plist-get notification :indexedAt))
                         :face 'bluesky-time)
       (unless is-read
         (bluesky-ui--fragment
          (bluesky-ui--space)
          (bluesky-ui--text "[unread]" :face 'bluesky-label))))
      (bluesky-ui--pad 0.35)))))

(defun bluesky-ui--separator (&optional depth)
  "Return a non-navigable post separator for thread DEPTH."
  (let ((depth (or depth 0)))
    (if (bluesky-ui--graphic-p)
        (if (= depth 0)
            (let ((bluesky-ui--line-prefix nil))
              (bluesky-ui--chrome-text "\n" :face 'bluesky-post-separator))
          (bluesky-ui--chrome-text
           (concat (propertize " " 'display '(space :align-to right)) "\n")
           :face 'bluesky-reply-separator))
      (let* ((ch (if (bluesky-ui--unicode-p ?─) ?─ ?-))
             (width (max 16 (- 64 (* 4 depth)))))
        (bluesky-ui--chrome-text
         (concat (make-string width ch) "\n")
         :face 'bluesky-post-separator)))))

(defun bluesky-ui-video (video)
  "Return a VUI node for VIDEO embed view."
  (let* ((thumbnail (plist-get video :thumbnail))
         (presentation (plist-get video :presentation))
         (aspect (bluesky-ui--aspect-ratio-text
                  (plist-get video :aspectRatio)))
         (label (if (bluesky-ui--unicode-p ?▶) "▶ Video" "[video]"))
         (sep (if (bluesky-ui--unicode-p ?·) " · " " ")))
    (bluesky-ui--lines
     (bluesky-ui--thumbnail-node thumbnail)
     (bluesky-ui--text
      (string-join (delq nil (list label presentation aspect)) sep)
      :face 'bluesky-media
      'bluesky video))))

(defun bluesky-ui--record-ref-label (uri)
  "Return a placeholder label for unhydrated embedded record URI."
  (cond
   ((bluesky-model-post-uri-p uri) "[quoted post]")
   ((and (stringp uri) (string-match-p "/app\\.bsky\\.feed\\.generator/" uri))
    "[quoted feed]")
   ((and (stringp uri) (string-match-p "/app\\.bsky\\.graph\\.list/" uri))
    "[quoted list]")
   ((and (stringp uri) (string-match-p "/app\\.bsky\\.graph\\.starterpack/" uri))
    "[quoted starter pack]")
   (t "[quoted record]")))

(defun bluesky-ui-embedded-record (host record-view depth)
  "Return a VUI node for embedded RECORD-VIEW on HOST."
  (let ((type (plist-get record-view :$type)))
    (cond
     ((bluesky-model-embedded-record-wrapper-p record-view)
      (bluesky-ui-embedded-record host (plist-get record-view :record) depth))
     ((bluesky-model-record-view-as-post record-view)
      (bluesky-ui-quoted-post host
                              (bluesky-model-record-view-as-post record-view)
                              (or depth 0)))
     ((bluesky-model-record-ref-p record-view)
      (bluesky-ui--text (bluesky-ui--record-ref-label
                         (plist-get record-view :uri))
                        :face 'bluesky-author-attribute))
     ((equal type "app.bsky.embed.record#viewBlocked")
      (bluesky-ui--text "[blocked quoted record]"
                        :face 'bluesky-author-attribute))
     ((equal type "app.bsky.embed.record#viewNotFound")
      (bluesky-ui--text "[quoted record not found]"
                        :face 'bluesky-author-attribute))
     ((equal type "app.bsky.embed.record#viewDetached")
      (bluesky-ui--text "[quoted record detached]"
                        :face 'bluesky-author-attribute))
     (record-view
      (bluesky-ui--text (format "[unsupported quoted record: %s]"
                                (or type "unknown"))
                        :face 'bluesky-author-attribute)))))

(defun bluesky-ui-quoted-post (host post depth)
  "Return a quoted POST from HOST with a visible indentation marker."
  (let* ((item-id (bluesky-model-quoted-post-item-id bluesky-ui--item-id post))
         (bluesky-ui--line-prefix (bluesky-ui--quote-prefix (or depth 0)))
         (bluesky-ui--base-face (when (bluesky-ui--graphic-p) 'bluesky-quote))
         (bluesky-ui--quoted-post t))
    (bluesky-ui-post host post item-id 0 t)))

(defun bluesky-ui-embed-body (host embed author-did &optional depth)
  "Return VUI nodes for EMBED media from HOST.
AUTHOR-DID is the DID of the author of the post.  Quoted records are not
included."
  (when embed
    (let ((type (plist-get embed :$type)))
      (bluesky-ui--fragment
       (when (or (equal type "app.bsky.embed.images#view")
                 (equal type "app.bsky.embed.images"))
         (mapcar
          (lambda (image)
            (when-let* ((image-url
                         (or (plist-get image :thumb)
                             (bluesky-ui--image-url-for-reference
                              host (plist-get image :image) author-did))))
              (bluesky-ui--thumbnail-node image-url)))
          (append (plist-get embed :images) nil)))
       (when-let* ((external (plist-get embed :external)))
         (bluesky-ui-external host external author-did))
       (when (or (equal type "app.bsky.embed.video#view")
                 (equal type "app.bsky.embed.video"))
         (bluesky-ui-video embed))
       (when-let* ((media (plist-get embed :media)))
         (bluesky-ui-embed-body host media author-did depth))))))

(defun bluesky-ui-embed-record (host embed depth)
  "Return VUI nodes for EMBED's quoted record from HOST."
  (when-let* ((record (plist-get embed :record)))
    (bluesky-ui-embedded-record host record depth)))

(defun bluesky-ui-embed (host embed author-did &optional depth)
  "Return VUI nodes for EMBED from HOST.
AUTHOR-DID is the DID of the author of the post."
  (when embed
    (bluesky-ui--fragment
     (bluesky-ui-embed-body host embed author-did depth)
     (when (and (plist-get embed :media)
                (plist-get embed :record))
       (bluesky-ui--newline))
     (bluesky-ui-embed-record host embed depth))))

(defun bluesky-ui-record (host record author-did &optional depth view-embed)
  "Return a VUI node for RECORD on HOST."
  (bluesky-ui--fragment
   (bluesky-ui-text-with-facets (or (plist-get record :text) "")
                                (plist-get record :facets))
   (bluesky-ui--newline)
   (bluesky-ui-embed host (or view-embed (plist-get record :embed))
                     author-did depth)))

(defun bluesky-ui-record-text (record)
  "Return a VUI node for RECORD's text."
  (let ((text (or (plist-get record :text) "")))
    (unless (string-empty-p text)
      (bluesky-ui--fragment
       (bluesky-ui-text-with-facets text (plist-get record :facets))))))

(defun bluesky-ui--unavailable-post-text (post)
  "Return display text for an unavailable POST view."
  (pcase (plist-get post :$type)
    ("app.bsky.feed.defs#blockedPost" "[blocked post]")
    ("app.bsky.feed.defs#notFoundPost" "[post not found]")
    (_ "[post unavailable]")))

(defun bluesky-ui-post
    (host post &optional item-id depth omit-separator continuation)
  "Return a VUI node for POST from HOST.
ITEM-ID identifies the navigable item, DEPTH is its visual indentation depth,
OMIT-SEPARATOR suppresses the leading post separator, and CONTINUATION omits
the repeated author header and heavy divider for a self-thread part."
  (let* ((record (plist-get post :record))
         (author (plist-get post :author))
         (author-did (plist-get author :did))
         (depth (or depth 0))
         (continuation (and (not bluesky-ui--quoted-post) continuation))
         (repost-by (and (not bluesky-ui--quoted-post)
                         (plist-get post :bluesky-repost-by)))
         (post-prefix (or bluesky-ui--line-prefix
                          (bluesky-ui--thread-prefix depth))))
    (let* ((post-item-id (or item-id (bluesky-model-post-id post)))
           (bluesky-ui--item-id post-item-id)
           (bluesky-ui--line-prefix post-prefix)
           (bluesky-ui--thread-depth depth)
           (bluesky-ui--thread-block-id
            (or bluesky-ui--thread-block-id post-item-id))
           (filter-banner (and (not bluesky-ui--quoted-post)
                               (plist-get post :bluesky-filter-banner)))
           (filter-banner-node
            (when (and (stringp filter-banner)
                       (not (string-empty-p filter-banner)))
              (bluesky-ui--text
               filter-banner
               :face (or (plist-get post :bluesky-filter-banner-face)
                         'bluesky-filter-banner))))
           (separator-node
            (cond
             ((or omit-separator bluesky-ui--quoted-post) nil)
             (continuation
              (if (bluesky-ui--graphic-p)
                  (bluesky-ui--chrome-pad 0.2)
                (bluesky-ui--chrome-text "\n")))
             (t (bluesky-ui--separator depth)))))
      (if (not record)
          (bluesky-ui--fragment
           separator-node
           (bluesky-ui--lines
            (bluesky-ui--pad 0.35)
            filter-banner-node
            (when bluesky-ui--quoted-post
              (bluesky-ui--text "Quoted post" :face 'bluesky-quote-label))
            (when bluesky-ui--quoted-post
              (bluesky-ui--pad 0.2))
            (when (and author (not continuation))
              (bluesky-ui-author author))
            (bluesky-ui--text (bluesky-ui--unavailable-post-text post)
                              :face 'bluesky-author-attribute)
            (bluesky-ui--pad 0.35)))
        (let* ((embed (or (plist-get post :embed)
                          (plist-get record :embed)))
               (embed-body-node (bluesky-ui-embed-body host embed author-did depth))
               (embed-record-node (bluesky-ui-embed-record host embed depth))
               (labels-node (bluesky-ui-labels post))
               (text-node (bluesky-ui-record-text record))
               (repost-node (bluesky-ui--repost-header repost-by))
               (header-node
                (unless continuation
                  (bluesky-ui--fragment
                   (bluesky-ui-author author t)
                   (bluesky-ui--text (bluesky-ui--header-separator)
                                     :face 'bluesky-time)
                   (bluesky-ui--text (bluesky-ui-relative-time
                                      (plist-get record :createdAt))
                                     :face 'bluesky-time)
                   (bluesky-ui--author-attributes-node author))))
               (body-node
                (bluesky-ui--lines
                 (bluesky-ui--pad (if continuation 0.25 0.35))
                 filter-banner-node
                 repost-node
                 (when repost-node (bluesky-ui--pad 0.2))
                 (when bluesky-ui--quoted-post
                   (bluesky-ui--text "Quoted post" :face 'bluesky-quote-label))
                 (when bluesky-ui--quoted-post
                   (bluesky-ui--pad 0.2))
                 header-node
                 (when header-node (bluesky-ui--pad 0.3))
                 labels-node
                 (when labels-node (bluesky-ui--pad 0.2))
                 text-node
                 (when (and (bluesky-ui--non-empty-node-p text-node)
                            (bluesky-ui--non-empty-node-p embed-body-node))
                   (bluesky-ui--pad 0.3))
                 embed-body-node
                 (when (or (bluesky-ui--non-empty-node-p text-node)
                           (bluesky-ui--non-empty-node-p embed-body-node))
                   (bluesky-ui--section-gap 0.35))
                 (bluesky-ui--stats-node post)
                 (bluesky-ui--pad (if continuation 0.25 0.35)))))
          (if (bluesky-ui--non-empty-node-p embed-record-node)
              (if (bluesky-ui--node-ends-with-newline-p embed-record-node)
                  ;; Embedded hydrated quoted post (its own navigable block).
                  (bluesky-ui--fragment
                   separator-node
                   body-node
                   (bluesky-ui--chrome-pad 0.2)
                   embed-record-node
                   (bluesky-ui--chrome-pad 0.25))
                ;; Non-post quoted record placeholder belongs to parent item.
                (bluesky-ui--fragment
                 separator-node
                 body-node
                 (bluesky-ui--lines
                  embed-record-node
                  (bluesky-ui--pad 0.25))))
            (bluesky-ui--fragment
             separator-node
             body-node)))))))

(defun bluesky-ui--layout-post-items (items)
  "Compute visual indentation and continuation layout for rendered post ITEMS.
Each element of ITEMS is a plist with `:id', `:post', `:depth' (logical reply
depth), and optional `:reply-to-uri' (the confirmed direct reply parent URI).
Returns a list of layout plists containing `:id', `:post', `:depth',
`:visual-depth', and `:continuation' without mutating ITEMS."
  (let (ancestors prev-entry result)
    (dolist (item items (nreverse result))
      (let* ((depth (or (plist-get item :depth) 0))
             (post (plist-get item :post))
             (reply-to-uri (plist-get item :reply-to-uri)))
        (while (and ancestors
                    (>= (plist-get (car ancestors) :depth) depth))
          (pop ancestors))
        (let* ((parent (car ancestors))
               (can-combine
                (and bluesky-combine-self-threads
                     reply-to-uri
                     (if parent
                         (and (eq prev-entry parent)
                              (not (plist-get parent :combined-self))
                              (equal reply-to-uri
                                     (plist-get (plist-get parent :post) :uri))
                              (bluesky-model-same-author-p
                               (plist-get parent :post) post))
                       (and prev-entry
                            (= (plist-get prev-entry :depth) 0)
                            (equal reply-to-uri
                                   (plist-get (plist-get prev-entry :post) :uri))
                            (bluesky-model-same-author-p
                             (plist-get prev-entry :post) post)))))
               (combine-base (when can-combine (or parent prev-entry)))
               (visual-depth
                (cond
                 (can-combine (plist-get combine-base :visual-depth))
                 (parent (1+ (plist-get parent :visual-depth)))
                 (t depth)))
               (continuation
                (and can-combine
                     (null (bluesky-model-post-quote-posts
                            (plist-get combine-base :post)))))
               (entry (list :id (plist-get item :id)
                            :post post
                            :depth depth
                            :visual-depth visual-depth
                            :continuation continuation
                            :combined-self nil)))
          (when (and can-combine parent)
            (plist-put parent :combined-self t))
          (push entry ancestors)
          (setq prev-entry entry)
          (push entry result))))))

(defun bluesky-ui-post-list (host items)
  "Render navigable post ITEMS from HOST as a VUI list node.
Non-rendered items (such as embedded quotes tracked for navigation) are skipped
automatically, and self-thread visual layout is computed in a single pass."
  (let ((rendered (bluesky-ui--layout-post-items
                   (seq-filter (lambda (item) (plist-get item :render))
                               items))))
    (bluesky-ui-item-list
     rendered
     (lambda (item)
       (bluesky-ui-post host
                        (plist-get item :post)
                        (plist-get item :id)
                        (plist-get item :visual-depth)
                        nil
                        (plist-get item :continuation)))
     (lambda (item) (plist-get item :id)))))

(defun bluesky-ui-notification-list (host items)
  "Render navigable notification ITEMS from HOST as a VUI list node."
  (bluesky-ui-item-list
   (seq-filter (lambda (item) (plist-get item :render)) items)
   (lambda (item)
     (let ((notification (plist-get item :notification))
           (item-id (plist-get item :id)))
       (if-let* ((post (plist-get item :post)))
           (vui-fragment
            (bluesky-ui-notification host notification item-id)
            (bluesky-ui-post host post item-id nil t))
         (bluesky-ui-notification host notification item-id))))
   (lambda (item) (plist-get item :id))))

(provide 'bluesky-ui)
;;; bluesky-ui.el ends here
