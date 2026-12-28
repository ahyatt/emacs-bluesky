;;; bluesky.el --- A Bluesky client -*- lexical-binding: t; -*-

;; Copyright (c) 2024, 2026  Andrew Hyatt <ahyatt@gmail.com>

;; Author: Andrew Hyatt <ahyatt@gmail.com>
;; Assisted-by: ChatGPT:chatgpt-5.5
;; Homepage: https://github.com/ahyatt/emacs-bluesky
;; Package-Requires: ((emacs "30.1") (plz "0.9.0") (futur "1.7") (vui "1.0.0"))
;; Keywords: outlines, hypermedia
;; Version: 0.1.4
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
;; bluesky is a client for the Bluesky social network, following the atproto
;; spec.  It should be compatible with any other server following that spec.
;; Emacs is not always so capable in the UI department, but this tries to render
;; everything important as clearly as possible.

;;; Code:

(require 'bluesky-conn)
(require 'bluesky-model)
(require 'bluesky-post)
(require 'bluesky-ui)
(require 'auth-source)
(require 'browse-url)
(require 'cl-lib)
(require 'futur)
(require 'seq)
(require 'subr-x)
(require 'vui)

(defgroup bluesky nil
  "Bluesky client for Emacs."
  :group 'applications)

(defcustom bluesky-default-host "bsky.social"
  "The default host of the Bluesky server."
  :type 'string
  :group 'bluesky)

(defcustom bluesky-timeline-reply-display 'context
  "How replies should appear in the home timeline.
The value `standalone' shows only the followed reply post, matching the
traditional timeline behavior.  The value `hide' omits timeline entries that
are replies.  The value `context' renders the reply with the root and direct
parent posts supplied by the feed entry, when available."
  :type '(choice (const :tag "Show replies as standalone posts" standalone)
                 (const :tag "Hide replies" hide)
                 (const :tag "Show available reply context" context))
  :group 'bluesky)

(defconst bluesky-timeline-buffer-name "*Bluesky Timeline*"
  "The name of the Bluesky timeline buffer.")

(defconst bluesky-author-timeline-buffer-name-format "*Bluesky Author: %s*"
  "Format string for Bluesky author timeline buffer names.")

(defconst bluesky-search-timeline-buffer-name-format "*Bluesky Search: %s*"
  "Format string for Bluesky search timeline buffer names.")

(defconst bluesky-tag-timeline-buffer-name-format "*Bluesky Tag: #%s*"
  "Format string for Bluesky tag timeline buffer names.")

(defconst bluesky-feed-timeline-buffer-name-format "*Bluesky Feed: %s*"
  "Format string for Bluesky custom feed timeline buffer names.")

(defconst bluesky-notifications-buffer-name "*Bluesky Notifications*"
  "The name of the Bluesky notifications buffer.")

(defconst bluesky-notifications-buffer-name-format "*Bluesky Notifications: %s*"
  "Format string for filtered Bluesky notifications buffer names.")

(defconst bluesky-thread-buffer-name "*Bluesky Thread*"
  "The name of the Bluesky thread buffer.")

(defconst bluesky-thread-buffer-snippet-width 48
  "Maximum width of the snippet in Bluesky thread buffer names.")

(defconst bluesky-max-embed-hydration-rounds 4
  "Maximum number of `getPosts' rounds used to hydrate nested embeds.")

(defface bluesky-heading
  '((t :inherit bold :height 1.2))
  "Face for Bluesky buffer headings.")

(defface bluesky-error
  '((t :inherit error))
  "Face for Bluesky errors.")

(defface bluesky-muted
  '((t :inherit shadow))
  "Face for subdued Bluesky UI text.")

(defface bluesky-current-post
  '((((class color) (background dark))
     :background "#2b3f4a" :extend t)
    (((class color) (background light))
     :background "#e5f4fb" :extend t)
    (t :inherit highlight :extend t))
  "Face for the currently selected Bluesky post.")

(defface bluesky-new-post
  '((((class color) (background dark))
     :background "#243b2d" :extend t)
    (((class color) (background light))
     :background "#e8f6e8" :extend t)
    (t :inherit secondary-selection :extend t))
  "Face for posts introduced by the most recent Bluesky load.")

(defvar-local bluesky--navigation-override-mode nil
  "Non-nil when Bluesky navigation keys should override minor modes.")

(defvar bluesky--navigation-override-map
  (make-sparse-keymap)
  "High-precedence keymap for Bluesky navigation.")

(let ((map bluesky--navigation-override-map))
  (define-key map (kbd "j") #'bluesky-feed-next-post)
  (define-key map (kbd "k") #'bluesky-feed-previous-post)
  (define-key map (kbd "n") #'bluesky-compose-post)
  (define-key map (kbd "o") #'bluesky-open-current)
  (define-key map (kbd "L") #'bluesky-toggle-like)
  (define-key map (kbd "R") #'bluesky-toggle-repost)
  (define-key map (kbd "b") #'bluesky-toggle-bookmark)
  (define-key map (kbd "r") #'bluesky-reply)
  (define-key map (kbd "e") #'bluesky-edit-post)
  (define-key map (kbd "-") #'bluesky-toggle-thread-fold)
  (define-key map (kbd "RET") nil))

(defun bluesky--install-navigation-override-map ()
  "Install Bluesky navigation keys before other emulation keymaps."
  (setq emulation-mode-map-alists
        (cons `((bluesky--navigation-override-mode
                 . ,bluesky--navigation-override-map))
              (cl-remove-if
               (lambda (alist)
                 (and (listp alist)
                      (assq 'bluesky--navigation-override-mode alist)))
               emulation-mode-map-alists))))

(bluesky--install-navigation-override-map)

(defvar bluesky-mode-map
  (make-sparse-keymap)
  "Keymap for Bluesky feed mode.")

(let ((map bluesky-mode-map))
  (define-key map (kbd "g") #'bluesky-feed-refresh)
  (define-key map (kbd "j") #'bluesky-feed-next-post)
  (define-key map (kbd "k") #'bluesky-feed-previous-post)
  (define-key map (kbd "l") #'bluesky-feed-extend)
  (define-key map (kbd "n") #'bluesky-compose-post)
  (define-key map (kbd "o") #'bluesky-open-current)
  (define-key map (kbd "L") #'bluesky-toggle-like)
  (define-key map (kbd "R") #'bluesky-toggle-repost)
  (define-key map (kbd "b") #'bluesky-toggle-bookmark)
  (define-key map (kbd "r") #'bluesky-reply)
  (define-key map (kbd "e") #'bluesky-edit-post)
  (define-key map (kbd "<TAB>") #'bluesky-toggle-thread-fold)
  (define-key map (kbd "TAB") #'bluesky-toggle-thread-fold)
  (define-key map (kbd "RET") #'bluesky-activate-or-open-thread))

(define-derived-mode bluesky-mode vui-mode "Bluesky"
  "Major mode for Bluesky buffers consisting of lists of posts."
  (setq truncate-lines t)
  (buffer-disable-undo)
  (bluesky--install-navigation-override-map)
  (add-to-invisibility-spec '(bluesky-thread-fold . t))
  (setq-local bluesky--navigation-override-mode t)
  (add-hook 'post-command-hook #'bluesky--sync-selection-from-point nil t)
  (add-hook 'bluesky-ui-after-rerender-hook
            #'bluesky--highlight-current-after-ui-rerender
            nil t)
  (visual-line-mode 1))

(defvar-local bluesky-host bluesky-default-host
  "Host used in a particular feed.")

(defvar-local bluesky-feed-session nil
  "The Bluesky feed session associated with the buffer's feed.")

(defvar-local bluesky-feed-root nil
  "The VUI root instance for the Bluesky feed.")

(defvar-local bluesky-feed-source nil
  "Plist describing the upstream source of the current Bluesky feed buffer.")

(defvar-local bluesky-current-post-overlay nil
  "Overlay or overlays highlighting the current Bluesky post.")

(defvar-local bluesky--selected-id nil
  "Current selected Bluesky timeline item id.")

(defvar-local bluesky-new-post-overlays nil
  "Overlays highlighting posts introduced by the most recent load.")

(defvar-local bluesky-thread-fold-overlays nil
  "Overlays hiding folded Bluesky thread descendants.")

(defvar-local bluesky-thread-folded-item-ids nil
  "Item ids whose thread descendants are folded in the current buffer.")

(defvar-local bluesky--syncing-selection-from-point nil
  "Non-nil while point movement is updating Bluesky selection state.")

(defvar-local bluesky--selection-from-point-preserve-next-highlight nil
  "Non-nil when the next selection highlight should preserve point.")

(defvar bluesky-known-authors nil
  "Hash table of author identifiers seen in Bluesky app-view records.
Keys are actor identifiers suitable for `app.bsky.feed.getAuthorFeed', normally
handles and falling back to DIDs.  Values are the most recent author app-view
objects seen for those identifiers.")

(defun bluesky--known-authors-table ()
  "Return the known authors table, creating it if needed."
  (unless (hash-table-p bluesky-known-authors)
    (setq bluesky-known-authors (make-hash-table :test #'equal)))
  bluesky-known-authors)

(defun bluesky--author-actor (author)
  "Return the best AT actor identifier for AUTHOR."
  (when author
    (or (plist-get author :handle)
        (plist-get author :did))))

(defun bluesky--remember-author (author)
  "Remember AUTHOR for later completion."
  (when-let* ((actor (bluesky--author-actor author)))
    (puthash actor author (bluesky--known-authors-table))))

(defun bluesky--remember-post-authors (posts)
  "Remember authors from POSTS and their embedded quote posts."
  (dolist (item (bluesky-model-flatten-posts posts))
    (bluesky--remember-author (plist-get (plist-get item :post) :author))))

(defun bluesky--known-author-actors ()
  "Return known author identifiers sorted for completion."
  (let (actors)
    (when (hash-table-p bluesky-known-authors)
      (maphash (lambda (actor _author)
                 (push actor actors))
               bluesky-known-authors))
    (sort actors #'string-lessp)))

(defun bluesky--known-author-label (actor author)
  "Return a completion label for ACTOR using AUTHOR."
  (let ((name (string-trim (or (plist-get author :displayName) ""))))
    (if (string-empty-p name)
        actor
      (format "%s (%s)" name actor))))

(defun bluesky--known-author-choices ()
  "Return completion choices for known authors as (LABEL . ACTOR)."
  (let (choices)
    (when (hash-table-p bluesky-known-authors)
      (maphash
       (lambda (actor author)
         (push (cons (bluesky--known-author-label actor author) actor)
               choices))
       bluesky-known-authors))
    (sort choices (lambda (a b) (string-lessp (car a) (car b))))))

(defun bluesky--read-known-author (prompt default)
  "Read an author using PROMPT, DEFAULT, and known author completion."
  (let* ((choices (bluesky--known-author-choices))
         (input (completing-read
                 (if default
                     (format "%s (default %s): " prompt default)
                   (format "%s: " prompt))
                 choices
                 nil
                 nil
                 nil
                 nil
                 default)))
    (bluesky--normalize-actor (or (cdr (assoc input choices))
                                  input))))

(defun bluesky--future-set-state (future state-key value-fn error-key)
  "Set VUI STATE-KEY from FUTURE using VALUE-FN, or ERROR-KEY on failure."
  (futur-bind
   future
   (vui-async-callback (value)
     (vui-batch
      (vui-set-state state-key (funcall value-fn value))
      (vui-set-state :loading nil)
      (vui-set-state :error nil))
     nil)
   (vui-async-callback (err)
     (vui-batch
      (vui-set-state :loading nil)
      (vui-set-state error-key err))
     nil)))

(defun bluesky--error-message (err)
  "Return a readable error string for ERR."
  (if-let* ((payload (and (consp err) (eq (car err) 'bluesky-api-error)
                          (cadr err)))
            (message (or (plist-get payload :message)
                         (plist-get payload :error))))
      message
    (error-message-string err)))

(defun bluesky--timeline-state (key)
  "Return timeline component state KEY in the current buffer."
  (cond
   ((eq key :selected-id)
    (or bluesky--selected-id
        (when bluesky-feed-root
          (plist-get (vui-instance-state bluesky-feed-root) key))))
   (bluesky-feed-root
    (plist-get (vui-instance-state bluesky-feed-root) key))))

(defun bluesky--selected-item ()
  "Return the selected timeline/thread item in the current buffer."
  (let* ((items (bluesky--timeline-state :items))
         (selected-id (bluesky--timeline-state :selected-id)))
    (or (seq-find (lambda (item)
                    (equal selected-id (plist-get item :id)))
                  items)
        (car items))))

(defun bluesky--selected-post ()
  "Return the selected post in the current buffer."
  (plist-get (bluesky--selected-item) :post))

(defun bluesky--selected-notification ()
  "Return the selected notification in the current buffer."
  (plist-get (bluesky--selected-item) :notification))

(defun bluesky--json-truthy-p (value)
  "Return non-nil when VALUE represents true in Bluesky JSON data."
  (and value (not (eq value :json-false))))

(defun bluesky--clean-buffer-name-snippet (text)
  "Return TEXT normalized for use in a Bluesky buffer name."
  (let ((snippet (string-trim
                  (replace-regexp-in-string "[ \t\n\r]+" " " (or text "")))))
    (unless (string-empty-p snippet)
      snippet)))

(defun bluesky--post-buffer-name-snippet (post)
  "Return a readable `buffer-name' snippet for POST."
  (let* ((record (plist-get post :record))
         (author (plist-get post :author))
         (snippet (or (bluesky--clean-buffer-name-snippet
                       (plist-get record :text))
                      (bluesky--clean-buffer-name-snippet
                       (plist-get author :handle))
                      (bluesky--clean-buffer-name-snippet
                       (plist-get post :uri))
                      "post")))
    (if (> (string-width snippet) bluesky-thread-buffer-snippet-width)
        (truncate-string-to-width snippet
                                  bluesky-thread-buffer-snippet-width
                                  nil
                                  nil
                                  "...")
      snippet)))

(defun bluesky--thread-buffer-name (post)
  "Return a thread buffer name for POST."
  (format "*Bluesky Thread: %s*" (bluesky--post-buffer-name-snippet post)))

(defun bluesky--normalize-actor (actor)
  "Return ACTOR as an AT identifier without a leading at sign."
  (let ((actor (string-remove-prefix "@" (string-trim (or actor "")))))
    (when (string-empty-p actor)
      (user-error "Actor is required"))
    actor))

(defun bluesky--post-author-actor (post)
  "Return the best AT identifier for POST's author."
  (bluesky--author-actor (plist-get post :author)))

(defun bluesky--selected-author-actor ()
  "Return the selected post author's AT identifier, if available."
  (when-let* ((post (and (bound-and-true-p bluesky-feed-root)
                         (bluesky--selected-post))))
    (bluesky--post-author-actor post)))

(defun bluesky--read-actor (&optional prompt)
  "Read an AT actor identifier with PROMPT."
  (let* ((default (bluesky--selected-author-actor))
         (prompt (or prompt "Actor")))
    (bluesky--read-known-author prompt default)))

(defun bluesky--author-timeline-buffer-name (actor)
  "Return an author timeline buffer name for ACTOR."
  (format bluesky-author-timeline-buffer-name-format actor))

(defun bluesky--normalize-search-query (query)
  "Return QUERY trimmed for Bluesky search."
  (let ((query (string-trim (or query ""))))
    (when (string-empty-p query)
      (user-error "Search query is required"))
    query))

(defun bluesky--normalize-tag (tag)
  "Return TAG without a leading hash."
  (let ((tag (string-remove-prefix "#" (string-trim (or tag "")))))
    (when (string-empty-p tag)
      (user-error "Tag is required"))
    tag))

(defun bluesky--read-search-query ()
  "Read a Bluesky search query."
  (bluesky--normalize-search-query (read-string "Search: ")))

(defun bluesky--read-tag ()
  "Read a Bluesky tag."
  (bluesky--normalize-tag (read-string "Tag: ")))

(defun bluesky--search-timeline-buffer-name (query)
  "Return a search timeline buffer name for QUERY."
  (format bluesky-search-timeline-buffer-name-format query))

(defun bluesky--tag-timeline-buffer-name (tag)
  "Return a tag timeline buffer name for TAG."
  (format bluesky-tag-timeline-buffer-name-format tag))

(defun bluesky--feed-timeline-buffer-name (title)
  "Return a custom feed timeline buffer name for TITLE."
  (format bluesky-feed-timeline-buffer-name-format
          (or (bluesky--clean-buffer-name-snippet title) "feed")))

(defun bluesky--notifications-buffer-name (title)
  "Return a notifications buffer name for TITLE."
  (if title
      (format bluesky-notifications-buffer-name-format title)
    bluesky-notifications-buffer-name))

(defun bluesky--feed-generator-title (generator)
  "Return a display title for feed GENERATOR."
  (if (stringp generator)
      generator
    (or (plist-get generator :displayName)
        (plist-get generator :uri)
        "Custom feed")))

(defun bluesky--feed-generator-uri (generator)
  "Return the AT URI for feed GENERATOR."
  (or (and (stringp generator) generator)
      (plist-get generator :uri)))

(defun bluesky--normalize-feed-uri (feed)
  "Return FEED as a non-empty feed generator AT URI."
  (let ((feed (string-trim (or feed ""))))
    (when (string-empty-p feed)
      (user-error "Feed URI is required"))
    (unless (string-prefix-p "at://" feed)
      (user-error "Feed must be an at:// URI"))
    feed))

(defun bluesky--feed-generator-label (generator)
  "Return a `completing-read' label for feed GENERATOR."
  (let* ((creator (plist-get generator :creator))
         (handle (plist-get creator :handle))
         (likes (plist-get generator :likeCount))
         (description (bluesky--clean-buffer-name-snippet
                       (plist-get generator :description))))
    (string-join
     (delq nil
           (list (bluesky--feed-generator-title generator)
                 (when handle (format "@%s" handle))
                 (when likes (format "%s likes" likes))
                 description))
     " - ")))

(defun bluesky--feed-generator-choices (generators)
  "Return a `completing-read' alist for GENERATORS."
  (let ((seen (make-hash-table :test 'equal)))
    (mapcar
     (lambda (generator)
       (let* ((label (bluesky--feed-generator-label generator))
              (count (1+ (or (gethash label seen) 0))))
         (puthash label count seen)
         (cons (if (= count 1)
                   label
                 (format "%s [%s]" label (plist-get generator :uri)))
               generator)))
     generators)))

(defun bluesky--select-feed-generator (generators)
  "Prompt for one feed generator from GENERATORS."
  (let ((choices (bluesky--feed-generator-choices (append generators nil))))
    (unless choices
      (user-error "No feed generators found"))
    (cdr (assoc (completing-read "Feed: " choices nil t) choices))))

(defun bluesky--feed-discovery-future (host handle input)
  "Return a future for feed discovery INPUT using HANDLE at HOST.
INPUT may be an actor identifier, a search query, or an empty string for popular
feed generators."
  (let ((input (string-trim (or input ""))))
    (cond
     ((string-empty-p input)
      (bluesky-conn-get-popular-feed-generators host handle nil 50))
     ((or (string-prefix-p "@" input)
          (string-prefix-p "did:" input))
      (bluesky-conn-get-actor-feeds
       host handle (bluesky--normalize-actor input) nil 50))
     (t
      (bluesky-conn-get-popular-feed-generators host handle nil 50 input)))))

(defun bluesky--read-feed-input ()
  "Read custom feed input."
  (read-string "Feed URI, search, @actor, or empty for popular: "))

(defun bluesky--set-timeline-state (key value)
  "Set timeline component state KEY to VALUE in the current buffer."
  (unless bluesky-feed-root
    (user-error "No Bluesky feed is active in this buffer"))
  (let ((vui--root-instance bluesky-feed-root)
        (vui--current-instance bluesky-feed-root))
    (vui-set-state key value)))

(defun bluesky--set-selected-id (item-id &optional preserve-point)
  "Select ITEM-ID without rerendering the VUI component.
PRESERVE-POINT non-nil means do not move point to ITEM-ID."
  (setq bluesky--selected-id item-id)
  (bluesky--highlight-selected item-id preserve-point))

(defun bluesky--item-id-at-point ()
  "Return the Bluesky item id at point, if any."
  (get-text-property (point) 'bluesky-item-id))

(defun bluesky--item-id-near-point (direction)
  "Return the closest Bluesky item id near point in DIRECTION.
DIRECTION should be positive for the next item and negative for the previous
item.  If point is already on an item, return that item."
  (or (bluesky--item-id-at-point)
      (let ((pos (point))
            (limit (if (> direction 0) (point-max) (point-min)))
            item-id)
        (while (and (not item-id)
                    (if (> direction 0) (< pos limit) (> pos limit)))
          (setq pos (if (> direction 0)
                        (next-single-property-change
                         pos 'bluesky-item-id nil limit)
                      (previous-single-property-change
                       pos 'bluesky-item-id nil limit)))
          (when pos
            (setq item-id
                  (if (> direction 0)
                      (get-text-property pos 'bluesky-item-id)
                    (get-text-property (max (point-min) (1- pos))
                                       'bluesky-item-id)))))
        item-id)))

(defun bluesky--sync-selection-from-point ()
  "Update selected Bluesky item from point without moving point."
  (when-let* ((item-id (and (not bluesky--syncing-selection-from-point)
                            (not (memq this-command
                                       '(bluesky-feed-next-post
                                         bluesky-feed-previous-post)))
                            (bluesky--item-id-at-point))))
    (unless (equal item-id (bluesky--timeline-state :selected-id))
      (let ((bluesky--syncing-selection-from-point t))
        (setq bluesky--selection-from-point-preserve-next-highlight t)
        (bluesky--set-selected-id item-id t)))))

(defun bluesky--item-bounds (item-id)
  "Return buffer bounds for each rendered range of navigable ITEM-ID."
  (let ((pos (point-min))
        bounds)
    (while (< pos (point-max))
      (let* ((next (next-single-property-change
                    pos 'bluesky-item-id nil (point-max)))
             (value (get-text-property pos 'bluesky-item-id)))
        (when (equal value item-id)
          (push (cons pos next) bounds))
        (setq pos (max (1+ pos) next))))
    (let (coalesced)
      (dolist (bounds (nreverse bounds) (nreverse coalesced))
        (if-let* ((previous (car coalesced))
                  (_ (<= (car bounds) (cdr previous))))
            (setcdr previous (max (cdr previous) (cdr bounds)))
          (push bounds coalesced))))))

(defun bluesky--thread-block-bounds (block-id)
  "Return buffer bounds for rendered post BLOCK-ID."
  (let ((pos (point-min))
        bounds)
    (while (< pos (point-max))
      (let* ((next (next-single-property-change
                    pos 'bluesky-thread-block-id nil (point-max)))
             (value (get-text-property pos 'bluesky-thread-block-id)))
        (when (equal value block-id)
          (push (cons pos next) bounds))
        (setq pos (max (1+ pos) next))))
    (let (coalesced)
      (dolist (bounds (nreverse bounds) (nreverse coalesced))
        (if-let* ((previous (car coalesced))
                  (_ (<= (car bounds) (cdr previous))))
            (setcdr previous (max (cdr previous) (cdr bounds)))
          (push bounds coalesced))))))

(defun bluesky--rendered-thread-items ()
  "Return rendered timeline/thread items in display order."
  (seq-filter (lambda (item) (plist-get item :render))
              (bluesky--timeline-state :items)))

(defun bluesky--thread-descendant-item-ids (item-id)
  "Return rendered descendant item ids under ITEM-ID."
  (let* ((items (bluesky--rendered-thread-items))
         (index (cl-position item-id items
                             :key (lambda (item) (plist-get item :id))
                             :test #'equal))
         (item (and index (nth index items)))
         (depth (or (plist-get item :depth) 0))
         descendants)
    (when item
      (catch 'done
        (dolist (candidate (nthcdr (1+ index) items))
          (let ((candidate-depth (or (plist-get candidate :depth) 0)))
            (if (> candidate-depth depth)
                (push (plist-get candidate :id) descendants)
              (throw 'done nil))))))
    (nreverse descendants)))

(defun bluesky--thread-fold-range (item-id)
  "Return buffer bounds covering rendered descendants of ITEM-ID."
  (let (start end)
    (dolist (descendant-id (bluesky--thread-descendant-item-ids item-id))
      (dolist (bounds (bluesky--thread-block-bounds descendant-id))
        (setq start (if start (min start (car bounds)) (car bounds)))
        (setq end (if end (max end (cdr bounds)) (cdr bounds)))))
    (when start
      (cons start end))))

(defun bluesky--delete-thread-fold-overlays (&optional item-id)
  "Delete thread fold overlays.
When ITEM-ID is non-nil, delete only overlays owned by that folded item."
  (setq bluesky-thread-fold-overlays
        (cl-remove-if
         (lambda (overlay)
           (let ((delete (and (overlayp overlay)
                              (or (not item-id)
                                  (equal item-id
                                         (overlay-get
                                          overlay
                                          'bluesky-thread-fold-root))))))
             (when delete
               (delete-overlay overlay))
             delete))
         bluesky-thread-fold-overlays)))

(defun bluesky--create-thread-fold-overlay (item-id)
  "Create and remember a fold overlay for ITEM-ID's descendants."
  (when-let* ((range (bluesky--thread-fold-range item-id)))
    (let ((overlay (make-overlay (car range) (cdr range) nil t nil)))
      (overlay-put overlay 'invisible 'bluesky-thread-fold)
      (overlay-put overlay 'evaporate t)
      (overlay-put overlay 'bluesky-thread-fold-root item-id)
      (push overlay bluesky-thread-fold-overlays)
      overlay)))

(defun bluesky--thread-folded-p (item-id)
  "Return non-nil when ITEM-ID's descendants are folded."
  (member item-id bluesky-thread-folded-item-ids))

(defun bluesky--fold-thread-item (item-id &optional quiet)
  "Fold descendants under ITEM-ID.
When QUIET is non-nil, do not report leaf items."
  (bluesky--delete-thread-fold-overlays item-id)
  (if (bluesky--create-thread-fold-overlay item-id)
      (progn
        (cl-pushnew item-id bluesky-thread-folded-item-ids :test #'equal)
        t)
    (unless quiet
      (message "No thread replies to fold"))
    nil))

(defun bluesky--unfold-thread-item (item-id)
  "Unfold descendants under ITEM-ID."
  (setq bluesky-thread-folded-item-ids
        (cl-remove item-id bluesky-thread-folded-item-ids :test #'equal))
  (bluesky--delete-thread-fold-overlays item-id))

(defun bluesky--reapply-thread-folds ()
  "Recreate fold overlays after the current buffer has rerendered."
  (when bluesky-thread-folded-item-ids
    (let ((folded-ids bluesky-thread-folded-item-ids)
          valid-ids)
      (bluesky--delete-thread-fold-overlays)
      (dolist (item-id folded-ids)
        (when (bluesky--create-thread-fold-overlay item-id)
          (push item-id valid-ids)))
      (setq bluesky-thread-folded-item-ids (nreverse valid-ids)))))

(defun bluesky--schedule-thread-folds ()
  "Reapply thread folds after the current render cycle settles."
  (let ((buffer (current-buffer)))
    (run-with-timer
     0.05 nil
     (lambda ()
       (when (buffer-live-p buffer)
         (with-current-buffer buffer
           (bluesky--reapply-thread-folds)))))))

(defun bluesky-toggle-thread-fold ()
  "Toggle folding of descendants under the selected thread post."
  (interactive nil bluesky-mode)
  (let ((item-id (bluesky--timeline-state :selected-id)))
    (unless item-id
      (user-error "No post selected"))
    (if (bluesky--thread-folded-p item-id)
        (bluesky--unfold-thread-item item-id)
      (bluesky--fold-thread-item item-id))))

(defun bluesky--visible-item-ids (items)
  "Return visible item ids from ITEMS."
  (let (visible-ids
        folded-depths
        current-rendered-visible)
    (dolist (item items (nreverse visible-ids))
      (let* ((item-id (plist-get item :id))
             (depth (or (plist-get item :depth) 0))
             (render (or (plist-get item :render)
                         (not (plist-member item :render)))))
        (while (and folded-depths (<= depth (car folded-depths)))
          (pop folded-depths))
        (if render
            (let ((visible (not folded-depths)))
              (setq current-rendered-visible visible)
              (when visible
                (push item-id visible-ids)
                (when (bluesky--thread-folded-p item-id)
                  (push depth folded-depths))))
          (when current-rendered-visible
            (push item-id visible-ids)))))))

(defun bluesky--highlight-selected (item-id &optional preserve-point)
  "Highlight ITEM-ID in the current buffer.
PRESERVE-POINT non-nil means do not move point to ITEM-ID."
  (dolist (overlay (if (listp bluesky-current-post-overlay)
                       bluesky-current-post-overlay
                     (list bluesky-current-post-overlay)))
    (when (and (overlayp overlay) (overlay-buffer overlay))
      (delete-overlay overlay)))
  (setq bluesky-current-post-overlay nil)
  (when-let* ((bounds-list (and item-id (bluesky--item-bounds item-id))))
    (setq bluesky-current-post-overlay
          (mapcar (lambda (bounds)
                    (let ((overlay (make-overlay (car bounds) (cdr bounds))))
                      (overlay-put overlay 'face 'bluesky-current-post)
                      (overlay-put overlay 'priority 10)
                      overlay))
                  bounds-list))
    (unless preserve-point
      (goto-char (caar bounds-list))
      (skip-chars-forward "\n" (cdar bounds-list)))))

(defun bluesky--clear-new-post-overlays ()
  "Delete overlays highlighting newly loaded posts."
  (dolist (overlay bluesky-new-post-overlays)
    (when (and (overlayp overlay) (overlay-buffer overlay))
      (delete-overlay overlay)))
  (setq bluesky-new-post-overlays nil))

(defun bluesky--highlight-new-posts (item-ids)
  "Highlight newly loaded posts identified by ITEM-IDS."
  (bluesky--clear-new-post-overlays)
  (dolist (item-id item-ids)
    (dolist (bounds (bluesky--item-bounds item-id))
      (let ((overlay (make-overlay (car bounds) (cdr bounds))))
        (overlay-put overlay 'face 'bluesky-new-post)
        (overlay-put overlay 'priority 5)
        (push overlay bluesky-new-post-overlays)))))

(defun bluesky--schedule-new-post-highlights (item-ids)
  "Highlight newly loaded ITEM-IDS after the current render cycle settles."
  (let ((buffer (current-buffer)))
    (run-with-timer
     0.05 nil
     (lambda ()
       (when (buffer-live-p buffer)
         (with-current-buffer buffer
           (bluesky--highlight-new-posts item-ids)))))))

(defun bluesky--schedule-highlight (item-id &optional preserve-point)
  "Highlight ITEM-ID after the current render cycle settles.
PRESERVE-POINT non-nil means do not move point to ITEM-ID."
  (let ((buffer (current-buffer)))
    (run-with-timer
     0.05 nil
     (lambda ()
       (when (buffer-live-p buffer)
         (with-current-buffer buffer
           (bluesky--highlight-selected item-id preserve-point)))))))

(defun bluesky--highlight-current ()
  "Reapply the highlight for the current selected timeline item."
  (when (and (bound-and-true-p bluesky-feed-root)
             (buffer-live-p (current-buffer)))
    (bluesky--schedule-highlight
     (bluesky--timeline-state :selected-id))))

(defun bluesky--highlight-current-now ()
  "Immediately reapply the highlight for the current selected timeline item."
  (when (and (bound-and-true-p bluesky-feed-root)
             (buffer-live-p (current-buffer)))
    (bluesky--highlight-selected
     (bluesky--timeline-state :selected-id))))

(defun bluesky--highlight-current-after-ui-rerender ()
  "Reapply selection highlight after a UI-driven rerender."
  (when (and (bound-and-true-p bluesky-feed-root)
             (buffer-live-p (current-buffer)))
    (bluesky--reapply-thread-folds)
    (bluesky--highlight-selected
     (bluesky--timeline-state :selected-id)
     t)))

(defun bluesky--move-selection (delta)
  "Move current timeline selection by DELTA."
  (let* ((items (bluesky--timeline-state :items))
         (ids (bluesky--visible-item-ids items))
         (point-id (bluesky--item-id-near-point delta))
         (selected-id (or point-id (bluesky--timeline-state :selected-id)))
         (index (cl-position selected-id ids :test #'equal))
         (next-index
          (max 0
               (min (1- (length ids))
                    (if index
                        (if (bluesky--item-id-at-point)
                            (+ index delta)
                          index)
                      0)))))
    (unless ids
      (user-error "No posts loaded"))
    (let ((next-id (nth next-index ids)))
      (setq bluesky--selection-from-point-preserve-next-highlight nil)
      (bluesky--set-selected-id next-id)
      (bluesky--schedule-highlight next-id))))

(defun bluesky-feed-refresh ()
  "Refresh the Bluesky feed."
  (interactive nil bluesky-mode)
  (if bluesky-feed-root
      (let ((vui--root-instance bluesky-feed-root)
            (vui--current-instance bluesky-feed-root))
        (vui-set-state :refresh-requested (current-time)))
    (user-error "No Bluesky feed is active in this buffer")))

(defun bluesky-feed-extend ()
  "Load the Bluesky feed."
  (interactive nil bluesky-mode)
  (if bluesky-feed-root
      (let ((vui--root-instance bluesky-feed-root)
            (vui--current-instance bluesky-feed-root))
        (vui-set-state :extend-requested (current-time)))
    (user-error "No Bluesky feed is active in this buffer")))

(defun bluesky-feed-next-post ()
  "Move to the next post in the timeline."
  (interactive nil bluesky-mode)
  (bluesky--move-selection 1))

(defun bluesky-feed-previous-post ()
  "Move to the previous post in the timeline."
  (interactive nil bluesky-mode)
  (bluesky--move-selection -1))

(defun bluesky--facet-open-targets (record)
  "Return openable link targets from RECORD facets."
  (let (targets)
    (dolist (facet (append (plist-get record :facets) nil))
      (dolist (feature (append (plist-get facet :features) nil))
        (when (equal (plist-get feature :$type) "app.bsky.richtext.facet#link")
          (when-let* ((uri (plist-get feature :uri)))
            (push (cons uri uri) targets)))))
    (nreverse targets)))

(defun bluesky--embed-open-targets (embed)
  "Return openable link and media targets from EMBED."
  (let (targets)
    (when embed
      (when-let* ((external (plist-get embed :external))
                  (uri (plist-get external :uri)))
        (push (cons (format "External: %s" uri) uri) targets))
      (dolist (image (append (plist-get embed :images) nil))
        (when-let* ((url (or (plist-get image :fullsize)
                             (plist-get image :thumb))))
          (push (cons (format "Image: %s" url) url) targets)))
      (when-let* ((playlist (plist-get embed :playlist)))
        (push (cons (format "Video playlist: %s" playlist) playlist) targets))
      (when-let* ((thumbnail (plist-get embed :thumbnail)))
        (push (cons (format "Video thumbnail: %s" thumbnail) thumbnail) targets))
      (when-let* ((media (plist-get embed :media)))
        (setq targets (append (bluesky--embed-open-targets media) targets))))
    (nreverse targets)))

(defun bluesky--unhydrated-quoted-post-uri (embed)
  "Return an unhydrated quoted post AT URI from EMBED, if present."
  (when embed
    (let ((record (bluesky-model-embedded-record-unwrap
                   (plist-get embed :record))))
      (when (and (bluesky-model-record-ref-p record)
                 (bluesky-model-post-uri-p (plist-get record :uri)))
        (plist-get record :uri)))))

(defun bluesky--post-open-targets (post)
  "Return openable targets from POST."
  (let* ((record (plist-get post :record))
         (host bluesky-host)
         (session bluesky-feed-session)
         (author (plist-get post :author))
         (actor (bluesky--post-author-actor post))
         (effective-embed (or (plist-get post :embed)
                              (plist-get record :embed)))
         (quoted-uri (bluesky--unhydrated-quoted-post-uri effective-embed))
         (quoted-target
          (when quoted-uri
            (cons (format "Quoted post: %s" quoted-uri)
                  (lambda ()
                    (bluesky--open-thread-uri quoted-uri host session)))))
         (author-target
          (when actor
            (cons (format "Author timeline: @%s"
                          (or (plist-get author :handle) actor))
                  (lambda ()
                    (bluesky--open-author-timeline actor host session)))))
         (targets (append (bluesky--facet-open-targets record)
                          (bluesky--embed-open-targets (plist-get post :embed))
                          (bluesky--embed-open-targets (plist-get record :embed))
                          (when quoted-target
                            (list quoted-target))
                          (when author-target
                            (list author-target)))))
    (seq-uniq targets (lambda (a b) (equal (cdr a) (cdr b))))))

(defun bluesky--notification-open-targets (notification)
  "Return openable targets from NOTIFICATION."
  (let* ((host bluesky-host)
         (session bluesky-feed-session)
         (author (plist-get notification :author))
         (actor (or (plist-get author :handle)
                    (plist-get author :did)))
         (subject (plist-get notification :reasonSubject)))
    (delq nil
          (list
           (when actor
             (cons (format "Author timeline: @%s"
                           (or (plist-get author :handle) actor))
                   (lambda ()
                     (bluesky--open-author-timeline actor host session))))
           (when subject
             (cons (format "Thread: %s" subject)
                   (lambda ()
                     (bluesky--open-thread-uri subject host session))))))))

(defun bluesky-open-current ()
  "Open a link, media URL, or author timeline from the selected post."
  (interactive nil bluesky-mode)
  (let* ((post (bluesky--selected-post))
         (notification (and (not post) (bluesky--selected-notification)))
         (targets (if post
                      (bluesky--post-open-targets post)
                    (bluesky--notification-open-targets notification))))
    (unless targets
      (user-error "Selected item has no links or media to open"))
    (let* ((target (if (= (length targets) 1)
                       (car targets)
                     (let* ((choices (mapcar #'car targets))
                            (choice (completing-read "Open: " choices nil t)))
                       (assoc choice targets))))
           (action (cdr target)))
      (if (functionp action)
          (funcall action)
        (browse-url action)))))

(defun bluesky--request-refresh ()
  "Request a refresh for the active Bluesky VUI component."
  (if bluesky-feed-root
      (let ((vui--root-instance bluesky-feed-root)
            (vui--current-instance bluesky-feed-root))
        (vui-set-state :refresh-requested (current-time)))
    (user-error "No Bluesky feed is active in this buffer")))

(defun bluesky--adjust-count (count delta)
  "Return COUNT adjusted by DELTA, never below zero."
  (max 0 (+ (or count 0) delta)))

(defun bluesky--post-with-updated-action (post action enabled record-uri)
  "Return POST with ACTION's local viewer state and count updated.
ACTION is one of `like', `repost', or `bookmark'.  ENABLED means the action was
created, otherwise it was removed.  RECORD-URI is the created record URI for
like and repost actions."
  (let* ((viewer (copy-sequence (or (plist-get post :viewer) nil)))
         (updated (copy-sequence post)))
    (pcase action
      ('like
       (setq viewer (plist-put viewer :like (and enabled record-uri)))
       (setq updated (plist-put updated :likeCount
                                (bluesky--adjust-count
                                 (plist-get post :likeCount)
                                 (if enabled 1 -1)))))
      ('repost
       (setq viewer (plist-put viewer :repost (and enabled record-uri)))
       (setq updated (plist-put updated :repostCount
                                (bluesky--adjust-count
                                 (plist-get post :repostCount)
                                 (if enabled 1 -1)))))
      ('bookmark
       (setq viewer (plist-put viewer :bookmarked
                               (if enabled t :json-false)))))
    (plist-put updated :viewer viewer)))

(defun bluesky--update-post-embed (embed target-uri updater)
  "Return EMBED with any post matching TARGET-URI updated by UPDATER."
  (when embed
    (let ((updated (copy-sequence embed)))
      (when-let* ((media (plist-get embed :media)))
        (setq updated
              (plist-put updated :media
                         (bluesky--update-post-embed media target-uri updater))))
      (when-let* ((record (plist-get embed :record)))
        (setq updated
              (plist-put updated :record
                         (bluesky--update-post-view record target-uri updater))))
      updated)))

(defun bluesky--update-post-record (record target-uri updater)
  "Return RECORD with embedded posts matching TARGET-URI updated by UPDATER."
  (when record
    (let ((updated (copy-sequence record)))
      (when-let* ((embed (plist-get record :embed)))
        (setq updated
              (plist-put updated :embed
                         (bluesky--update-post-embed embed target-uri updater))))
      updated)))

(defun bluesky--update-post-view (post target-uri updater)
  "Return POST with every post view matching TARGET-URI updated by UPDATER."
  (when post
    (let ((updated (if (equal (plist-get post :uri) target-uri)
                       (funcall updater post)
                     (copy-sequence post))))
      (when-let* ((embed (plist-get updated :embed)))
        (setq updated
              (plist-put updated :embed
                         (bluesky--update-post-embed embed target-uri updater))))
      (when-let* ((embeds (plist-get updated :embeds)))
        (setq updated
              (plist-put updated :embeds
                         (vconcat
                          (mapcar (lambda (embed)
                                    (bluesky--update-post-embed
                                     embed target-uri updater))
                                  (append embeds nil))))))
      (when-let* ((record (plist-get updated :record)))
        (setq updated
              (plist-put updated :record
                         (if (or (plist-get record :uri)
                                 (bluesky-model-embedded-record-wrapper-p record))
                             (bluesky--update-post-view record target-uri updater)
                           (bluesky--update-post-record record target-uri updater)))))
      (when-let* ((value (plist-get updated :value)))
        (setq updated
              (plist-put updated :value
                         (bluesky--update-post-record value target-uri updater))))
      updated)))

(defun bluesky--update-thread-posts (thread target-uri updater)
  "Return THREAD with every post matching TARGET-URI updated by UPDATER."
  (when thread
    (let ((updated (copy-sequence thread)))
      (when-let* ((post (plist-get thread :post)))
        (setq updated
              (plist-put updated :post
                         (bluesky--update-post-view post target-uri updater))))
      (when-let* ((parent (plist-get thread :parent)))
        (setq updated
              (plist-put updated :parent
                         (bluesky--update-thread-posts
                          parent target-uri updater))))
      (when-let* ((replies (plist-get thread :replies)))
        (setq updated
              (plist-put updated :replies
                         (apply #'vector
                                (mapcar
                                 (lambda (reply)
                                   (bluesky--update-thread-posts
                                    reply target-uri updater))
                                 (append replies nil))))))
      updated)))

(defun bluesky--update-notification-post (notification target-uri updater)
  "Return NOTIFICATION updated with UPDATER when it contains TARGET-URI."
  (let ((post (bluesky--notification-post notification)))
    (if (not post)
        notification
      (let ((updated-post (bluesky--update-post-view
                           post target-uri updater)))
        (if (equal updated-post post)
            notification
          (let ((updated (copy-sequence notification)))
            (cond
             ((plist-member notification :bluesky-hydrated-post)
              (plist-put updated :bluesky-hydrated-post updated-post))
             ((plist-member notification :bluesky-subject-post)
              (plist-put updated :bluesky-subject-post updated-post))
             (t
              (setq updated
                    (plist-put updated :record
                               (plist-get updated-post :record)))
              (dolist (prop '(:viewer :replyCount :repostCount :quoteCount
                                      :likeCount))
                (when (plist-member updated-post prop)
                  (setq updated
                        (plist-put updated prop
                                   (plist-get updated-post prop)))))))
            updated))))))

(defun bluesky--update-current-post-state (target-uri updater)
  "Update TARGET-URI in the active Bluesky component state with UPDATER.
Return a list of display updates shaped as (ITEM-ID OLD-STATS NEW-STATS)."
  (when (and target-uri bluesky-feed-root)
    (let* ((state (copy-sequence (vui-instance-state bluesky-feed-root)))
           (items (plist-get state :items))
           display-updates)
      (when (plist-member state :posts)
        (setq state
              (plist-put
               state :posts
               (mapcar (lambda (post)
                         (bluesky--update-post-view post target-uri updater))
                       (plist-get state :posts)))))
      (when (plist-member state :evaluated)
        (setq state
              (plist-put
               state :evaluated
               (mapcar (lambda (pair)
                         (cons (bluesky--update-post-view
                                (car pair) target-uri updater)
                               (cdr pair)))
                       (plist-get state :evaluated)))))
      (when (plist-member state :thread)
        (setq state
              (plist-put state :thread
                         (bluesky--update-thread-posts
                          (plist-get state :thread) target-uri updater))))
      (when (plist-member state :notifications)
        (setq state
              (plist-put
               state :notifications
               (mapcar (lambda (notification)
                         (bluesky--update-notification-post
                          notification target-uri updater))
                       (plist-get state :notifications)))))
      (when items
        (setq state
              (plist-put
               state :items
               (mapcar
                (lambda (item)
                  (let* ((post (plist-get item :post))
                         (updated-post
                          (bluesky--update-post-view post target-uri updater))
                         (updated-item (copy-sequence item)))
                    (when updated-post
                      (setq updated-item
                            (plist-put updated-item :post updated-post))
                      (let ((old-stats (and post (bluesky-ui--stats-text post)))
                            (new-stats (bluesky-ui--stats-text updated-post)))
                        (when (and old-stats
                                   (not (equal old-stats new-stats)))
                          (push (list (plist-get item :id)
                                      old-stats
                                      new-stats)
                                display-updates))))
                    updated-item))
                items))))
      (setf (vui-instance-state bluesky-feed-root) state)
      (nreverse display-updates))))

(defun bluesky--replace-post-stats (item-id old-stats new-stats)
  "Replace OLD-STATS with NEW-STATS in the rendered ITEM-ID ranges."
  (let ((inhibit-read-only t))
    (save-excursion
      (dolist (bounds (bluesky--item-bounds item-id))
        (let ((end (copy-marker (cdr bounds) t)))
          (unwind-protect
              (progn
                (goto-char (car bounds))
                (while (search-forward old-stats end t)
                  (let ((props (text-properties-at (match-beginning 0)))
                        (start (match-beginning 0)))
                    (replace-match "" t t)
                    (goto-char start)
                    (insert (bluesky-ui--propertize-stats new-stats props)))))
            (set-marker end nil)))))))

(defun bluesky--apply-post-action-display-updates (updates)
  "Apply rendered stats UPDATES returned by `bluesky--update-current-post-state'."
  (dolist (update updates)
    (pcase-let ((`(,item-id ,old-stats ,new-stats) update))
      (bluesky--replace-post-stats item-id old-stats new-stats))))

(defun bluesky--run-post-action (description future &optional on-success)
  "Run FUTURE for a post action described by DESCRIPTION.
ON-SUCCESS, when non-nil, is called with FUTURE's value in the source buffer."
  (let ((buffer (current-buffer)))
    (futur-bind
     future
     (lambda (value)
       (message "Bluesky: %s" description)
       (when (buffer-live-p buffer)
         (with-current-buffer buffer
           (when on-success
             (funcall on-success value))))
       nil)
     (lambda (err)
       (message "Bluesky: %s failed: %s"
                description
                (bluesky--error-message err))
       nil))))

(defun bluesky--local-post-action-callback (post action enabled)
  "Return a callback that applies ACTION for POST locally.
ENABLED means the action was created, otherwise it was removed."
  (let ((target-uri (plist-get post :uri)))
    (lambda (value)
      (let ((record-uri (and enabled
                             (or (plist-get value :uri)
                                 (plist-get value :bookmark)))))
        (bluesky--apply-post-action-display-updates
         (bluesky--update-current-post-state
          target-uri
          (lambda (current-post)
            (bluesky--post-with-updated-action
             current-post action enabled record-uri))))))))

(defun bluesky-toggle-like ()
  "Like or unlike the selected post."
  (interactive nil bluesky-mode)
  (let* ((post (or (bluesky--selected-post)
                   (user-error "No post selected")))
         (viewer (plist-get post :viewer))
         (like-uri (plist-get viewer :like)))
    (bluesky--run-post-action
     (if like-uri "unliked post" "liked post")
     (if like-uri
         (bluesky-conn-delete-record bluesky-host
                                     (plist-get bluesky-feed-session :handle)
                                     like-uri)
       (bluesky-conn-create-like bluesky-host
                                 (plist-get bluesky-feed-session :handle)
                                 post))
     (bluesky--local-post-action-callback post 'like (not like-uri)))))

(defun bluesky-toggle-repost ()
  "Repost or unrepost the selected post."
  (interactive nil bluesky-mode)
  (let* ((post (or (bluesky--selected-post)
                   (user-error "No post selected")))
         (viewer (plist-get post :viewer))
         (repost-uri (plist-get viewer :repost)))
    (bluesky--run-post-action
     (if repost-uri "removed repost" "reposted post")
     (if repost-uri
         (bluesky-conn-delete-record bluesky-host
                                     (plist-get bluesky-feed-session :handle)
                                     repost-uri)
       (bluesky-conn-create-repost bluesky-host
                                   (plist-get bluesky-feed-session :handle)
                                   post))
     (bluesky--local-post-action-callback post 'repost (not repost-uri)))))

(defun bluesky-toggle-bookmark ()
  "Bookmark or unbookmark the selected post."
  (interactive nil bluesky-mode)
  (let* ((post (or (bluesky--selected-post)
                   (user-error "No post selected")))
         (viewer (plist-get post :viewer))
         (bookmarked (bluesky--json-truthy-p (plist-get viewer :bookmarked))))
    (bluesky--run-post-action
     (if bookmarked "removed bookmark" "bookmarked post")
     (if bookmarked
         (bluesky-conn-delete-bookmark bluesky-host
                                       (plist-get bluesky-feed-session :handle)
                                       post)
       (bluesky-conn-create-bookmark bluesky-host
                                     (plist-get bluesky-feed-session :handle)
                                     post))
     (bluesky--local-post-action-callback post 'bookmark (not bookmarked)))))

(defun bluesky-compose-post (&optional username password host)
  "Open a buffer to compose a new Bluesky post.
USERNAME, PASSWORD, and HOST mirror `bluesky'."
  (interactive)
  (let ((source-buffer (and (derived-mode-p 'bluesky-mode)
                            (current-buffer))))
    (bluesky--with-session
     (lambda (host session)
       (bluesky-post-compose
        :host host
        :session session
        :source-buffer source-buffer))
     username
     password
     host
     t)))

;;;###autoload
(cl-defun bluesky-post-async
    (text &key username password host source-format reply-to
          reply-policy (allow-embedding t) media callback)
  "Authenticate if needed, submit TEXT as a Bluesky post, and return a future.
USERNAME, PASSWORD, and HOST mirror `bluesky'.  SOURCE-FORMAT can be `plain',
`markdown', or `org'.  REPLY-TO, REPLY-POLICY, ALLOW-EMBEDDING, and MEDIA mirror
`bluesky-post-submit-text'.  CALLBACK, when non-nil, is called with the created
post."
  (when (and callback (not (functionp callback)))
    (user-error "Callback must be a function"))
  (let ((future
         (bluesky--with-session
          (lambda (host session)
            (bluesky-post-submit-text
             text
             :host host
             :session session
             :source-format (or source-format 'plain)
             :reply-to reply-to
             :reply-policy (or reply-policy 'everyone)
             :allow-embedding allow-embedding
             :media media))
          username
          password
          host)))
    (if callback
        (futur-bind future callback)
      future)))

;;;###autoload
(cl-defun bluesky-post
    (text &key username password host source-format reply-to
          reply-policy (allow-embedding t) media)
  "Authenticate if needed, submit TEXT as a Bluesky post, and return the result.
This blocks until the post has been created.  USERNAME, PASSWORD, HOST,
SOURCE-FORMAT, REPLY-TO, REPLY-POLICY, ALLOW-EMBEDDING, and MEDIA mirror
`bluesky-post-async'."
  (futur-blocking-wait-to-get-result
   (bluesky-post-async
    text
    :username username
    :password password
    :host host
    :source-format source-format
    :reply-to reply-to
    :reply-policy reply-policy
    :allow-embedding allow-embedding
    :media media)))

(defun bluesky-reply ()
  "Open a buffer to reply to the selected post."
  (interactive nil bluesky-mode)
  (let ((post (or (bluesky--selected-post)
                  (user-error "No post selected"))))
    (when (bluesky-post-reply-disabled-p post)
      (user-error "Replies are disabled for this post"))
    (bluesky-post-compose
     :host bluesky-host
     :session bluesky-feed-session
     :reply-to post
     :source-buffer (current-buffer))))

(defun bluesky-edit-post ()
  "Open a buffer to edit the selected post."
  (interactive nil bluesky-mode)
  (let ((post (or (bluesky--selected-post)
                  (user-error "No post selected"))))
    (bluesky-post-edit
     post
     :host bluesky-host
     :session bluesky-feed-session
     :source-buffer (current-buffer))))

(defun bluesky--mount-feed-buffer
    (buffer-name component host session &optional pop source)
  "Mount COMPONENT in BUFFER-NAME using HOST and SESSION.
When POP is non-nil, display the resulting buffer.
SOURCE, when non-nil, is stored in `bluesky-feed-source'."
  (let ((buffer (get-buffer-create buffer-name)))
    (with-current-buffer buffer
      (bluesky-mode))
    (let ((root (vui-mount component buffer-name)))
      (with-current-buffer (vui-instance-buffer root)
        (setq-local vui--root-instance root)
        (setq-local bluesky--navigation-override-mode t)
        (setq-local bluesky-current-post-overlay nil)
        (setq-local bluesky-host host)
        (setq-local bluesky-feed-session session)
        (setq-local bluesky-feed-root root)
        (setq-local bluesky-feed-source source))
      (when pop
        (pop-to-buffer (vui-instance-buffer root)))
      root)))

(defun bluesky--open-author-timeline (actor host session)
  "Open ACTOR's author timeline on HOST using SESSION."
  (let ((actor (bluesky--normalize-actor actor)))
    (bluesky--mount-feed-buffer
     (bluesky--author-timeline-buffer-name actor)
     (vui-component 'bluesky-author-timeline
       :host host
       :handle (plist-get session :handle)
       :actor actor)
     host
     session
     t
     (list :type 'author :actor actor))))

(defun bluesky--open-search-timeline (query host session &optional tags title buffer-name)
  "Open a search timeline for QUERY on HOST using SESSION.
TAGS is an optional vector of tag filters.  TITLE and BUFFER-NAME customize the
rendered heading and buffer."
  (let* ((query (bluesky--normalize-search-query query))
         (resolved-title (or title (format "Search for %s" query))))
    (bluesky--mount-feed-buffer
     (or buffer-name (bluesky--search-timeline-buffer-name query))
     (vui-component 'bluesky-search-timeline
       :host host
       :handle (plist-get session :handle)
       :query query
       :tags tags
       :title resolved-title)
     host
     session
     t
     (list :type 'search :query query :tags tags :title resolved-title))))

(defun bluesky--open-tag-timeline (tag host session)
  "Open a tag timeline for TAG on HOST using SESSION."
  (let* ((tag (bluesky--normalize-tag tag))
         (query (concat "#" tag)))
    (bluesky--open-search-timeline
     query
     host
     session
     (vector tag)
     (format "Tag #%s" tag)
     (bluesky--tag-timeline-buffer-name tag))))

(defun bluesky--open-custom-feed-timeline (feed host session &optional title)
  "Open custom FEED on HOST using SESSION.
FEED can be a feed generator view or an AT URI.  TITLE overrides the rendered
heading and buffer label."
  (let* ((feed-uri (bluesky--normalize-feed-uri
                    (bluesky--feed-generator-uri feed)))
         (title (or title (bluesky--feed-generator-title feed))))
    (bluesky--mount-feed-buffer
     (bluesky--feed-timeline-buffer-name title)
     (vui-component 'bluesky-custom-feed-timeline
       :host host
       :handle (plist-get session :handle)
       :feed feed-uri
       :title title)
     host
     session
     t
     (list :type 'feed :uri feed-uri :title title))))

(defun bluesky--open-notifications (host session &optional reasons title)
  "Open notifications on HOST using SESSION.
REASONS is a vector of notification reason strings.  TITLE customizes the
rendered heading and buffer label."
  (let ((handle (plist-get session :handle)))
    (bluesky--mount-feed-buffer
     (bluesky--notifications-buffer-name title)
     (vui-component 'bluesky-notifications-view
       :host host
       :handle handle
       :reasons reasons
       :title (or title "Notifications"))
     host
     session
     t)))

(defun bluesky--discover-and-open-feed (input host session)
  "Discover a feed from INPUT on HOST using SESSION, then open it."
  (futur-bind
   (bluesky--feed-discovery-future host (plist-get session :handle) input)
   (lambda (response)
     (let ((generator (bluesky--select-feed-generator
                       (plist-get response :feeds))))
       (bluesky--open-custom-feed-timeline generator host session))
     nil)
   (lambda (err)
     (message "Unable to discover Bluesky feeds: %s"
              (bluesky--error-message err))
     nil)))

(defun bluesky--open-thread-uri (uri host session &optional post)
  "Open a thread buffer for URI on HOST using SESSION.
POST, when present, is used to build a friendlier buffer name."
  (let* ((handle (plist-get session :handle))
         (buffer-name (if post
                          (bluesky--thread-buffer-name post)
                        (format "*Bluesky Thread: %s*"
                                (or (bluesky--clean-buffer-name-snippet uri)
                                    "post")))))
    (let ((buffer (get-buffer-create buffer-name)))
      (with-current-buffer buffer
        (bluesky-mode))
      (let ((root (vui-mount
                   (vui-component 'bluesky-thread
                     :host host
                     :handle handle
                     :uri uri)
                   buffer-name)))
        (with-current-buffer (vui-instance-buffer root)
          (setq-local vui--root-instance root)
          (setq-local bluesky--navigation-override-mode t)
          (setq-local bluesky-current-post-overlay nil)
          (setq-local bluesky-host host)
          (setq-local bluesky-feed-session session)
          (setq-local bluesky-feed-root root))
        (pop-to-buffer (vui-instance-buffer root))))))

(defun bluesky-open-thread ()
  "Open a thread view for the selected post or notification subject."
  (interactive nil bluesky-mode)
  (let* ((post (bluesky--selected-post))
         (notification (and (not post) (bluesky--selected-notification)))
         (uri (or (plist-get post :uri)
                  (plist-get notification :reasonSubject)
                  (user-error "Selected item does not have a post thread"))))
    (bluesky--open-thread-uri uri bluesky-host bluesky-feed-session post)))

(defun bluesky-activate-or-open-thread ()
  "Activate the widget at point, or open the selected post thread."
  (interactive nil bluesky-mode)
  (if (widget-at)
      (widget-button-press (point))
    (bluesky-open-thread)))

(defun bluesky--entry-repost-by (entry)
  "Return the reposter author view for feed ENTRY, if it is a repost."
  (let ((reason (plist-get entry :reason)))
    (when (equal (plist-get reason :$type) "app.bsky.feed.defs#reasonRepost")
      (plist-get reason :by))))

(defun bluesky--post-with-repost-by (post reposter)
  "Return POST annotated with REPOSTER when non-nil."
  (if (and post reposter)
      (plist-put (copy-sequence post) :bluesky-repost-by reposter)
    post))

(defun bluesky--feed-response-posts (response)
  "Return post views from a feed RESPONSE."
  (mapcar (lambda (entry)
            (bluesky--post-with-repost-by
             (plist-get entry :post)
             (bluesky--entry-repost-by entry)))
          (append (plist-get response :feed) nil)))

(defun bluesky--feed-post-depth (post)
  "Return POST's logical timeline reply depth."
  (or (plist-get post :bluesky-timeline-depth) 0))

(defun bluesky--feed-post-visual-depth (post)
  "Return POST's visual timeline indentation depth."
  (or (plist-get post :bluesky-visual-depth)
      (bluesky--feed-post-depth post)))

(defun bluesky--feed-post-new-p (post)
  "Return non-nil when POST was introduced by the most recent load."
  (plist-get post :bluesky-new-post))

(defun bluesky--flatten-feed-posts (posts)
  "Return flattened render items for POSTS, honoring timeline depths."
  (let ((seen (make-hash-table :test #'equal))
        items)
    (dolist (post posts items)
      (setq items
            (append items
                    (bluesky-model-flatten-posts
                     (list post)
                     (bluesky--feed-post-depth post)
                     t
                     nil
                     seen
                     (bluesky--feed-post-visual-depth post)))))))

(defun bluesky--post-uri (post)
  "Return POST's AT URI, if present."
  (plist-get post :uri))

(defun bluesky--post-reply-ref (post)
  "Return POST's record-level reply reference, if present."
  (plist-get (plist-get post :record) :reply))

(defun bluesky--strong-ref-uri (ref)
  "Return the AT URI from strong REF, if present."
  (plist-get ref :uri))

(defun bluesky--post-reply-parent-uri (post)
  "Return POST's record-level reply parent URI, if present."
  (bluesky--strong-ref-uri (plist-get (bluesky--post-reply-ref post) :parent)))

(defun bluesky--post-direct-reply-to-p (child parent)
  "Return non-nil when CHILD's record directly replies to PARENT."
  (let ((parent-uri (bluesky--post-uri parent))
        (reply-parent-uri (bluesky--post-reply-parent-uri child)))
    (and parent-uri
         reply-parent-uri
         (equal reply-parent-uri parent-uri))))

(defun bluesky--post-context-parent-uri (post)
  "Return POST's timeline context parent URI hint, if present."
  (plist-get post :bluesky-context-parent-uri))

(defun bluesky--post-contextual-p (post)
  "Return non-nil when POST was introduced as timeline reply context."
  (plist-get post :bluesky-context-post))

(defun bluesky--timeline-entry-reply-p (entry)
  "Return non-nil when ENTRY is a reply in either feed or record metadata."
  (or (plist-get entry :reply)
      (bluesky--post-reply-ref (plist-get entry :post))))

(defun bluesky--timeline-entry-complete-reply-context-p (entry)
  "Return non-nil when ENTRY has app-view root and parent reply context."
  (let ((reply (plist-get entry :reply)))
    (and (plist-get reply :root)
         (plist-get reply :parent))))

(defun bluesky--post-with-timeline-depth (post depth)
  "Return a copy of POST annotated with logical reply DEPTH."
  (plist-put (copy-sequence post) :bluesky-timeline-depth depth))

(defun bluesky--post-with-visual-depth (post depth)
  "Return a copy of POST annotated for visual indentation at DEPTH."
  (plist-put (copy-sequence post) :bluesky-visual-depth depth))

(defun bluesky--post-with-context-parent (post parent-uri)
  "Return a copy of POST annotated with timeline context PARENT-URI."
  (let ((copy (copy-sequence post)))
    (setq copy (plist-put copy :bluesky-context-post t))
    (plist-put copy :bluesky-context-parent-uri parent-uri)))

(defun bluesky--post-with-new-marker (post new)
  "Return a copy of POST with its transient new marker set to NEW."
  (plist-put (copy-sequence post) :bluesky-new-post new))

(defun bluesky--post-known-parent-uri (post post-table)
  "Return POST's visible parent URI using POST-TABLE, when known.
Record-level reply parents are preferred.  Timeline context parent hints are a
fallback for partial app-view context, where the exact parent is not available
in the loaded posts."
  (when (bluesky--post-contextual-p post)
    (let ((record-parent (bluesky--post-reply-parent-uri post))
          (context-parent (bluesky--post-context-parent-uri post)))
      (or (and record-parent
               (gethash record-parent post-table)
               record-parent)
          (and context-parent
               (gethash context-parent post-table)
               context-parent)))))

(defun bluesky--arrange-post-tree (posts)
  "Return unique POSTS arranged so context descendants follow shown ancestors.
The result is still a flat list of post views, with `:bluesky-timeline-depth'
set to each post's logical reply depth and `:bluesky-visual-depth' set to its
visual indentation depth.  When `bluesky-combine-self-threads' is non-nil, a
confirmed direct self-reply by the same author keeps its parent's visual depth
and is marked `:bluesky-continuation' while still advancing logical depth."
  (let ((post-table (make-hash-table :test #'equal))
        ordered roots)
    (dolist (post posts)
      (let ((uri (bluesky--post-uri post)))
        (unless (and uri (gethash uri post-table))
          (when uri
            (puthash uri post post-table))
          (push post ordered))))
    (setq ordered (nreverse ordered))
    (let ((children (make-hash-table :test #'equal)))
      (dolist (post ordered)
        (let ((uri (bluesky--post-uri post))
              (parent-uri (bluesky--post-known-parent-uri post post-table)))
          (if (and uri parent-uri (not (equal parent-uri uri)))
              (puthash parent-uri
                       (cons post (gethash parent-uri children))
                       children)
            (push post roots))))
      (let (result
            (rendered (make-hash-table :test #'equal)))
        (cl-labels ((emit
                      (post depth &optional visual-depth continuation)
                      (let ((uri (bluesky--post-uri post))
                            (visual-depth (or visual-depth depth)))
                        (unless (and uri (gethash uri rendered))
                          (when uri
                            (puthash uri t rendered))
                          (push (bluesky--post-with-visual-depth
                                 (bluesky--post-with-timeline-depth
                                  (bluesky-model-post-with-continuation
                                   post continuation)
                                  depth)
                                 visual-depth)
                                result)
                          (when uri
                            (let* ((kids (reverse (gethash uri children)))
                                   (self-kid
                                    (and bluesky-combine-self-threads
                                         (cl-find-if
                                          (lambda (child)
                                            (and (bluesky--post-direct-reply-to-p
                                                  child post)
                                                 (bluesky-model-same-author-p
                                                  post child)))
                                          kids)))
                                   (other-kids
                                    (if self-kid
                                        (cl-remove self-kid kids
                                                   :test #'eq :count 1)
                                      kids)))
                              (when self-kid
                                (emit self-kid
                                      (1+ depth)
                                      visual-depth
                                      (null (bluesky-model-post-quote-posts
                                             post))))
                              (dolist (child other-kids)
                                (emit child
                                      (1+ depth)
                                      (1+ visual-depth)
                                      nil))))))))
          (dolist (root (nreverse roots))
            (emit root 0 0 nil))
          (dolist (post ordered)
            (emit post 0 0 nil)))
        (nreverse result)))))

(defun bluesky--clear-new-post-markers (posts)
  "Return copies of POSTS with transient new markers cleared."
  (mapcar (lambda (post) (bluesky--post-with-new-marker post nil)) posts))

(defun bluesky--seen-post-uris (posts)
  "Return a hash table of URIs in POSTS."
  (let ((seen (make-hash-table :test #'equal)))
    (dolist (post posts seen)
      (when-let* ((uri (bluesky--post-uri post)))
        (puthash uri t seen)))))

(defun bluesky--replace-posts-mark-new (old-posts new-posts)
  "Return NEW-POSTS with only posts absent from OLD-POSTS marked new.
No posts are marked new when OLD-POSTS is nil, which covers initial loads."
  (if (null old-posts)
      (bluesky--arrange-post-tree
       (bluesky--clear-new-post-markers new-posts))
    (let ((seen (bluesky--seen-post-uris old-posts)))
      (bluesky--arrange-post-tree
       (mapcar
        (lambda (post)
          (bluesky--post-with-new-marker
           post
           (let ((uri (bluesky--post-uri post)))
             (and uri (not (gethash uri seen))))))
        new-posts)))))

(defun bluesky--append-unique-posts (posts new-posts)
  "Return POSTS with NEW-POSTS appended, skipping duplicate post URIs."
  (let ((seen (make-hash-table :test #'equal))
        (existing (bluesky--clear-new-post-markers posts))
        additions)
    (dolist (post posts)
      (when-let* ((uri (bluesky--post-uri post)))
        (puthash uri t seen)))
    (dolist (post new-posts)
      (let ((uri (bluesky--post-uri post)))
        (unless (and uri (gethash uri seen))
          (when uri
            (puthash uri t seen))
          (push (bluesky--post-with-new-marker post t) additions))))
    (bluesky--arrange-post-tree (append existing (nreverse additions)))))

(defun bluesky--context-chain-posts (posts)
  "Return unique POSTS annotated with timeline context parent hints."
  (let ((seen (make-hash-table :test #'equal))
        previous-uri
        result)
    (dolist (post posts (nreverse result))
      (let ((uri (bluesky--post-uri post)))
        (unless (and uri (gethash uri seen))
          (when uri
            (puthash uri t seen))
          (push (bluesky--post-with-context-parent post previous-uri)
                result))
        (when uri
          (setq previous-uri uri))))))

(defun bluesky--timeline-entry-context-posts (entry)
  "Return renderable posts for timeline ENTRY with reply context."
  (let* ((repost-by (bluesky--entry-repost-by entry))
         (post (bluesky--post-with-repost-by (plist-get entry :post) repost-by))
         (reply (plist-get entry :reply))
         (root (plist-get reply :root))
         (parent (plist-get reply :parent))
         (thread-context (plist-get entry :bluesky-thread-context-posts))
         (context-posts
          (if thread-context
              (if repost-by
                  (let ((target-uri (bluesky--post-uri post)))
                    (mapcar (lambda (candidate)
                              (if (equal (bluesky--post-uri candidate) target-uri)
                                  (bluesky--post-with-repost-by candidate repost-by)
                                candidate))
                            thread-context))
                thread-context)
            (delq nil (list root parent post)))))
    (if (or reply thread-context)
        (bluesky--context-chain-posts context-posts)
      (list post))))

(defun bluesky--timeline-response-posts (response)
  "Return home timeline post views from RESPONSE.
Reply entries are handled according to `bluesky-timeline-reply-display'."
  (let ((seen-entries (make-hash-table :test #'equal))
        additions)
    (cl-labels ((seen-entry-p (entry)
                  (when-let* ((uri (bluesky--post-uri (plist-get entry :post))))
                    (prog1 (gethash uri seen-entries)
                      (puthash uri t seen-entries))))
                (collect (new-posts)
                  (setq additions (nconc additions new-posts))))
      (dolist (entry (append (plist-get response :feed) nil)
                     (bluesky--arrange-post-tree additions))
        (unless (seen-entry-p entry)
          (let ((entry-post (bluesky--post-with-repost-by
                             (plist-get entry :post)
                             (bluesky--entry-repost-by entry))))
            (pcase bluesky-timeline-reply-display
              ('hide
               (unless (bluesky--timeline-entry-reply-p entry)
                 (collect (list entry-post))))
              ('context
               (unless (and (bluesky--timeline-entry-reply-p entry)
                            (not (or (plist-get entry :reply)
                                     (plist-get entry :bluesky-thread-context-posts))))
                 (collect (bluesky--timeline-entry-context-posts entry))))
              (_
               (collect (list entry-post))))))))))

(defun bluesky--timeline-entry-context-skips-ancestors-p (entry)
  "Return non-nil when ENTRY's app-view context skips known reply ancestors."
  (let* ((reply (plist-get entry :reply))
         (root (plist-get reply :root))
         (parent (plist-get reply :parent))
         (post (plist-get entry :post))
         (root-uri (bluesky--post-uri root))
         (parent-uri (bluesky--post-uri parent))
         (post-parent-uri (bluesky--post-reply-parent-uri post))
         (parent-parent-uri (bluesky--post-reply-parent-uri parent)))
    (or (and post-parent-uri
             parent-uri
             (not (equal post-parent-uri parent-uri)))
        (and root-uri
             parent-uri
             (not (equal root-uri parent-uri))
             parent-parent-uri
             (not (equal root-uri parent-parent-uri))))))

(defun bluesky--timeline-entry-needs-thread-context-p (entry)
  "Return non-nil when ENTRY needs a thread fetch for reply context."
  (and (eq bluesky-timeline-reply-display 'context)
       (not (plist-get entry :bluesky-thread-context-posts))
       (bluesky--post-reply-ref (plist-get entry :post))
       (or (not (bluesky--timeline-entry-complete-reply-context-p entry))
           (bluesky--timeline-entry-context-skips-ancestors-p entry))
       (plist-get (plist-get entry :post) :uri)))

(defun bluesky--thread-context-posts (thread)
  "Return THREAD's root-to-selected post views."
  (mapcar (lambda (item) (plist-get item :post))
          (seq-filter (lambda (item) (plist-get item :render))
                      (bluesky-model-thread-items thread))))

(defun bluesky--timeline-entry-resolve-thread-context (host handle entry)
  "Return a future resolving ENTRY's missing reply context from HOST.
HANDLE identifies the user whose home timeline is being resolved."
  (if (not (bluesky--timeline-entry-needs-thread-context-p entry))
      (futur-done entry)
    (futur-bind
     (bluesky-conn-get-post-thread host handle
                                   (plist-get (plist-get entry :post) :uri)
                                   0 20)
     (lambda (response)
       (plist-put (copy-sequence entry)
                  :bluesky-thread-context-posts
                  (bluesky--thread-context-posts
                   (plist-get response :thread))))
     (lambda (_err)
       entry))))

(defun bluesky--timeline-response-resolve-reply-context (host handle response)
  "Return a future for RESPONSE with missing reply context from HOST.
HANDLE identifies the user whose home timeline is being resolved."
  (let ((entries (append (plist-get response :feed) nil)))
    (futur-bind
     (apply #'futur-list
            (mapcar (lambda (entry)
                      (bluesky--timeline-entry-resolve-thread-context
                       host handle entry))
                    entries))
     (lambda (resolved-entries)
       (plist-put (copy-sequence response)
                  :feed
                  (vconcat resolved-entries))))))

(defun bluesky--post-record-notification-p (notification)
  "Return non-nil when NOTIFICATION contains an app.bsky.feed.post record."
  (equal (plist-get (plist-get notification :record) :$type)
         "app.bsky.feed.post"))

(defun bluesky--post-batch (host handle uris)
  "Return a future for post URIS from HOST using HANDLE.
Resolve to nil rather than failing when the optional hydration request fails."
  (futur-bind
   (bluesky-conn-get-posts host handle uris)
   (lambda (response) (append (plist-get response :posts) nil))
   (lambda (_err) nil)))

(defun bluesky--fetch-posts-by-uri (host handle uris)
  "Return a future resolving to a hash table mapping URI to post view.
Fetches URIS from HOST using HANDLE in batches of at most 25."
  (let ((uris (seq-uniq (delq nil uris) #'equal)))
    (if (null uris)
        (futur-done (make-hash-table :test #'equal))
      (futur-bind
       (apply #'futur-list
              (mapcar (lambda (batch)
                        (bluesky--post-batch host handle batch))
                      (seq-partition uris 25)))
       (lambda (post-batches)
         (let ((posts-by-uri (make-hash-table :test #'equal)))
           (dolist (post (apply #'append post-batches))
             (puthash (plist-get post :uri) post posts-by-uri))
           posts-by-uri))))))

(defun bluesky--resolve-unhydrated-embeds
    (host handle value collect-uris apply-embeds &optional max-rounds
          initial-posts-by-uri attempted-uris)
  "Return a future resolving unhydrated embeds in VALUE from HOST using HANDLE.
COLLECT-URIS is called with VALUE to return unhydrated post URIs.
APPLY-EMBEDS is called with VALUE and a hash table mapping URI to post view.
MAX-ROUNDS bounds the number of `getPosts' rounds.
INITIAL-POSTS-BY-URI seeds already-fetched post views.
ATTEMPTED-URIS lists post URIs already requested in an earlier fetch."
  (let ((posts-by-uri (make-hash-table :test #'equal))
        (attempted (make-hash-table :test #'equal))
        (limit (or max-rounds bluesky-max-embed-hydration-rounds)))
    (when initial-posts-by-uri
      (maphash (lambda (uri post)
                 (puthash uri post posts-by-uri)
                 (puthash uri t attempted))
               initial-posts-by-uri))
    (dolist (uri attempted-uris)
      (puthash uri t attempted))
    (let ((initial (if (> (hash-table-count posts-by-uri) 0)
                       (funcall apply-embeds value posts-by-uri)
                     value)))
      (cl-labels
          ((step (current remaining)
             (let ((pending (cl-remove-if
                             (lambda (uri) (gethash uri attempted))
                             (funcall collect-uris current))))
               (if (or (null pending) (<= remaining 0))
                   (futur-done current)
                 (dolist (uri pending)
                   (puthash uri t attempted))
                 (futur-bind
                  (bluesky--fetch-posts-by-uri host handle pending)
                  (lambda (fetched)
                    (maphash (lambda (uri post)
                               (puthash uri post posts-by-uri))
                             fetched)
                    (step (funcall apply-embeds current posts-by-uri)
                          (1- remaining))))))))
        (step initial limit)))))

(defun bluesky--posts-resolve-unhydrated-embeds
    (host handle posts &optional max-rounds initial-posts-by-uri
          attempted-uris)
  "Return a future resolving unhydrated embeds in POSTS from HOST using HANDLE.
MAX-ROUNDS bounds the number of hydration fetch rounds.
INITIAL-POSTS-BY-URI seeds already-fetched post views.
ATTEMPTED-URIS lists post URIs already requested in an earlier fetch."
  (bluesky--resolve-unhydrated-embeds
   host handle posts
   #'bluesky-model-unhydrated-embed-post-uris
   (lambda (current posts-by-uri)
     (mapcar (lambda (post)
               (bluesky-model-apply-hydrated-embeds post posts-by-uri))
             current))
   max-rounds
   initial-posts-by-uri
   attempted-uris))

(defun bluesky--thread-resolve-unhydrated-embeds
    (host handle thread &optional max-rounds)
  "Return a future resolving unhydrated embeds in THREAD from HOST using HANDLE.
MAX-ROUNDS bounds the number of hydration fetch rounds."
  (bluesky--resolve-unhydrated-embeds
   host handle thread
   #'bluesky-model-thread-unhydrated-embed-post-uris
   #'bluesky-model-thread-apply-hydrated-embeds
   max-rounds))

(defun bluesky--notification-post (notification)
  "Return NOTIFICATION as a post-like app-view object, if possible."
  (if (bluesky--post-record-notification-p notification)
      (or (plist-get notification :bluesky-hydrated-post)
          (list :uri (plist-get notification :uri)
                :cid (plist-get notification :cid)
                :author (plist-get notification :author)
                :record (plist-get notification :record)
                :labels (plist-get notification :labels)))
    (plist-get notification :bluesky-subject-post)))

(defun bluesky--notification-subject-post-uri (notification)
  "Return the post URI that should be hydrated for NOTIFICATION.
Post-record notifications already contain the reply, mention, or quote that
should be rendered and therefore do not need subject hydration."
  (unless (bluesky--post-record-notification-p notification)
    (let ((record-subject-uri
           (plist-get (plist-get (plist-get notification :record) :subject)
                      :uri))
          (reason-subject (plist-get notification :reasonSubject)))
      (or record-subject-uri
          (when (bluesky-model-post-uri-p reason-subject)
            reason-subject)))))

(defun bluesky--notification-embed-post-uri (notification)
  "Return NOTIFICATION's post URI when its post record has an unhydrated embed."
  (when (and (bluesky--post-record-notification-p notification)
             (not (plist-get notification :bluesky-hydrated-post))
             (plist-get (plist-get notification :record) :embed))
    (let ((uri (plist-get notification :uri)))
      (when (bluesky-model-post-uri-p uri)
        uri))))

(defun bluesky--notification-subject-post-uris (notifications)
  "Return unique post subject URIs found in NOTIFICATIONS."
  (seq-uniq
   (delq nil
         (mapcar #'bluesky--notification-subject-post-uri notifications))
   #'equal))

(defun bluesky--notifications-response-resolve-subject-posts
    (host handle response)
  "Return a future enriching notification RESPONSE with hydrated post views.
HOST and HANDLE identify the authenticated AppView request."
  (let* ((notifications (append (plist-get response :notifications) nil))
         (uris (seq-uniq
                (append
                 (bluesky--notification-subject-post-uris notifications)
                 (delq nil
                       (mapcar #'bluesky--notification-embed-post-uri
                               notifications)))
                #'equal)))
    (if (null uris)
        (futur-done response)
      (futur-bind
       (bluesky--fetch-posts-by-uri host handle uris)
       (lambda (posts-by-uri)
         (let (fetched-posts)
           (maphash (lambda (_uri post) (push post fetched-posts))
                    posts-by-uri)
           (futur-bind
            (bluesky--posts-resolve-unhydrated-embeds
             host handle (nreverse fetched-posts)
             nil posts-by-uri uris)
            (lambda (resolved-posts)
              (let ((resolved-by-uri (make-hash-table :test #'equal)))
                (dolist (post resolved-posts)
                  (puthash (plist-get post :uri) post resolved-by-uri))
                (plist-put
                 (copy-sequence response)
                 :notifications
                 (vconcat
                  (mapcar
                   (lambda (notification)
                     (let ((subject-uri
                            (bluesky--notification-subject-post-uri
                             notification))
                           (embed-uri
                            (bluesky--notification-embed-post-uri
                             notification)))
                       (cond
                        ((and subject-uri
                              (gethash subject-uri resolved-by-uri))
                         (plist-put (copy-sequence notification)
                                    :bluesky-subject-post
                                    (gethash subject-uri resolved-by-uri)))
                        ((and embed-uri
                              (gethash embed-uri resolved-by-uri))
                         (plist-put (copy-sequence notification)
                                    :bluesky-hydrated-post
                                    (gethash embed-uri resolved-by-uri)))
                        (t notification))))
                   notifications))))))))))))

(defun bluesky--notification-item-id (notification)
  "Return a stable item id for NOTIFICATION."
  (string-join
   (delq nil
         (list (plist-get notification :uri)
               (plist-get notification :cid)
               (plist-get notification :reason)))
   "#"))

(defun bluesky--notification-items (notifications)
  "Return navigable items for NOTIFICATIONS."
  (let (items)
    (dolist (notification notifications (nreverse items))
      (let* ((id (bluesky--notification-item-id notification))
             (post (bluesky--notification-post notification)))
        (push (list :id id
                    :notification notification
                    :post post
                    :render t)
              items)
        (when post
          (dolist (quote (bluesky-model-flatten-posts
                          (bluesky-model-post-quote-posts post)
                          1 nil id))
            (push quote items)))))))

(defun bluesky--render-paged-feed
    (host handle title empty-message fetch-key fetch-page page-posts posts cursor
          loading error items selected-id refresh-requested extend-requested
          &optional preserve-next-highlight)
  "Render a paged Bluesky feed.
HOST is the Bluesky host for the feed and HANDLE identifies the active account.
TITLE is the heading text for the feed buffer.
EMPTY-MESSAGE is shown when there are no posts.
FETCH-KEY identifies the feed inputs for VUI effects.  FETCH-PAGE is called with
a cursor, or nil for the first page.  PAGE-POSTS extracts post views from a
response.  POSTS and CURSOR are the currently loaded posts and next-page
cursor.  LOADING, ERROR, ITEMS, SELECTED-ID, REFRESH-REQUESTED, and
EXTEND-REQUESTED are VUI state values.  PRESERVE-NEXT-HIGHLIGHT non-nil means
the next selected-post highlight should not move point."
  (let ((current-items (bluesky--flatten-feed-posts posts)))
    (vui-use-effect (posts)
      (bluesky--remember-post-authors posts)
      nil)
    (vui-use-effect (posts)
      (let ((ids (mapcar (lambda (item) (plist-get item :id)) current-items))
            (new-ids (mapcar
                      (lambda (item) (plist-get item :id))
                      (seq-filter
                       (lambda (item)
                         (and (plist-get item :render)
                              (bluesky--feed-post-new-p
                               (plist-get item :post))))
                       current-items))))
        (vui-batch
         (vui-set-state :items current-items))
        (when (and ids (not (member (bluesky--timeline-state :selected-id) ids)))
          (setq bluesky--selected-id
                (if (and selected-id (member selected-id ids))
                    selected-id
                  (car ids))))
        (bluesky--schedule-new-post-highlights new-ids))
      nil))
  (vui-use-effect (items)
    (bluesky--schedule-thread-folds)
    (bluesky--schedule-highlight
     (bluesky--timeline-state :selected-id)
     preserve-next-highlight)
    (when preserve-next-highlight
      (setq bluesky--selection-from-point-preserve-next-highlight nil))
    nil)
  (vui-use-effect (fetch-key refresh-requested)
    (vui-batch
     (vui-set-state :loading t)
     (vui-set-state :error nil))
    (bluesky--future-set-state
     (futur-bind
      (funcall fetch-page nil)
      (lambda (response)
        (futur-bind
         (bluesky--posts-resolve-unhydrated-embeds
          host handle (funcall page-posts response))
         (lambda (resolved-posts)
           (list :cursor (plist-get response :cursor)
                 :posts resolved-posts)))))
     :posts
     (lambda (result)
       (vui-batch
        (vui-set-state :cursor (plist-get result :cursor)))
       (bluesky--replace-posts-mark-new posts (plist-get result :posts)))
     :error)
    nil)
  (vui-use-effect (extend-requested)
    (when (and extend-requested cursor (not loading))
      (vui-batch
       (vui-set-state :loading t)
       (vui-set-state :error nil))
      (bluesky--future-set-state
       (futur-bind
        (funcall fetch-page cursor)
        (lambda (response)
          (futur-bind
           (bluesky--posts-resolve-unhydrated-embeds
            host handle (funcall page-posts response))
           (lambda (resolved-posts)
             (list :cursor (plist-get response :cursor)
                   :posts resolved-posts)))))
       :posts
       (lambda (result)
         (vui-batch
          (vui-set-state :cursor (plist-get result :cursor)))
         (bluesky--append-unique-posts posts (plist-get result :posts)))
       :error))
    nil)
  (vui-vstack
   (vui-hstack
    (vui-text title :face 'bluesky-heading)
    (vui-button "Refresh"
      :on-click (lambda ()
                  (vui-set-state :refresh-requested (current-time)))))
   (when error
     (vui-text (bluesky--error-message error) :face 'bluesky-error))
   (when loading
     (vui-text "Loading..." :face 'bluesky-muted))
   (if items
       (bluesky-ui-item-list
        (seq-filter (lambda (item) (plist-get item :render)) items)
        (lambda (item)
          (bluesky-ui-post host
                           (plist-get item :post)
                           (plist-get item :id)
                           (or (plist-get item :visual-depth)
                               (plist-get item :depth))))
        (lambda (item) (plist-get item :id)))
     (unless loading
       (vui-text empty-message :face 'bluesky-muted)))
   (when cursor
     (vui-button "Load more"
       :on-click (lambda ()
                   (vui-set-state :extend-requested (current-time)))))))

(defun bluesky--render-paged-notifications
    (host title empty-message fetch-key fetch-page notifications cursor
          loading error items selected-id refresh-requested extend-requested)
  "Render paged Bluesky NOTIFICATIONS.
HOST, TITLE, EMPTY-MESSAGE, FETCH-KEY, FETCH-PAGE, and the remaining arguments
mirror `bluesky--render-paged-feed'."
  (let ((current-items (bluesky--notification-items notifications)))
    (vui-use-effect (notifications)
      (dolist (notification notifications)
        (bluesky--remember-author (plist-get notification :author)))
      nil)
    (vui-use-effect (notifications)
      (let ((ids (mapcar (lambda (item) (plist-get item :id)) current-items)))
        (vui-batch
         (vui-set-state :items current-items))
        (when (and ids (not (member (bluesky--timeline-state :selected-id) ids)))
          (setq bluesky--selected-id
                (if (and selected-id (member selected-id ids))
                    selected-id
                  (car ids)))))
      nil))
  (vui-use-effect (items)
    (bluesky--schedule-thread-folds)
    (bluesky--schedule-highlight
     (bluesky--timeline-state :selected-id)
     bluesky--selection-from-point-preserve-next-highlight)
    (setq bluesky--selection-from-point-preserve-next-highlight nil)
    nil)
  (vui-use-effect (fetch-key refresh-requested)
    (vui-batch
     (vui-set-state :loading t)
     (vui-set-state :error nil))
    (bluesky--future-set-state
     (funcall fetch-page nil)
     :notifications
     (lambda (response)
       (vui-batch
        (vui-set-state :cursor (plist-get response :cursor)))
       (append (plist-get response :notifications) nil))
     :error)
    nil)
  (vui-use-effect (extend-requested)
    (when (and extend-requested cursor (not loading))
      (vui-batch
       (vui-set-state :loading t)
       (vui-set-state :error nil))
      (bluesky--future-set-state
       (funcall fetch-page cursor)
       :notifications
       (lambda (response)
         (vui-batch
          (vui-set-state :cursor (plist-get response :cursor)))
         (append notifications
                 (append (plist-get response :notifications) nil)))
       :error))
    nil)
  (vui-vstack
   (vui-hstack
    (vui-text title :face 'bluesky-heading)
    (vui-button "Refresh"
      :on-click (lambda ()
                  (vui-set-state :refresh-requested (current-time)))))
   (when error
     (vui-text (bluesky--error-message error) :face 'bluesky-error))
   (when loading
     (vui-text "Loading..." :face 'bluesky-muted))
   (if items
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
        (lambda (item) (plist-get item :id)))
     (unless loading
       (vui-text empty-message :face 'bluesky-muted)))
   (when cursor
     (vui-button "Load more"
       :on-click (lambda ()
                   (vui-set-state :extend-requested (current-time)))))))

(vui-defcomponent bluesky-timeline (host handle)
  "Render a Bluesky timeline."
  :state ((posts nil)
          (cursor nil)
          (loading nil)
          (error nil)
          (items nil)
          (selected-id nil)
          (refresh-requested nil)
          (extend-requested nil))
  :render
  (bluesky--render-paged-feed
   host
   handle
   (format "Timeline for %s" handle)
   "No posts loaded."
   (list 'timeline host handle)
   (lambda (cursor)
     (futur-bind
      (bluesky-conn-get-timeline host handle cursor 50)
      (lambda (response)
        (bluesky--timeline-response-resolve-reply-context
         host handle response))))
   #'bluesky--timeline-response-posts
   posts cursor loading error items selected-id refresh-requested
   extend-requested
   bluesky--selection-from-point-preserve-next-highlight))

(vui-defcomponent bluesky-author-timeline (host handle actor)
  "Render ACTOR's Bluesky author timeline."
  :state ((posts nil)
          (cursor nil)
          (loading nil)
          (error nil)
          (items nil)
          (selected-id nil)
          (refresh-requested nil)
          (extend-requested nil))
  :render
  (bluesky--render-paged-feed
   host
   handle
   (format "Author timeline for %s" actor)
   "No author posts loaded."
   (list 'author host handle actor)
   (lambda (cursor)
     (bluesky-conn-get-author-feed host handle actor cursor 50))
   #'bluesky--feed-response-posts
   posts cursor loading error items selected-id refresh-requested
   extend-requested))

(vui-defcomponent bluesky-search-timeline (host handle query tags title)
  "Render Bluesky search results for QUERY."
  :state ((posts nil)
          (cursor nil)
          (loading nil)
          (error nil)
          (items nil)
          (selected-id nil)
          (refresh-requested nil)
          (extend-requested nil))
  :render
  (bluesky--render-paged-feed
   host
   handle
   title
   "No search results loaded."
   (list 'search host handle query tags)
   (lambda (cursor)
     (bluesky-conn-search-posts host handle query cursor 50 "latest" tags))
   (lambda (results)
     (append (plist-get results :posts) nil))
   posts cursor loading error items selected-id refresh-requested
   extend-requested))

(vui-defcomponent bluesky-custom-feed-timeline (host handle feed title)
  "Render custom Bluesky FEED."
  :state ((posts nil)
          (cursor nil)
          (loading nil)
          (error nil)
          (items nil)
          (selected-id nil)
          (refresh-requested nil)
          (extend-requested nil))
  :render
  (bluesky--render-paged-feed
   host
   handle
   title
   "No feed posts loaded."
   (list 'custom-feed host handle feed)
   (lambda (cursor)
     (bluesky-conn-get-feed host handle feed cursor 50))
   #'bluesky--feed-response-posts
   posts cursor loading error items selected-id refresh-requested
   extend-requested))

(vui-defcomponent bluesky-notifications-view (host handle reasons title)
  "Render Bluesky notifications for HANDLE."
  :state ((notifications nil)
          (cursor nil)
          (loading nil)
          (error nil)
          (items nil)
          (selected-id nil)
          (refresh-requested nil)
          (extend-requested nil))
  :render
  (bluesky--render-paged-notifications
   host
   (format "%s for %s" title handle)
   "No notifications loaded."
   (list 'notifications host handle reasons)
   (lambda (cursor)
     (futur-bind
      (bluesky-conn-list-notifications host handle cursor 50 reasons)
      (lambda (response)
        (bluesky--notifications-response-resolve-subject-posts
         host handle response))))
   notifications cursor loading error items selected-id refresh-requested
   extend-requested))

(vui-defcomponent bluesky-thread (host handle uri)
  "Render the thread containing URI."
  :state ((thread nil)
          (loading nil)
          (error nil)
          (items nil)
          (selected-id nil)
          (refresh-requested nil))
  :render
  (progn
    (let ((current-items (and thread (bluesky-model-thread-items thread))))
      (vui-use-effect (thread)
        (dolist (item current-items)
          (bluesky--remember-author (plist-get (plist-get item :post) :author)))
        nil)
      (vui-use-effect (thread)
        (let ((ids (mapcar (lambda (item) (plist-get item :id)) current-items)))
          (vui-batch
           (vui-set-state :items current-items))
          (when (and ids (not (member (bluesky--timeline-state :selected-id) ids)))
            (setq bluesky--selected-id
                  (if (and selected-id (member selected-id ids))
                      selected-id
                    (car ids)))))
        nil))
    (vui-use-effect (items)
      (bluesky--schedule-thread-folds)
      (bluesky--schedule-highlight
       (bluesky--timeline-state :selected-id)
       bluesky--selection-from-point-preserve-next-highlight)
      (setq bluesky--selection-from-point-preserve-next-highlight nil)
      nil)
    (vui-use-effect (host handle uri refresh-requested)
      (vui-batch
       (vui-set-state :loading t)
       (vui-set-state :error nil))
      (bluesky--future-set-state
       (futur-bind
        (bluesky-conn-get-post-thread host handle uri 10 20)
        (lambda (resp)
          (bluesky--thread-resolve-unhydrated-embeds
           host handle (plist-get resp :thread))))
       :thread
       #'identity
       :error)
      nil)
    (vui-vstack
     (vui-text "Thread" :face 'bluesky-heading)
     (when error
       (vui-text (bluesky--error-message error) :face 'bluesky-error))
     (when loading
       (vui-text "Loading..." :face 'bluesky-muted))
     (if items
         (bluesky-ui-item-list
          (seq-filter (lambda (item) (plist-get item :render)) items)
          (lambda (item)
            (bluesky-ui-post host
                             (plist-get item :post)
                             (plist-get item :id)
                             (or (plist-get item :visual-depth)
                                 (plist-get item :depth))))
          (lambda (item) (plist-get item :id)))
       (unless loading
         (vui-text "No thread posts loaded." :face 'bluesky-muted))))))

(defun bluesky--authenticate
    (callback &optional username password host discard-result)
  "Authenticate and call CALLBACK with host and session.
USERNAME, PASSWORD, and HOST mirror `bluesky'.
When DISCARD-RESULT is non-nil, return nil from the async continuation after
calling CALLBACK."
  (let* ((host (or host bluesky-default-host))
         (authinfo (car (auth-source-search :host host
                                            :user (or username t)
                                            :require '(:user :secret)
                                            :max 1)))
         (username (or username
                       (when authinfo
                         (plist-get authinfo :user))
                       (read-string "Username: ")))
         (password (or password
                       (when authinfo
                         (plist-get authinfo :secret))
                       (read-passwd "Password: ")))
         (cached-session (and username
                              (bluesky-conn-get-session host username))))
    (unless (and username password)
      (error "Username and password are required"))
    (message "Bluesky: using %s for %s"
             (cond
              (cached-session "cached session")
              (authinfo "auth-source credentials")
              (t "prompted credentials"))
             host)
    (futur-bind
     (or cached-session
         (bluesky-conn-create-session host username password))
     (lambda (session)
       (message "Bluesky: connected as %s" (plist-get session :handle))
       (bluesky--remember-author session)
       (let ((result (funcall callback host session)))
         (unless discard-result
           result)))
     (lambda (err)
       (message "Unable to connect to Bluesky: %s"
                (bluesky--error-message err))
       (futur-failed err)))))

(defun bluesky--with-session
    (callback &optional username password host discard-result)
  "Call CALLBACK with a usable host and session.
USERNAME, PASSWORD, and HOST are optional login details.
When DISCARD-RESULT is non-nil, call CALLBACK for effect and return nil."
  (if (and (not username)
           (not password)
           (bound-and-true-p bluesky-feed-session))
      (progn
        (bluesky--remember-author bluesky-feed-session)
        (let ((result
               (funcall callback
                        (or host
                            (and (boundp 'bluesky-host) bluesky-host)
                            bluesky-default-host)
                        bluesky-feed-session)))
          (unless discard-result
            result)))
    (bluesky--authenticate
     callback username password host discard-result)))

;;;###autoload
(defun bluesky-author (actor &optional username password host)
  "Open ACTOR's Bluesky author timeline.
ACTOR can be a handle or DID.  USERNAME, PASSWORD, and HOST mirror `bluesky'."
  (interactive (list (bluesky--read-actor)))
  (let ((actor (bluesky--normalize-actor actor)))
    (bluesky--with-session
     (lambda (host session)
       (bluesky--open-author-timeline actor host session))
     username
     password
     host
     t)))

;;;###autoload
(defun bluesky-search (query &optional username password host)
  "Open a Bluesky search timeline for QUERY.
USERNAME, PASSWORD, and HOST mirror `bluesky'."
  (interactive (list (bluesky--read-search-query)))
  (let ((query (bluesky--normalize-search-query query)))
    (bluesky--with-session
     (lambda (host session)
       (bluesky--open-search-timeline query host session))
     username
     password
     host
     t)))

;;;###autoload
(defun bluesky-tag (tag &optional username password host)
  "Open a Bluesky tag timeline for TAG.
TAG may include a leading hash.  USERNAME, PASSWORD, and HOST mirror `bluesky'."
  (interactive (list (bluesky--read-tag)))
  (let ((tag (bluesky--normalize-tag tag)))
    (bluesky--with-session
     (lambda (host session)
       (bluesky--open-tag-timeline tag host session))
     username
     password
     host
     t)))

;;;###autoload
(defun bluesky-feed (feed &optional username password host)
  "Open a Bluesky custom feed timeline.
FEED can be an at:// feed generator URI, a search query, an @actor handle, or an
empty string to discover popular feeds.  USERNAME, PASSWORD, and HOST mirror
`bluesky'."
  (interactive (list (bluesky--read-feed-input)))
  (let ((feed (string-trim (or feed ""))))
    (bluesky--with-session
     (lambda (host session)
       (if (string-prefix-p "at://" feed)
           (bluesky--open-custom-feed-timeline feed host session)
         (bluesky--discover-and-open-feed feed host session)))
     username
     password
     host
     t)))

;;;###autoload
(defun bluesky-notifications (&optional username password host)
  "Open notifications for the authenticated account.
USERNAME, PASSWORD, and HOST mirror `bluesky'."
  (interactive)
  (bluesky--with-session
   (lambda (host session)
     (bluesky--open-notifications host session))
   username
   password
   host
   t))

;;;###autoload
(defun bluesky-likes (&optional username password host)
  "Open like notifications for the authenticated account.
USERNAME, PASSWORD, and HOST mirror `bluesky'."
  (interactive)
  (bluesky--with-session
   (lambda (host session)
     (bluesky--open-notifications
      host session (vector "like" "like-via-repost") "Likes"))
   username
   password
   host
   t))

;;;###autoload
(defun bluesky-replies (&optional username password host)
  "Open reply notifications for the authenticated account.
USERNAME, PASSWORD, and HOST mirror `bluesky'."
  (interactive)
  (bluesky--with-session
   (lambda (host session)
     (bluesky--open-notifications host session (vector "reply") "Replies"))
   username
   password
   host
   t))

;;;###autoload
(defun bluesky (&optional username password host)
  "Connect to a Bluesky server and render the user's feed.

USERNAME is the username to connect with.  It should not include the @
prefix.  This can be nil, and if so, the user will be found via
`auth-source-search'.  Otherwise, the user will be prompted for the
username.

PASSWORD is the password to connect with.  This can be nil, and if so,
the password will be found via `auth-source-search'.  Otherwise, the
user will be prompted for the password.

HOST is the Bluesky server to connect to."
  (interactive)
  (bluesky--authenticate
   (lambda (host session)
     (bluesky--mount-feed-buffer
      bluesky-timeline-buffer-name
      (vui-component 'bluesky-timeline
        :host host
        :handle (plist-get session :handle))
      host
      session
      nil
      '(:type timeline)))
   username
   password
   host
   t))

(provide 'bluesky)

;;; bluesky.el ends here
