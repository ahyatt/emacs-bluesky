;;; bluesky-filter.el --- LLM-driven rule-based feed filtering for Bluesky -*- lexical-binding: t; -*-

;; Copyright (c) 2026  Andrew Hyatt <ahyatt@gmail.com>

;; Author: Andrew Hyatt <ahyatt@gmail.com>
;; Homepage: https://github.com/ahyatt/emacs-bluesky
;; Keywords: outlines, hypermedia
;; Version: 0.1.0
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
;; `bluesky-filter' adds declarative, LLM-driven feed filtering for
;; `bluesky'.  Filter specs combine fast deterministic pre-filters with
;; typed LLM decision questions (`bool', `score', and `choice') evaluated
;; via `llm-decide-async', persistent verdict caching, upstream page
;; backfilling, and a filtered timeline buffer integrated with `bluesky-mode'.

;;; Code:

(require 'bluesky)
(require 'bluesky-conn)
(require 'bluesky-model)
(require 'bluesky-ui)
(require 'cl-lib)
(require 'futur)
(require 'llm)
(require 'pp)
(require 'seq)
(require 'subr-x)
(require 'vui)

(declare-function bluesky-filter-workflow-compile-rules
                  "bluesky-filter-workflow"
                  (host handle source description &optional sample-posts chat-provider))

(defgroup bluesky-filter nil
  "LLM-driven rule-based feed filtering for Bluesky."
  :group 'bluesky)

(defcustom bluesky-filter-chat-provider nil
  "The `llm' chat provider used for interactive rule creation and discovery."
  :type '(choice (const :tag "Unconfigured" nil)
                 sexp)
  :group 'bluesky-filter)

(defcustom bluesky-filter-decision-provider nil
  "The `llm' decision provider supporting `llm-decide-async'."
  :type '(choice (const :tag "Unconfigured" nil)
                 sexp)
  :group 'bluesky-filter)

(defcustom bluesky-filter-feeds nil
  "Alist of saved filtered feed rules as (NAME . SPEC)."
  :type '(alist :key-type string :value-type sexp)
  :group 'bluesky-filter)

(defcustom bluesky-filter-cache-file
  (locate-user-emacs-file "bluesky-filter-cache.json")
  "File path for the persistent filter verdict cache.
When nil, disk persistence is disabled."
  :type '(choice (const :tag "Disable disk cache" nil)
                 file)
  :group 'bluesky-filter)

(defcustom bluesky-filter-cache-max-entries 5000
  "Maximum number of entries retained in the persistent filter verdict cache."
  :type 'integer
  :group 'bluesky-filter)

(defcustom bluesky-filter-max-concurrency 5
  "Maximum number of concurrent `llm-decide-async' requests."
  :type 'integer
  :group 'bluesky-filter)

(defcustom bluesky-filter-target-page-size 15
  "Target number of passing posts to collect per filtered page."
  :type 'integer
  :group 'bluesky-filter)

(defcustom bluesky-filter-max-pages 5
  "Maximum number of upstream pages scanned while backfilling a filtered page."
  :type 'integer
  :group 'bluesky-filter)

(defcustom bluesky-filter-sample-size 12
  "Number of sample posts used during interactive rule discovery."
  :type 'integer
  :group 'bluesky-filter)

(defface bluesky-filter-pass-face
  '((t :inherit success))
  "Face for pass banners shown on matching posts when rejected posts are visible.")

(defface bluesky-filter-reject-face
  '((t :inherit shadow))
  "Face for rejection banners shown on filtered-out posts.")

(defun bluesky-filter-resolve-decision-provider (&optional provider)
  "Return a usable `llm' decision provider, preferring PROVIDER.
Falls back to `bluesky-filter-decision-provider', then
`bluesky-filter-chat-provider' if it advertises the `decision' capability.
Signals a `user-error' with configuration instructions otherwise."
  (or provider
      bluesky-filter-decision-provider
      (and bluesky-filter-chat-provider
           (memq 'decision (llm-capabilities bluesky-filter-chat-provider))
           bluesky-filter-chat-provider)
      (user-error
       (concat "No Bluesky filter decision provider configured.  "
               "Set `bluesky-filter-decision-provider' to an `llm' decision "
               "provider, or set `bluesky-filter-chat-provider' to a provider "
               "supporting `decision'"))))

;;;; Rule Spec Schema & Validation

(defun bluesky-filter--plist-p (value)
  "Return non-nil when VALUE is a proper plist with keyword keys."
  (and (listp value)
       (let ((tail value)
             (valid t))
         (while (and valid (consp tail))
           (if (and (keywordp (car tail))
                    (consp (cdr tail)))
               (setq tail (cddr tail))
             (setq valid nil)))
         (and valid (null tail)))))

(defun bluesky-filter--non-empty-string-p (value)
  "Return non-nil when VALUE is a non-empty string after trimming."
  (and (stringp value)
       (not (string-empty-p (string-trim value)))))

(defun bluesky-filter--check-plist-keys (plist allowed context)
  "Signal a `user-error' if PLIST has any key not in ALLOWED for CONTEXT."
  (let ((tail plist))
    (while tail
      (unless (memq (car tail) allowed)
        (user-error "Unknown %s key: %S" context (car tail)))
      (setq tail (cddr tail)))))

(defun bluesky-filter--finite-number-p (value)
  "Return non-nil when VALUE is a finite number."
  (and (numberp value)
       (or (integerp value)
           (and (not (isnan value))
                (< -1.0e+INF value 1.0e+INF)))))

(defconst bluesky-filter--max-regex-length 256
  "Maximum permitted length for user-supplied pre-filter regexps.")

(defun bluesky-filter--regex-unsafe-p (regexp)
  "Return a reason string if REGEXP contains backreferences or nested quantifiers."
  (let ((len (length regexp))
        (i 0)
        (in-char-class nil)
        (char-class-start nil)
        (group-stack nil)
        (prev-quant nil)
        (reason nil))
    (while (and (< i len) (not reason))
      (let ((ch (aref regexp i)))
        (cond
         (in-char-class
          (cond
           ((and (eq ch ?\])
                 (> i char-class-start))
            (setq in-char-class nil
                  char-class-start nil
                  prev-quant nil))
           ((and (eq ch ?^)
                 (= i char-class-start))
            (setq char-class-start (1+ i))))
          (setq i (1+ i)))
         ((eq ch ?\\)
          (if (>= (1+ i) len)
              (setq i (1+ i))
            (let ((next (aref regexp (1+ i))))
              (cond
               ((<= ?1 next ?9)
                (setq reason "backreferences are not allowed"))
               ((eq next ?\()
                (let ((non-capturing (and (< (+ i 3) len)
                                          (eq (aref regexp (+ i 2)) ??)
                                          (eq (aref regexp (+ i 3)) ?:))))
                  (push nil group-stack)
                  (setq prev-quant nil
                        i (+ i (if non-capturing 4 2)))))
               ((eq next ?\))
                (let ((had-quant (pop group-stack)))
                  (setq i (+ i 2))
                  (when (and had-quant (< i len)
                             (or (memq (aref regexp i) '(?* ?+))
                                 (and (< (1+ i) len)
                                      (eq (aref regexp i) ?\\)
                                      (eq (aref regexp (1+ i)) ?\{))))
                    (setq reason "nested quantifiers inside repeated group are not allowed"))
                  (when (and had-quant group-stack)
                    (setcar group-stack t))
                  (setq prev-quant nil)))
               ((eq next ?\{)
                (if prev-quant
                    (setq reason "stacked quantifiers are not allowed")
                  (let ((close (string-match "\\\\}" regexp (+ i 2))))
                    (when group-stack
                      (setcar group-stack t))
                    (setq prev-quant 'single
                          i (if close (+ close 2) (+ i 2))))))
               (t
                (setq prev-quant nil
                      i (+ i 2)))))))
         ((eq ch ?\[)
          (setq in-char-class t
                char-class-start (1+ i)
                prev-quant nil
                i (1+ i)))
         ((memq ch '(?* ?+))
          (if prev-quant
              (setq reason "stacked quantifiers are not allowed")
            (when group-stack
              (setcar group-stack t))
            (setq prev-quant 'single
                  i (1+ i))))
         ((eq ch ??)
          (cond
           ((eq prev-quant 'single)
            (setq prev-quant 'lazy
                  i (1+ i)))
           ((eq prev-quant 'lazy)
            (setq reason "stacked quantifiers are not allowed"))
           (t
            (when group-stack
              (setcar group-stack t))
            (setq prev-quant 'single
                  i (1+ i)))))
         (t
          (setq prev-quant nil
                i (1+ i))))))
    reason))

(defun bluesky-filter--validate-regex (key value)
  "Validate that VALUE is a non-empty safe Emacs regexp for KEY."
  (unless (bluesky-filter--non-empty-string-p value)
    (user-error "Pre-filter %s must be a non-empty regexp string" key))
  (when (> (length value) bluesky-filter--max-regex-length)
    (user-error "Pre-filter %s regexp exceeds %d characters"
                key bluesky-filter--max-regex-length))
  (when-let* ((unsafe-reason (bluesky-filter--regex-unsafe-p value)))
    (user-error "Unsafe %s regexp %S: %s" key value unsafe-reason))
  (condition-case err
      (string-match-p value "")
    (invalid-regexp
     (user-error "Invalid %s regexp %S: %s"
                 key value (error-message-string err))))
  value)

(defun bluesky-filter--validate-non-neg-int (key value)
  "Validate that VALUE is a non-negative integer for KEY."
  (unless (and (integerp value) (>= value 0))
    (user-error "Pre-filter %s must be a non-negative integer, got %S"
                key value))
  value)

(defun bluesky-filter--validate-confidence (key value context)
  "Validate that VALUE is a confidence number in [0, 1] for KEY in CONTEXT."
  (unless (and (bluesky-filter--finite-number-p value) (<= 0.0 value 1.0))
    (user-error "%s %s must be a number between 0 and 1, got %S"
                context key value))
  (float value))

(defun bluesky-filter--validate-source (source)
  "Validate and normalize optional SOURCE plist."
  (when source
    (unless (bluesky-filter--plist-p source)
      (user-error "Filter :source must be a plist, got %S" source))
    (let ((type (plist-get source :type)))
      (pcase type
        ('timeline
         (bluesky-filter--check-plist-keys source '(:type) "timeline source")
         (list :type 'timeline))
        ('feed
         (bluesky-filter--check-plist-keys source '(:type :uri :title) "feed source")
         (let ((uri (plist-get source :uri))
               (title (plist-get source :title)))
           (unless (and (bluesky-filter--non-empty-string-p uri)
                        (string-prefix-p "at://" uri))
             (user-error "Feed source :uri must be a non-empty \"at://\" AT URI"))
           (when (and title (not (stringp title)))
             (user-error "Feed source :title must be a string"))
           (append (list :type 'feed :uri uri)
                   (when title (list :title title)))))
        ('search
         (bluesky-filter--check-plist-keys
          source '(:type :query :tags :title) "search source")
         (let ((query (plist-get source :query))
               (tags (plist-get source :tags))
               (title (plist-get source :title)))
           (unless (bluesky-filter--non-empty-string-p query)
             (user-error "Search source :query must be a non-empty string"))
           (when tags
             (unless (or (vectorp tags) (listp tags))
               (user-error "Search source :tags must be a vector or list of strings"))
             (dolist (tag (append tags nil))
               (unless (bluesky-filter--non-empty-string-p tag)
                 (user-error "Search source :tags elements must be non-empty strings")))
             (setq tags (vconcat tags)))
           (when (and title (not (stringp title)))
             (user-error "Search source :title must be a string"))
           (append (list :type 'search :query query)
                   (when tags (list :tags tags))
                   (when title (list :title title)))))
        ('author
         (bluesky-filter--check-plist-keys source '(:type :actor) "author source")
         (let ((actor (plist-get source :actor)))
           (unless (bluesky-filter--non-empty-string-p actor)
             (user-error "Author source :actor must be a non-empty string"))
           (list :type 'author :actor actor)))
        (_
         (user-error "Unsupported filter :source type: %S" type))))))

(defun bluesky-filter--validate-pre-filters (pre-filters)
  "Validate and normalize optional PRE-FILTERS plist."
  (when pre-filters
    (unless (bluesky-filter--plist-p pre-filters)
      (user-error "Filter :pre-filters must be a plist, got %S" pre-filters))
    (bluesky-filter--check-plist-keys
     pre-filters
     '(:exclude-replies :exclude-reposts :require-link
                        :min-likes :min-text-length
                        :include-regex :exclude-regex)
     "pre-filter")
    (let ((exclude-replies (and (plist-get pre-filters :exclude-replies) t))
          (exclude-reposts (and (plist-get pre-filters :exclude-reposts) t))
          (require-link (and (plist-get pre-filters :require-link) t))
          (min-likes (plist-get pre-filters :min-likes))
          (min-text-length (plist-get pre-filters :min-text-length))
          (include-regex (plist-get pre-filters :include-regex))
          (exclude-regex (plist-get pre-filters :exclude-regex))
          result)
      (when exclude-replies
        (setq result (plist-put result :exclude-replies t)))
      (when exclude-reposts
        (setq result (plist-put result :exclude-reposts t)))
      (when require-link
        (setq result (plist-put result :require-link t)))
      (when (plist-member pre-filters :min-likes)
        (when min-likes
          (setq result
                (plist-put result :min-likes
                           (bluesky-filter--validate-non-neg-int
                            :min-likes min-likes)))))
      (when (plist-member pre-filters :min-text-length)
        (when min-text-length
          (setq result
                (plist-put result :min-text-length
                           (bluesky-filter--validate-non-neg-int
                            :min-text-length min-text-length)))))
      (when include-regex
        (setq result
              (plist-put result :include-regex
                         (bluesky-filter--validate-regex
                          :include-regex include-regex))))
      (when exclude-regex
        (setq result
              (plist-put result :exclude-regex
                         (bluesky-filter--validate-regex
                          :exclude-regex exclude-regex))))
      result)))

(defun bluesky-filter--validate-question (question)
  "Validate and normalize a single QUESTION plist."
  (unless (bluesky-filter--plist-p question)
    (user-error "Filter question must be a plist, got %S" question))
  (let ((name (plist-get question :name))
        (type (plist-get question :type))
        (instructions (plist-get question :instructions)))
    (unless (and (symbolp name) name (not (keywordp name)))
      (user-error "Question :name must be a non-keyword symbol, got %S" name))
    (unless (bluesky-filter--non-empty-string-p instructions)
      (user-error "Question %S :instructions must be a non-empty string" name))
    (pcase type
      ('bool
       (bluesky-filter--check-plist-keys
        question
        '(:name :type :instructions :true-description :false-description
                :min-confidence :max-confidence)
        (format "bool question %S" name))
       (let* ((true-desc (or (plist-get question :true-description) "Yes"))
              (false-desc (or (plist-get question :false-description) "No"))
              (has-min (plist-member question :min-confidence))
              (has-max (plist-member question :max-confidence))
              (raw-min (plist-get question :min-confidence))
              (raw-max (plist-get question :max-confidence))
              (min-conf (when (and has-min raw-min)
                          (bluesky-filter--validate-confidence
                           :min-confidence raw-min
                           (format "Question %S" name))))
              (max-conf (when (and has-max raw-max)
                          (bluesky-filter--validate-confidence
                           :max-confidence raw-max
                           (format "Question %S" name)))))
         (unless (bluesky-filter--non-empty-string-p true-desc)
           (user-error "Question %S :true-description must be a non-empty string" name))
         (unless (bluesky-filter--non-empty-string-p false-desc)
           (user-error "Question %S :false-description must be a non-empty string" name))
         (when (and (null min-conf) (null max-conf))
           (setq min-conf 0.7))
         (when (and min-conf max-conf (> min-conf max-conf))
           (user-error "Question %S :min-confidence (%.2f) exceeds :max-confidence (%.2f)"
                       name min-conf max-conf))
         (append (list :name name
                       :type 'bool
                       :instructions instructions
                       :true-description true-desc
                       :false-description false-desc)
                 (when min-conf (list :min-confidence min-conf))
                 (when max-conf (list :max-confidence max-conf)))))
      ('score
       (bluesky-filter--check-plist-keys
        question
        '(:name :type :instructions :scale :min-score :max-score :min-confidence)
        (format "score question %S" name))
       (let ((scale (plist-get question :scale))
             (min-score (plist-get question :min-score))
             (max-score (plist-get question :max-score))
             (min-conf (plist-get question :min-confidence)))
         (unless (and (listp scale) (>= (length scale) 2)
                      (cl-every #'bluesky-filter--non-empty-string-p scale))
           (user-error "Question %S :scale must be a list of at least 2 non-empty strings"
                       name))
         (let ((max-index (float (1- (length scale)))))
           (when min-score
             (unless (and (numberp min-score) (<= 0.0 min-score max-index))
               (user-error "Question %S :min-score must be between 0 and %g, got %S"
                           name max-index min-score))
             (setq min-score (float min-score)))
           (when max-score
             (unless (and (numberp max-score) (<= 0.0 max-score max-index))
               (user-error "Question %S :max-score must be between 0 and %g, got %S"
                           name max-index max-score))
             (setq max-score (float max-score)))
           (when (and min-score max-score (> min-score max-score))
             (user-error "Question %S :min-score (%g) exceeds :max-score (%g)"
                         name min-score max-score)))
         (when min-conf
           (setq min-conf (bluesky-filter--validate-confidence
                           :min-confidence min-conf
                           (format "Question %S" name))))
         (append (list :name name
                       :type 'score
                       :instructions instructions
                       :scale (copy-sequence scale))
                 (when min-score (list :min-score min-score))
                 (when max-score (list :max-score max-score))
                 (when min-conf (list :min-confidence min-conf)))))
      ('choice
       (bluesky-filter--check-plist-keys
        question
        '(:name :type :instructions :choices :allow-choices :reject-choices
                :min-confidence)
        (format "choice question %S" name))
       (let ((choices (plist-get question :choices))
             (allow (plist-get question :allow-choices))
             (reject (plist-get question :reject-choices))
             (min-conf (plist-get question :min-confidence))
             choice-syms)
         (unless (and (listp choices) (consp choices))
           (user-error "Question %S :choices must be a non-empty alist" name))
         (dolist (entry choices)
           (unless (and (consp entry)
                        (symbolp (car entry))
                        (car entry)
                        (not (keywordp (car entry)))
                        (bluesky-filter--non-empty-string-p (cdr entry)))
             (user-error "Question %S choice entry must be (SYMBOL . DESCRIPTION), got %S"
                         name entry))
           (when (memq (car entry) choice-syms)
             (user-error "Question %S has duplicate choice symbol %S"
                         name (car entry)))
           (push (car entry) choice-syms))
         (setq choice-syms (nreverse choice-syms))
         (when allow
           (unless (listp allow)
             (user-error "Question %S :allow-choices must be a list of symbols" name))
           (dolist (sym allow)
             (unless (memq sym choice-syms)
               (user-error "Question %S :allow-choices references unknown choice %S"
                           name sym))))
         (when reject
           (unless (listp reject)
             (user-error "Question %S :reject-choices must be a list of symbols" name))
           (dolist (sym reject)
             (unless (memq sym choice-syms)
               (user-error "Question %S :reject-choices references unknown choice %S"
                           name sym))
             (when (memq sym allow)
               (user-error "Question %S choice %S cannot be in both :allow-choices and :reject-choices"
                           name sym))))
         (when min-conf
           (setq min-conf (bluesky-filter--validate-confidence
                           :min-confidence min-conf
                           (format "Question %S" name))))
         (append (list :name name
                       :type 'choice
                       :instructions instructions
                       :choices (mapcar (lambda (c) (cons (car c) (cdr c))) choices))
                 (when allow (list :allow-choices (copy-sequence allow)))
                 (when reject (list :reject-choices (copy-sequence reject)))
                 (when min-conf (list :min-confidence min-conf)))))
      (_
       (user-error "Question %S has unsupported :type %S" name type)))))

(defun bluesky-filter-validate-spec (spec)
  "Validate declarative filter SPEC and return a normalized copy.
Signals a `user-error' if SPEC violates the schema."
  (unless (and spec (bluesky-filter--plist-p spec))
    (user-error "Filter spec must be a non-empty plist"))
  (bluesky-filter--check-plist-keys
   spec '(:description :source :pre-filters :questions :combinator) "filter spec")
  (let* ((description (plist-get spec :description))
         (source (bluesky-filter--validate-source (plist-get spec :source)))
         (pre-filters (bluesky-filter--validate-pre-filters
                       (plist-get spec :pre-filters)))
         (raw-questions (plist-get spec :questions))
         (combinator (or (plist-get spec :combinator) 'all))
         seen-names
         questions)
    (when (and description (not (stringp description)))
      (user-error "Filter :description must be a string"))
    (unless (listp raw-questions)
      (user-error "Filter :questions must be a list"))
    (dolist (q raw-questions)
      (let* ((norm (bluesky-filter--validate-question q))
             (qname (plist-get norm :name)))
        (when (memq qname seen-names)
          (user-error "Duplicate question :name %S" qname))
        (push qname seen-names)
        (push norm questions)))
    (setq questions (nreverse questions))
    (unless (memq combinator '(all any))
      (user-error "Filter :combinator must be `all' or `any', got %S" combinator))
    (append (when description (list :description description))
            (when source (list :source source))
            (when pre-filters (list :pre-filters pre-filters))
            (when questions (list :questions questions))
            (list :combinator combinator))))

(defun bluesky-filter--rule-signature-normalized (norm-spec)
  "Return a SHA-1 signature string for already-validated NORM-SPEC."
  (let* ((canonical (list :pre-filters (plist-get norm-spec :pre-filters)
                          :questions (plist-get norm-spec :questions)
                          :combinator (plist-get norm-spec :combinator)))
         (print-length nil)
         (print-level nil)
         (print-circle nil))
    (secure-hash 'sha1 (prin1-to-string canonical))))

(defun bluesky-filter-rule-signature (spec)
  "Return a SHA-1 signature string for the filtering rules in SPEC.
The signature is invariant to `:description' and `:source' and changes
whenever `:pre-filters', `:questions', or `:combinator' changes."
  (bluesky-filter--rule-signature-normalized
   (bluesky-filter-validate-spec spec)))

;;;; Post Serialization & Pre-filters

(defun bluesky-filter--post-effective-embed (post)
  "Return the effective embed plist for POST."
  (or (bluesky-model-post-view-embed post)
      (plist-get (plist-get post :record) :embed)))

(defun bluesky-filter--post-external-embed (post)
  "Return the external embed object from POST, if present."
  (when-let* ((embed (bluesky-filter--post-effective-embed post)))
    (or (plist-get embed :external)
        (plist-get (plist-get embed :media) :external))))

(defun bluesky-filter--post-images (post)
  "Return a list of image embed objects from POST."
  (when-let* ((embed (bluesky-filter--post-effective-embed post)))
    (append (plist-get embed :images)
            (plist-get (plist-get embed :media) :images)
            nil)))

(defun bluesky-filter--sanitize-single-line (text)
  "Sanitize TEXT for a single-line field by collapsing CR/LF/control chars."
  (string-trim
   (replace-regexp-in-string
    "[\0-\x1f\x7f\n\r]+" " " (or text ""))))

(defun bluesky-filter--format-multiline-field (label text)
  "Format LABEL and possibly multi-line TEXT with safe indentation."
  (let* ((normalized (replace-regexp-in-string
                      "\r\n\\|\r" "\n" (or text "")))
         (cleaned (string-trim
                   (replace-regexp-in-string
                    "[\0-\x08\x0b\x0c\x0e-\x1f\x7f]" "" normalized))))
    (if (string-match-p "\n" cleaned)
        (format "%s:\n  %s"
                label
                (replace-regexp-in-string "\n" "\n  " cleaned))
      (format "%s: %s" label cleaned))))

(defun bluesky-filter--format-author (author)
  "Return a concise sanitized author label from AUTHOR plist."
  (let ((display (bluesky-filter--sanitize-single-line
                  (plist-get author :displayName)))
        (handle (bluesky-filter--sanitize-single-line
                 (plist-get author :handle))))
    (cond
     ((and (not (string-empty-p display))
           (not (string-empty-p handle)))
      (format "%s (@%s)" display handle))
     ((not (string-empty-p handle))
      (format "@%s" handle))
     ((not (string-empty-p display))
      display)
     (t "unknown"))))

(defconst bluesky-filter--max-post-state-length 4000
  "Maximum length in characters of `bluesky-filter-post-state' output.")

(defconst bluesky-filter--max-pre-filter-content-length 8000
  "Maximum length in characters matched by pre-filter regexps.")

(defun bluesky-filter--post-content-text (post)
  "Extract raw content text from POST without synthetic labels."
  (let* ((record (plist-get post :record))
         (author (plist-get post :author))
         (display (bluesky-filter--sanitize-single-line
                   (plist-get author :displayName)))
         (handle (bluesky-filter--sanitize-single-line
                  (plist-get author :handle)))
         (text (string-trim (or (plist-get record :text) "")))
         (external (bluesky-filter--post-external-embed post))
         (images (bluesky-filter--post-images post))
         (quotes (bluesky-model-post-quote-posts post))
         parts)
    (unless (string-empty-p display)
      (push display parts))
    (unless (string-empty-p handle)
      (push handle parts))
    (unless (string-empty-p text)
      (push text parts))
    (when external
      (dolist (key '(:title :description :uri))
        (let ((val (string-trim (or (plist-get external key) ""))))
          (unless (string-empty-p val)
            (push val parts)))))
    (dolist (image images)
      (let ((alt (string-trim (or (plist-get image :alt) ""))))
        (unless (string-empty-p alt)
          (push alt parts))))
    (dolist (qp quotes)
      (let* ((qrecord (or (plist-get qp :record) (plist-get qp :value)))
             (qtext (string-trim (or (plist-get qrecord :text) ""))))
        (unless (string-empty-p qtext)
          (push qtext parts))))
    (string-join (nreverse parts) "\n")))

(defun bluesky-filter-post-state (post)
  "Serialize hydrated Bluesky POST view into plain text for LLM evaluation."
  (let* ((record (plist-get post :record))
         (author-label (bluesky-filter--format-author (plist-get post :author)))
         (text (string-trim (or (plist-get record :text) "")))
         (external (bluesky-filter--post-external-embed post))
         (images (bluesky-filter--post-images post))
         (quotes (bluesky-model-post-quote-posts post))
         (likes (or (plist-get post :likeCount) 0))
         (reposts (or (plist-get post :repostCount) 0))
         (replies (or (plist-get post :replyCount) 0))
         (is-reply (if (plist-get record :reply) "yes" "no"))
         (is-repost (if (plist-get post :bluesky-filter-repost) "yes" "no"))
         parts)
    (push (format "Author: %s" author-label) parts)
    (unless (string-empty-p text)
      (push (bluesky-filter--format-multiline-field "Text" text) parts))
    (when external
      (let ((title (bluesky-filter--sanitize-single-line
                    (plist-get external :title)))
            (desc (bluesky-filter--sanitize-single-line
                   (plist-get external :description)))
            (uri (bluesky-filter--sanitize-single-line
                  (plist-get external :uri))))
        (when (or (not (string-empty-p title))
                  (not (string-empty-p uri)))
          (push (format "Link: %s%s"
                        title
                        (if (string-empty-p uri)
                            ""
                          (if (string-empty-p title)
                              uri
                            (format " (%s)" uri))))
                parts))
        (unless (string-empty-p desc)
          (push (format "Link description: %s" desc) parts))))
    (dolist (image images)
      (let ((alt (bluesky-filter--sanitize-single-line
                  (plist-get image :alt))))
        (unless (string-empty-p alt)
          (push (format "Image alt: %s" alt) parts))))
    (dolist (qp quotes)
      (let* ((qauthor (bluesky-filter--format-author (plist-get qp :author)))
             (qrecord (or (plist-get qp :record) (plist-get qp :value)))
             (qtext (string-trim (or (plist-get qrecord :text) ""))))
        (push (bluesky-filter--format-multiline-field
               (format "Quoted (%s)" qauthor) qtext)
              parts)))
    (push (format "Metadata: likes=%d, reposts=%d, replies=%d, reply=%s, repost=%s"
                  likes reposts replies is-reply is-repost)
          parts)
    (let ((serialized (string-join (nreverse parts) "\n")))
      (if (> (length serialized) bluesky-filter--max-post-state-length)
          (concat (substring serialized
                             0 (- bluesky-filter--max-post-state-length 3))
                  "...")
        serialized))))

(defun bluesky-filter--post-has-link-p (post)
  "Return non-nil when POST contains an external embed, link facet, or URL."
  (let ((record (plist-get post :record)))
    (or (bluesky-filter--post-external-embed post)
        (cl-some (lambda (facet)
                   (cl-some (lambda (feature)
                              (equal (plist-get feature :$type)
                                     "app.bsky.richtext.facet#link"))
                            (append (plist-get facet :features) nil)))
                 (append (plist-get record :facets) nil))
        (let ((text (or (plist-get record :text) ""))
              (case-fold-search t))
          (string-match-p "https?://" text)))))

(defun bluesky-filter--safe-regex-match-p (regexp text)
  "Match REGEXP case-insensitively against TEXT.
Returns t on match, nil on no match, or an error string on failure."
  (condition-case err
      (let ((case-fold-search t))
        (and (string-match-p regexp text) t))
    (error (error-message-string err))))

(defun bluesky-filter-check-pre-filters (pre-filters post)
  "Check PRE-FILTERS against POST.
Returns nil if POST passes all pre-filters, or a rejection reason string."
  (when pre-filters
    (let* ((record (plist-get post :record))
           (text (string-trim (or (plist-get record :text) "")))
           (likes (or (plist-get post :likeCount) 0))
           (min-likes (plist-get pre-filters :min-likes))
           (min-len (plist-get pre-filters :min-text-length))
           (include-rx (plist-get pre-filters :include-regex))
           (exclude-rx (plist-get pre-filters :exclude-regex))
           (content (when (or include-rx exclude-rx)
                      (let ((raw (bluesky-filter--post-content-text post)))
                        (if (> (length raw)
                               bluesky-filter--max-pre-filter-content-length)
                            (substring
                             raw 0 bluesky-filter--max-pre-filter-content-length)
                          raw))))
           (inc-match (when include-rx
                        (bluesky-filter--safe-regex-match-p
                         include-rx content)))
           (exc-match (when exclude-rx
                        (bluesky-filter--safe-regex-match-p
                         exclude-rx content))))
      (cond
       ((and (plist-get pre-filters :exclude-replies)
             (plist-get record :reply))
        "reply excluded")
       ((and (plist-get pre-filters :exclude-reposts)
             (plist-get post :bluesky-filter-repost))
        "repost excluded")
       ((and (plist-get pre-filters :require-link)
             (not (bluesky-filter--post-has-link-p post)))
        "no link")
       ((and min-likes (< likes min-likes))
        (format "likes=%d (< %d)" likes min-likes))
       ((and min-len (< (length text) min-len))
        (format "text length=%d (< %d)" (length text) min-len))
       ((stringp inc-match)
        (format "include-regex error: %s" inc-match))
       ((and include-rx (not inc-match))
        (format "did not match include-regex %S" include-rx))
       ((stringp exc-match)
        (format "exclude-regex error: %s" exc-match))
       ((eq exc-match t)
        (format "matched exclude-regex %S" exclude-rx))))))

;;;; LLM Decision Conversion & Evaluation

(defun bluesky-filter--build-llm-questions (questions)
  "Convert declarative QUESTIONS plists to `llm-question' structs."
  (mapcar
   (lambda (q)
     (let ((name (plist-get q :name))
           (instructions (plist-get q :instructions)))
       (pcase (plist-get q :type)
         ('bool
          (make-llm-question-bool
           :name name
           :instructions instructions
           :true-description (or (plist-get q :true-description) "Yes")
           :false-description (or (plist-get q :false-description) "No")))
         ('score
          (make-llm-question-score
           :name name
           :instructions instructions
           :scale (plist-get q :scale)))
         ('choice
          (make-llm-question-choice
           :name name
           :instructions instructions
           :choices (plist-get q :choices)))
         (other
          (user-error "Unsupported question type: %S" other)))))
   questions))

(defun bluesky-filter--format-number (num)
  "Format numeric score NUM concisely without trailing zeros."
  (let ((str (format "%.2f" (float num))))
    (replace-regexp-in-string "\\.?0+\\'" "" str)))

(defun bluesky-filter--evaluate-one-question (q decision)
  "Evaluate declarative question Q against DECISION struct.
Returns a plist (:passed BOOL :reason REASON :summary STR :score VAL)."
  (let ((name (plist-get q :name))
        (type (plist-get q :type)))
    (if (null decision)
        (list :passed nil
              :reason (format "%s: missing decision" name)
              :summary (format "%s=missing" name)
              :score nil)
      (pcase type
        ('bool
         (if (not (llm-decision-bool-p decision))
             (list :passed nil
                   :reason (format "%s: invalid decision type" name)
                   :summary (format "%s=invalid" name)
                   :score nil)
           (let ((raw-conf (llm-decision-bool-confidence decision)))
             (if (not (and (bluesky-filter--finite-number-p raw-conf)
                           (<= 0.0 raw-conf 1.0)))
                 (list :passed nil
                       :reason (format "%s: invalid confidence %S" name raw-conf)
                       :summary (format "%s=invalid" name)
                       :score nil)
               (let* ((conf (float raw-conf))
                      (min-c (plist-get q :min-confidence))
                      (max-c (plist-get q :max-confidence))
                      (_ (when (and (null min-c) (null max-c))
                           (setq min-c 0.7)))
                      (reason (cond
                               ((and min-c (< conf min-c))
                                (format "%s=%.2f (< %.2f)" name conf min-c))
                               ((and max-c (> conf max-c))
                                (format "%s=%.2f (> %.2f)" name conf max-c)))))
                 (list :passed (null reason)
                       :reason reason
                       :summary (format "%s=%.2f" name conf)
                       :score conf))))))
        ('score
         (if (not (llm-decision-score-p decision))
             (list :passed nil
                   :reason (format "%s: invalid decision type" name)
                   :summary (format "%s=invalid" name)
                   :score nil)
           (let ((raw-score (llm-decision-score-score decision))
                 (raw-conf (llm-decision-score-confidence decision))
                 (max-index (1- (length (plist-get q :scale)))))
             (cond
              ((not (and (bluesky-filter--finite-number-p raw-conf)
                         (<= 0.0 raw-conf 1.0)))
               (list :passed nil
                     :reason (format "%s: invalid confidence %S" name raw-conf)
                     :summary (format "%s=invalid" name)
                     :score nil))
              ((not (and (bluesky-filter--finite-number-p raw-score)
                         (<= 0.0 raw-score max-index)))
               (list :passed nil
                     :reason (format "%s: invalid score %S" name raw-score)
                     :summary (format "%s=invalid" name)
                     :score nil))
              (t
               (let* ((score (float raw-score))
                      (conf (float raw-conf))
                      (min-s (plist-get q :min-score))
                      (max-s (plist-get q :max-score))
                      (min-c (plist-get q :min-confidence))
                      (score-str (bluesky-filter--format-number score))
                      (reason (cond
                               ((and min-c (< conf min-c))
                                (format "%s confidence=%.2f (< %.2f)"
                                        name conf min-c))
                               ((and min-s (< score min-s))
                                (format "%s=%s/%d (< %s)"
                                        name score-str max-index
                                        (bluesky-filter--format-number min-s)))
                               ((and max-s (> score max-s))
                                (format "%s=%s/%d (> %s)"
                                        name score-str max-index
                                        (bluesky-filter--format-number max-s))))))
                 (list :passed (null reason)
                       :reason reason
                       :summary (format "%s=%s/%d" name score-str max-index)
                       :score score)))))))
        ('choice
         (if (not (llm-decision-choice-p decision))
             (list :passed nil
                   :reason (format "%s: invalid decision type" name)
                   :summary (format "%s=invalid" name)
                   :score nil)
           (let ((choice (llm-decision-choice-choice decision))
                 (raw-conf (llm-decision-choice-confidence decision))
                 (valid-choice-keys (mapcar #'car (plist-get q :choices))))
             (cond
              ((not (and (bluesky-filter--finite-number-p raw-conf)
                         (<= 0.0 raw-conf 1.0)))
               (list :passed nil
                     :reason (format "%s: invalid confidence %S" name raw-conf)
                     :summary (format "%s=invalid" name)
                     :score nil))
              ((not (and (symbolp choice) choice (memq choice valid-choice-keys)))
               (list :passed nil
                     :reason (format "%s: unknown choice %S" name choice)
                     :summary (format "%s=invalid" name)
                     :score nil))
              (t
               (let* ((conf (float raw-conf))
                      (allow (plist-get q :allow-choices))
                      (reject (plist-get q :reject-choices))
                      (min-c (plist-get q :min-confidence))
                      (reason (cond
                               ((and min-c (< conf min-c))
                                (format "%s=%s conf=%.2f (< %.2f)"
                                        name choice conf min-c))
                               ((and allow (not (memq choice allow)))
                                (format "%s=%s (not in %s)"
                                        name choice
                                        (mapconcat #'symbol-name allow "/")))
                               ((and reject (memq choice reject))
                                (format "%s=%s (rejected)" name choice)))))
                 (list :passed (null reason)
                       :reason reason
                       :summary (format "%s=%s (%.2f)" name choice conf)
                       :score choice)))))))
        (_
         (list :passed nil
               :reason (format "%s: unsupported question type %S" name type)
               :summary (format "%s=error" name)
               :score nil))))))

(defun bluesky-filter-evaluate-decisions (spec answers)
  "Evaluate `llm-decide-async' ANSWERS alist against filter SPEC.
Returns a verdict plist (:passed BOOL :stage decision :reason REASON
:summary SUMMARY :scores ALIST)."
  (let* ((questions (plist-get spec :questions))
         (combinator (or (plist-get spec :combinator) 'all))
         (any-passed nil)
         (all-passed t)
         fail-reasons
         summary-parts
         scores)
    (dolist (q questions)
      (let* ((name (plist-get q :name))
             (res (bluesky-filter--evaluate-one-question
                   q (alist-get name answers)))
             (q-passed (plist-get res :passed)))
        (if q-passed
            (setq any-passed t)
          (setq all-passed nil)
          (push (plist-get res :reason) fail-reasons))
        (push (plist-get res :summary) summary-parts)
        (push (cons name (plist-get res :score)) scores)))
    (let* ((passed (cond
                    ((null questions) t)
                    ((eq combinator 'any) any-passed)
                    (t all-passed)))
           (reason (unless passed
                     (string-join (nreverse fail-reasons) "; "))))
      (list :passed passed
            :stage 'decision
            :reason reason
            :summary (string-join (nreverse summary-parts) ", ")
            :scores (nreverse scores)))))

;;;; Persistent Verdict Cache

(defconst bluesky-filter--max-cache-file-bytes (* 10 1024 1024)
  "Maximum allowed size in bytes for `bluesky-filter-cache-file'.")

(defvar bluesky-filter--cache nil
  "In-memory hash table of filter verdicts keyed by \"RULE-SIG\\0URI\".")

(defvar bluesky-filter--cache-loaded-file nil
  "File path from which `bluesky-filter--cache' was last loaded.")

(defun bluesky-filter--cache-key (rule-sig uri)
  "Return cache key for RULE-SIG and post URI."
  (format "%s\0%s" rule-sig uri))

(defun bluesky-filter--decode-cache-scores (raw-scores)
  "Validate and decode RAW-SCORES from JSON cache.
Returns (t . ALIST) when valid, or nil when malformed."
  (when (listp raw-scores)
    (let ((valid t)
          decoded)
      (dolist (item raw-scores)
        (when valid
          (if (not (consp item))
              (setq valid nil)
            (let* ((k (car item))
                   (tail (cdr item))
                   (has-pair (and (consp tail) (null (cdr tail))))
                   (has-dotted (not (listp tail)))
                   (v (cond (has-pair (car tail))
                            (has-dotted tail)
                            (t :invalid))))
              (if (or (not (or has-pair has-dotted))
                      (not (or (and (stringp k) (not (string-empty-p k)))
                               (and (symbolp k) k (not (keywordp k)))))
                      (not (or (null v)
                               (bluesky-filter--finite-number-p v)
                               (and (stringp v) (not (string-empty-p v)))
                               (and (symbolp v)
                                    (not (eq v :false))
                                    (not (keywordp v))))))
                  (setq valid nil)
                (push (cons (if (symbolp k) k (intern k))
                            (if (stringp v) (intern v) v))
                      decoded))))))
      (when valid
        (cons t (nreverse decoded))))))

(defun bluesky-filter--decode-cache-entry (raw-entry)
  "Validate and decode RAW-ENTRY plist parsed from JSON cache.
Returns (KEY . ENTRY-PLIST) when valid, or nil if malformed."
  (when (bluesky-filter--plist-p raw-entry)
    (let* ((key (plist-get raw-entry :key))
           (cid (plist-get raw-entry :cid))
           (has-passed (plist-member raw-entry :passed))
           (raw-passed (plist-get raw-entry :passed))
           (stage (plist-get raw-entry :stage))
           (ts (plist-get raw-entry :timestamp))
           (reason (plist-get raw-entry :reason))
           (summary (plist-get raw-entry :summary))
           (decoded-scores (bluesky-filter--decode-cache-scores
                            (plist-get raw-entry :scores))))
      (when (and (stringp key)
                 (not (string-empty-p key))
                 (bluesky-filter--non-empty-string-p cid)
                 has-passed
                 (or (eq raw-passed t) (eq raw-passed :false))
                 (equal stage "decision")
                 (bluesky-filter--finite-number-p ts)
                 (or (null reason) (stringp reason))
                 (or (null summary) (stringp summary))
                 decoded-scores)
        (cons key
              (list :cid cid
                    :passed (eq raw-passed t)
                    :stage 'decision
                    :reason reason
                    :summary summary
                    :scores (cdr decoded-scores)
                    :timestamp (float ts)))))))

(defun bluesky-filter--encode-cache-entry (key val)
  "Convert cache entry KEY and VAL plist into a JSON-serializable plist."
  (let ((scores (plist-get val :scores)))
    (list :key key
          :cid (plist-get val :cid)
          :passed (if (plist-get val :passed) t :false)
          :stage "decision"
          :reason (or (plist-get val :reason) :null)
          :summary (or (plist-get val :summary) :null)
          :scores (vconcat
                   (mapcar (lambda (pair)
                             (let ((k (car pair))
                                   (v (cdr pair)))
                               (vector (if (symbolp k) (symbol-name k) k)
                                       (cond
                                        ((null v) :null)
                                        ((symbolp v) (symbol-name v))
                                        ((bluesky-filter--finite-number-p v) v)
                                        (t :null)))))
                           scores))
          :timestamp (float (or (plist-get val :timestamp) 0.0)))))

(defun bluesky-filter--ensure-cache ()
  "Ensure `bluesky-filter--cache' is initialized and loaded if configured."
  (unless (hash-table-p bluesky-filter--cache)
    (setq bluesky-filter--cache (make-hash-table :test #'equal)
          bluesky-filter--cache-loaded-file nil))
  (when (not (equal bluesky-filter--cache-loaded-file bluesky-filter-cache-file))
    (clrhash bluesky-filter--cache)
    (setq bluesky-filter--cache-loaded-file bluesky-filter-cache-file)
    (when (and bluesky-filter-cache-file
               (file-regular-p bluesky-filter-cache-file)
               (file-readable-p bluesky-filter-cache-file))
      (let ((size (file-attribute-size
                   (file-attributes bluesky-filter-cache-file))))
        (if (and size (> size bluesky-filter--max-cache-file-bytes))
            (display-warning
             'bluesky-filter
             (format "Ignoring oversized filter cache %s (%d bytes)"
                     bluesky-filter-cache-file size)
             :warning)
          (condition-case err
              (let ((coding-system-for-read 'utf-8-unix))
                (with-temp-buffer
                  (insert-file-contents bluesky-filter-cache-file)
                  (when (> (buffer-size) 0)
                    (let ((data (json-parse-string
                                 (buffer-string)
                                 :object-type 'plist
                                 :array-type 'list
                                 :false-object :false
                                 :null-object nil)))
                      (if (or (not (listp data))
                              (and (consp data) (keywordp (car data))))
                          (display-warning
                           'bluesky-filter
                           (format "Ignoring corrupt filter cache %s: expected JSON array"
                                   bluesky-filter-cache-file)
                           :warning)
                        (dolist (raw-entry data)
                          (when-let* ((decoded (bluesky-filter--decode-cache-entry
                                                raw-entry)))
                            (puthash (car decoded) (cdr decoded)
                                     bluesky-filter--cache))))))))
            (error
             (display-warning
              'bluesky-filter
              (format "Ignoring unreadable/corrupt filter cache %s: %s"
                      bluesky-filter-cache-file
                      (error-message-string err))
              :warning)))))))
  bluesky-filter--cache)

(defun bluesky-filter--cache-get (rule-sig post)
  "Return cached decision verdict plist for RULE-SIG and POST when CID matches."
  (let ((uri (plist-get post :uri))
        (cid (plist-get post :cid)))
    (when (and (bluesky-filter--non-empty-string-p uri)
               (bluesky-filter--non-empty-string-p cid))
      (when-let* ((table (bluesky-filter--ensure-cache))
                  (entry (gethash (bluesky-filter--cache-key rule-sig uri) table)))
        (when (and (equal (plist-get entry :cid) cid)
                   (eq (plist-get entry :stage) 'decision))
          (list :passed (plist-get entry :passed)
                :stage 'decision
                :reason (plist-get entry :reason)
                :summary (plist-get entry :summary)
                :scores (plist-get entry :scores)))))))

(defun bluesky-filter--cache-put (rule-sig post verdict)
  "Store decision VERDICT for RULE-SIG and POST in memory.
Only caches `:stage decision' verdicts for posts with non-empty URI and CID."
  (let ((uri (plist-get post :uri))
        (cid (plist-get post :cid)))
    (when (and (eq (plist-get verdict :stage) 'decision)
               (bluesky-filter--non-empty-string-p uri)
               (bluesky-filter--non-empty-string-p cid))
      (let ((table (bluesky-filter--ensure-cache)))
        (puthash (bluesky-filter--cache-key rule-sig uri)
                 (list :cid cid
                       :passed (and (plist-get verdict :passed) t)
                       :stage 'decision
                       :reason (plist-get verdict :reason)
                       :summary (plist-get verdict :summary)
                       :scores (plist-get verdict :scores)
                       :timestamp (float-time))
                 table)))))

(defun bluesky-filter--cache-save ()
  "Prune and atomically persist `bluesky-filter--cache' as JSON to disk."
  (when (and bluesky-filter-cache-file
             (hash-table-p bluesky-filter--cache))
    (let ((max-entries (max 0 (or bluesky-filter-cache-max-entries 5000)))
          entries)
      (maphash (lambda (key val)
                 (when (and (eq (plist-get val :stage) 'decision)
                            (bluesky-filter--non-empty-string-p
                             (plist-get val :cid))
                            (bluesky-filter--finite-number-p
                             (plist-get val :timestamp)))
                   (push (cons key val) entries)))
               bluesky-filter--cache)
      (when (> (length entries) max-entries)
        (setq entries
              (seq-take
               (sort entries
                     (lambda (a b)
                       (> (or (plist-get (cdr a) :timestamp) 0.0)
                          (or (plist-get (cdr b) :timestamp) 0.0))))
               max-entries))
        (clrhash bluesky-filter--cache)
        (dolist (entry entries)
          (puthash (car entry) (cdr entry) bluesky-filter--cache)))
      (let* ((payload (json-serialize
                       (vconcat
                        (mapcar (lambda (entry)
                                  (bluesky-filter--encode-cache-entry
                                   (car entry) (cdr entry)))
                                entries))))
             (target (expand-file-name bluesky-filter-cache-file))
             (dir (file-name-directory target))
             (coding-system-for-write 'utf-8-unix)
             tmp)
        (unless (file-directory-p dir)
          (with-file-modes #o700
            (make-directory dir t)))
        (with-file-modes #o600
          (setq tmp (make-temp-file (expand-file-name ".bluesky-filter-cache-" dir)))
          (unwind-protect
              (progn
                (with-temp-file tmp
                  (insert payload "\n"))
                (set-file-modes tmp #o600)
                (rename-file tmp target t))
            (when (and tmp (file-exists-p tmp))
              (ignore-errors (delete-file tmp)))))))))

;;;###autoload
(defun bluesky-filter-cache-clear ()
  "Clear the in-memory and on-disk Bluesky filter verdict cache."
  (interactive)
  (setq bluesky-filter--cache (make-hash-table :test #'equal)
        bluesky-filter--cache-loaded-file bluesky-filter-cache-file)
  (when (and bluesky-filter-cache-file
             (file-exists-p bluesky-filter-cache-file))
    (delete-file bluesky-filter-cache-file))
  (when (called-interactively-p 'interactive)
    (message "Bluesky filter cache cleared")))

;;;; Concurrency-Bounded Async Evaluator

(defun bluesky-filter--evaluate-posts-normalized
    (norm-spec rule-sig posts &optional provider defer-cache-save)
  "Evaluate POSTS against already-validated NORM-SPEC and RULE-SIG.
PROVIDER overrides the decision provider.  When DEFER-CACHE-SAVE is non-nil,
skip persisting the verdict cache to disk upon completion."
  (let* ((pre-filters (plist-get norm-spec :pre-filters))
         (questions (plist-get norm-spec :questions))
         (post-vec (vconcat posts))
         (count (length post-vec))
         (results (make-vector count nil))
         (first-idx-by-uri (make-hash-table :test #'equal))
         (dup-indices-by-first (make-hash-table :test #'eql))
         (cache-dirty nil)
         pending)
    (dotimes (idx count)
      (let* ((post (aref post-vec idx))
             (uri (plist-get post :uri))
             (valid-uri-p (bluesky-filter--non-empty-string-p uri))
             (first-idx (when valid-uri-p (gethash uri first-idx-by-uri))))
        (if first-idx
            (if-let* ((first-res (aref results first-idx)))
                (aset results idx (cons post (cdr first-res)))
              (push idx (gethash first-idx dup-indices-by-first)))
          (when valid-uri-p
            (puthash uri idx first-idx-by-uri))
          (let ((cached (when questions
                          (bluesky-filter--cache-get rule-sig post))))
            (cond
             (cached
              (aset results idx (cons post cached)))
             ((let ((reason (bluesky-filter-check-pre-filters pre-filters post)))
                (when reason
                  (aset results idx
                        (cons post (list :passed nil
                                         :stage 'pre-filter
                                         :reason reason
                                         :summary reason
                                         :scores nil)))
                  t)))
             ((null questions)
              (aset results idx
                    (cons post (list :passed t
                                     :stage 'pre-filter
                                     :reason nil
                                     :summary "pre-filter pass"
                                     :scores nil))))
             (t
              (push (cons idx post) pending)))))))
    (setq pending (nreverse pending))
    (if (null pending)
        (futur-done (append results nil))
      (let ((resolved-provider
             (bluesky-filter-resolve-decision-provider provider))
            (llm-questions (bluesky-filter--build-llm-questions questions))
            (concurrency (max 1 (or bluesky-filter-max-concurrency 5)))
            (queue pending)
            (total (length pending))
            (in-flight 0)
            (done-count 0)
            (dispatching nil))
        (futur-new
         (lambda (future)
           (cl-labels
               ((finish-item (idx post verdict)
                  (when (eq (plist-get verdict :stage) 'decision)
                    (bluesky-filter--cache-put rule-sig post verdict)
                    (setq cache-dirty t))
                  (aset results idx (cons post verdict))
                  (dolist (dup-idx (gethash idx dup-indices-by-first))
                    (aset results dup-idx
                          (cons (aref post-vec dup-idx) verdict)))
                  (cl-decf in-flight)
                  (cl-incf done-count)
                  (if (= done-count total)
                      (progn
                        (when cache-dirty
                          (cond
                           ((consp defer-cache-save)
                            (setcar defer-cache-save t))
                           ((not defer-cache-save)
                            (bluesky-filter--cache-save))))
                        (futur-deliver-value future (append results nil)))
                    (unless dispatching
                      (dispatch))))
                (dispatch-one (idx post)
                  (let ((settled nil)
                        (state (bluesky-filter-post-state post)))
                    (cl-incf in-flight)
                    (cl-labels
                        ((settle (verdict)
                           (unless settled
                             (setq settled t)
                             (finish-item idx post verdict))))
                      (condition-case err
                          (llm-decide-async
                           resolved-provider
                           llm-questions
                           state
                           (lambda (answers)
                             (settle
                              (condition-case eval-err
                                  (bluesky-filter-evaluate-decisions
                                   norm-spec answers)
                                (error
                                 (list :passed nil
                                       :stage 'error
                                       :reason
                                       (format "Decision error: %s"
                                               (error-message-string eval-err))
                                       :summary "error"
                                       :scores nil)))))
                           (lambda (_err-type msg)
                             (settle
                              (list :passed nil
                                    :stage 'error
                                    :reason (format "Decision error: %s" msg)
                                    :summary "error"
                                    :scores nil))))
                        (error
                         (settle
                          (list :passed nil
                                :stage 'error
                                :reason (format "Decision error: %s"
                                                (error-message-string err))
                                :summary "error"
                                :scores nil)))))))
                (dispatch ()
                  (unwind-protect
                      (progn
                        (setq dispatching t)
                        (while (and queue (< in-flight concurrency))
                          (let ((item (pop queue)))
                            (dispatch-one (car item) (cdr item)))))
                    (setq dispatching nil))))
             (dispatch))
           nil))))))

(defun bluesky-filter-evaluate-posts
    (spec posts &optional provider defer-cache-save)
  "Evaluate POSTS against filter SPEC asynchronously using PROVIDER.
When DEFER-CACHE-SAVE is non-nil, skip persisting the verdict cache to disk.
Returns a `futur' resolving to a list of (POST . VERDICT) pairs in input order."
  (let* ((norm-spec (bluesky-filter-validate-spec spec))
         (rule-sig (bluesky-filter--rule-signature-normalized norm-spec)))
    (bluesky-filter--evaluate-posts-normalized
     norm-spec rule-sig posts provider defer-cache-save)))

;;;; Upstream Source Fetch & Auto-Backfill

(defun bluesky-filter--mark-feed-entry-reposts (response)
  "Return a shallow copy of RESPONSE marking repost entries on their `:post'."
  (let ((entries (append (plist-get response :feed) nil)))
    (plist-put
     (copy-sequence response)
     :feed
     (vconcat
      (mapcar
       (lambda (entry)
         (let* ((reason (plist-get entry :reason))
                (repost-p (equal (plist-get reason :$type)
                                 "app.bsky.feed.defs#reasonRepost"))
                (post (plist-get entry :post)))
           (if post
               (plist-put (copy-sequence entry)
                          :post
                          (plist-put (copy-sequence post)
                                     :bluesky-filter-repost (and repost-p t)))
             entry)))
       entries)))))

(defun bluesky-filter-fetch-source-page (host handle source &optional cursor limit)
  "Fetch one page of hydrated posts from SOURCE at HOST using HANDLE.
CURSOR is the upstream pagination cursor and LIMIT defaults to 50.
Returns a `futur' resolving to (:cursor NEXT-CURSOR :posts POSTS)."
  (let ((limit (or limit 50))
        (type (plist-get source :type)))
    (pcase type
      ('timeline
       (futur-let*
           ((response <- (bluesky-conn-get-timeline host handle cursor limit))
            (resolved-resp <- (bluesky--timeline-response-resolve-reply-context
                               host handle response))
            (marked (bluesky-filter--mark-feed-entry-reposts resolved-resp))
            (posts (bluesky--timeline-response-posts marked))
            (hydrated <- (bluesky--posts-resolve-unhydrated-embeds
                          host handle posts)))
         (list :cursor (plist-get resolved-resp :cursor)
               :posts hydrated)))
      ('feed
       (futur-let*
           ((response <- (bluesky-conn-get-feed
                          host handle (plist-get source :uri) cursor limit))
            (marked (bluesky-filter--mark-feed-entry-reposts response))
            (posts (bluesky--feed-response-posts marked))
            (hydrated <- (bluesky--posts-resolve-unhydrated-embeds
                          host handle posts)))
         (list :cursor (plist-get response :cursor)
               :posts hydrated)))
      ('author
       (futur-let*
           ((response <- (bluesky-conn-get-author-feed
                          host handle (plist-get source :actor) cursor limit))
            (marked (bluesky-filter--mark-feed-entry-reposts response))
            (posts (bluesky--feed-response-posts marked))
            (hydrated <- (bluesky--posts-resolve-unhydrated-embeds
                          host handle posts)))
         (list :cursor (plist-get response :cursor)
               :posts hydrated)))
      ('search
       (let* ((raw-tags (plist-get source :tags))
              (tags (when raw-tags (vconcat raw-tags))))
         (futur-let*
             ((response <- (bluesky-conn-search-posts
                            host handle (plist-get source :query)
                            cursor limit "latest" tags))
              (posts (append (plist-get response :posts) nil))
              (hydrated <- (bluesky--posts-resolve-unhydrated-embeds
                            host handle posts)))
           (list :cursor (plist-get response :cursor)
                 :posts hydrated))))
      (_
       (futur-failed
        (list 'user-error
              (format "Unsupported filter source type: %S" type)))))))

(defun bluesky-filter-fetch-filtered-page
    (host handle source spec &optional cursor provider seen-uris)
  "Fetch and evaluate upstream pages from SOURCE until enough posts pass SPEC.
HOST and HANDLE identify the Bluesky account.  CURSOR starts pagination when
non-nil.  PROVIDER overrides the decision provider.  SEEN-URIS is an optional
list or hash table of post URIs already loaded by the caller.
Returns a `futur' resolving to
\(:cursor NEXT-CURSOR :evaluated PAIRS :pages-scanned COUNT)."
  (let* ((norm-spec (bluesky-filter-validate-spec spec))
         (rule-sig (bluesky-filter--rule-signature-normalized norm-spec))
         (target-size (max 1 (or bluesky-filter-target-page-size 15)))
         (max-pages (max 1 (or bluesky-filter-max-pages 5)))
         (seen (make-hash-table :test #'equal))
         (seen-cursors (make-hash-table :test #'equal))
         (cache-dirty-cell (list nil))
         (pages-scanned 0)
         (passed-count 0)
         accumulated)
    (cond
     ((hash-table-p seen-uris)
      (maphash (lambda (uri _) (when uri (puthash uri t seen))) seen-uris))
     ((sequencep seen-uris)
      (seq-do (lambda (uri) (when uri (puthash uri t seen))) seen-uris)))
    (when (and (stringp cursor) (not (string-empty-p cursor)))
      (puthash cursor t seen-cursors))
    (cl-labels
        ((step (cur-cursor)
           (futur-bind
            (bluesky-filter-fetch-source-page host handle source cur-cursor 50)
            (lambda (page)
              (cl-incf pages-scanned)
              (let ((next-cursor (plist-get page :cursor))
                    unique-posts)
                (dolist (post (plist-get page :posts))
                  (let ((uri (plist-get post :uri)))
                    (unless (and uri (gethash uri seen))
                      (when uri
                        (puthash uri t seen))
                      (push post unique-posts))))
                (setq unique-posts (nreverse unique-posts))
                (futur-bind
                 (bluesky-filter--evaluate-posts-normalized
                  norm-spec rule-sig unique-posts provider cache-dirty-cell)
                 (lambda (pairs)
                   (dolist (pair pairs)
                     (push pair accumulated)
                     (when (plist-get (cdr pair) :passed)
                       (cl-incf passed-count)))
                   (let* ((bad-cursor-p
                           (or (null next-cursor)
                               (not (stringp next-cursor))
                               (string-empty-p next-cursor)
                               (gethash next-cursor seen-cursors)))
                          (done-p
                           (or bad-cursor-p
                               (>= passed-count target-size)
                               (>= pages-scanned max-pages))))
                     (unless bad-cursor-p
                       (puthash next-cursor t seen-cursors))
                     (if done-p
                         (progn
                           (when (car cache-dirty-cell)
                             (bluesky-filter--cache-save))
                           (futur-done
                            (list :cursor (if bad-cursor-p nil next-cursor)
                                  :evaluated (nreverse accumulated)
                                  :pages-scanned pages-scanned)))
                       (step next-cursor))))))))))
      (step cursor))))

;;;; Filtered Feed UI & Commands

(defvar bluesky-filter-mode-map
  (make-sparse-keymap)
  "Keymap for `bluesky-filter-mode'.")

(define-minor-mode bluesky-filter-mode
  "Minor mode for filtered Bluesky feed buffers."
  :lighter " Filter"
  :keymap bluesky-filter-mode-map)

(define-key bluesky-filter-mode-map (kbd "F") #'bluesky-filter-toggle-rejected)

(defvar-local bluesky-filter--request-seq 0
  "Monotonic request counter used to ignore stale async feed responses.")

(defun bluesky-filter--future-set-state (future state-key value-fn error-key)
  "Set VUI STATE-KEY from FUTURE using VALUE-FN, or ERROR-KEY on failure.
Ignores stale completions after a newer request or root remount."
  (let ((request-id (cl-incf bluesky-filter--request-seq)))
    (futur-bind
     future
     (vui-async-callback (value)
       (when (and (eq bluesky-feed-root vui--root-instance)
                  (= request-id bluesky-filter--request-seq))
         (vui-batch
          (vui-set-state state-key (funcall value-fn value))
          (vui-set-state :loading nil)
          (vui-set-state :error nil)))
       nil)
     (vui-async-callback (err)
       (when (and (eq bluesky-feed-root vui--root-instance)
                  (= request-id bluesky-filter--request-seq))
         (vui-batch
          (vui-set-state :loading nil)
          (vui-set-state error-key err)))
       nil))))

(defun bluesky-filter--post-with-verdict-banner (post verdict show-rejected)
  "Return POST annotated for display based on VERDICT and SHOW-REJECTED."
  (let ((copy (copy-sequence post)))
    (if (not show-rejected)
        (progn
          (setq copy (plist-put copy :bluesky-filter-banner nil))
          (plist-put copy :bluesky-filter-banner-face nil))
      (let* ((passed (plist-get verdict :passed))
             (summary (or (plist-get verdict :summary) ""))
             (reason (or (plist-get verdict :reason) "filtered"))
             (banner (if passed
                         (if (string-empty-p summary)
                             "[PASS]"
                           (format "[PASS] %s" summary))
                       (if (or (string-empty-p summary)
                               (equal summary reason))
                           (format "[REJECTED] %s" reason)
                         (format "[REJECTED] %s (%s)" reason summary))))
             (face (if passed
                       'bluesky-filter-pass-face
                     'bluesky-filter-reject-face)))
        (setq copy (plist-put copy :bluesky-filter-banner banner))
        (plist-put copy :bluesky-filter-banner-face face)))))

(defun bluesky-filter--derive-posts (evaluated show-rejected)
  "Derive ordered visible post views from EVALUATED pairs and SHOW-REJECTED."
  (let (posts)
    (dolist (pair evaluated)
      (let ((post (car pair))
            (verdict (cdr pair)))
        (when (or show-rejected (plist-get verdict :passed))
          (push (bluesky-filter--post-with-verdict-banner
                 post verdict show-rejected)
                posts))))
    (bluesky--arrange-post-tree (nreverse posts))))

(defun bluesky-filter--replace-evaluated-mark-new (old-evaluated new-evaluated)
  "Return NEW-EVALUATED with posts absent from OLD-EVALUATED marked new.
When OLD-EVALUATED is nil (initial load), no posts are marked new."
  (if (null old-evaluated)
      (mapcar (lambda (pair)
                (cons (bluesky--post-with-new-marker (car pair) nil)
                      (cdr pair)))
              new-evaluated)
    (let ((seen (bluesky--seen-post-uris (mapcar #'car old-evaluated))))
      (mapcar (lambda (pair)
                (let* ((post (car pair))
                       (uri (bluesky--post-uri post))
                       (is-new (and uri (not (gethash uri seen)))))
                  (cons (bluesky--post-with-new-marker post is-new)
                        (cdr pair))))
              new-evaluated))))

(defun bluesky-filter--append-unique-evaluated (evaluated new-evaluated)
  "Return EVALUATED with unique pairs from NEW-EVALUATED appended."
  (let ((seen (make-hash-table :test #'equal))
        existing
        additions)
    (dolist (pair evaluated)
      (let ((post (car pair)))
        (when-let* ((uri (bluesky--post-uri post)))
          (puthash uri t seen))
        (push (cons (bluesky--post-with-new-marker post nil)
                    (cdr pair))
              existing)))
    (dolist (pair new-evaluated)
      (let* ((post (car pair))
             (uri (bluesky--post-uri post)))
        (unless (and uri (gethash uri seen))
          (when uri
            (puthash uri t seen))
          (push (cons (bluesky--post-with-new-marker post t)
                      (cdr pair))
                additions))))
    (append (nreverse existing) (nreverse additions))))

(defun bluesky-filter--toggle-rejected-in-root (root)
  "Toggle `:show-rejected' and update `:posts' on VUI component ROOT."
  (let ((vui--root-instance root)
        (vui--current-instance root))
    (let* ((state (vui-instance-state root))
           (next (not (plist-get state :show-rejected)))
           (evaluated (plist-get state :evaluated))
           (next-posts (bluesky-filter--derive-posts evaluated next))
           (next-items (bluesky--flatten-feed-posts next-posts)))
      (vui-batch
       (vui-set-state :show-rejected next)
       (vui-set-state :posts next-posts)
       (vui-set-state :items next-items))
      (vui-flush-sync))))

(vui-defcomponent bluesky-filter-timeline (host handle name source spec provider)
  "Render a Bluesky feed filtered by declarative SPEC."
  :state ((evaluated nil)
          (show-rejected nil)
          (posts nil)
          (cursor nil)
          (loading nil)
          (error nil)
          (items nil)
          (selected-id nil)
          (refresh-requested nil)
          (extend-requested nil)
          (pages-scanned 0))
  :render
  (let ((current-items (bluesky--flatten-feed-posts posts))
        (passed-count (cl-count-if (lambda (pair) (plist-get (cdr pair) :passed))
                                   evaluated))
        (total-count (length evaluated)))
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
        (unless (equal current-items items)
          (vui-batch
           (vui-set-state :items current-items)))
        (cond
         ((null ids)
          (setq bluesky--selected-id nil))
         ((not (member (bluesky--timeline-state :selected-id) ids))
          (setq bluesky--selected-id
                (if (and selected-id (member selected-id ids))
                    selected-id
                  (car ids)))))
        (bluesky--schedule-new-post-highlights new-ids))
      nil)
    (vui-use-effect (items)
      (bluesky--schedule-thread-folds)
      (bluesky--schedule-highlight
       (bluesky--timeline-state :selected-id)
       bluesky--selection-from-point-preserve-next-highlight)
      (when bluesky--selection-from-point-preserve-next-highlight
        (setq bluesky--selection-from-point-preserve-next-highlight nil))
      nil)
    (vui-use-effect (host handle source spec refresh-requested)
      (vui-batch
       (vui-set-state :loading t)
       (vui-set-state :error nil))
      (bluesky-filter--future-set-state
       (bluesky-filter-fetch-filtered-page host handle source spec nil provider)
       :evaluated
       (lambda (result)
         (let* ((live-state (and vui--current-instance
                                 (vui-instance-state vui--current-instance)))
                (cur-evaluated (if live-state
                                   (plist-get live-state :evaluated)
                                 evaluated))
                (cur-show (if live-state
                              (plist-get live-state :show-rejected)
                            show-rejected))
                (next-evaluated (bluesky-filter--replace-evaluated-mark-new
                                 cur-evaluated (plist-get result :evaluated)))
                (next-posts (bluesky-filter--derive-posts next-evaluated cur-show)))
           (vui-batch
            (vui-set-state :cursor (plist-get result :cursor))
            (vui-set-state :pages-scanned (or (plist-get result :pages-scanned) 0))
            (vui-set-state :posts next-posts))
           next-evaluated))
       :error)
      nil)
    (vui-use-effect (extend-requested)
      (when (and extend-requested cursor (not loading))
        (vui-batch
         (vui-set-state :loading t)
         (vui-set-state :error nil))
        (let ((existing-uris
               (delq nil
                     (mapcar (lambda (pair) (bluesky--post-uri (car pair)))
                             evaluated))))
          (bluesky-filter--future-set-state
           (bluesky-filter-fetch-filtered-page
            host handle source spec cursor provider existing-uris)
           :evaluated
           (lambda (result)
             (let* ((live-state (and vui--current-instance
                                     (vui-instance-state vui--current-instance)))
                    (cur-evaluated (if live-state
                                       (plist-get live-state :evaluated)
                                     evaluated))
                    (cur-show (if live-state
                                  (plist-get live-state :show-rejected)
                                show-rejected))
                    (cur-pages (or (and live-state
                                        (plist-get live-state :pages-scanned))
                                   pages-scanned
                                   0))
                    (next-evaluated (bluesky-filter--append-unique-evaluated
                                     cur-evaluated (plist-get result :evaluated)))
                    (next-posts (bluesky-filter--derive-posts next-evaluated cur-show)))
               (vui-batch
                (vui-set-state :cursor (plist-get result :cursor))
                (vui-set-state :pages-scanned
                               (+ cur-pages (or (plist-get result :pages-scanned) 0)))
                (vui-set-state :posts next-posts))
               next-evaluated))
           :error)))
      nil)
    (let ((shown-count (if show-rejected total-count passed-count))
          (rejected-count (- total-count passed-count)))
      (vui-vstack
       (vui-hstack
        (vui-text (or name "Filtered Feed") :face 'bluesky-heading)
        (vui-button "Refresh"
          :on-click (lambda ()
                      (vui-set-state :refresh-requested (current-time)))))
       (vui-hstack
        (vui-text (format "%d shown / %d filtered (scanned %d %s)"
                          shown-count
                          rejected-count
                          pages-scanned
                          (if (= pages-scanned 1) "page" "pages"))
                  :face 'bluesky-muted)
        (vui-button (if show-rejected "Hide rejected" "Show rejected")
          :on-click #'bluesky-filter-toggle-rejected))
       (when error
         (vui-text (bluesky--error-message error) :face 'bluesky-error))
       (when loading
         (vui-text "Loading..." :face 'bluesky-muted))
       (if items
           (vui-list (seq-filter (lambda (item) (plist-get item :render)) items)
                     (lambda (item)
                       (bluesky-ui-post host
                                        (plist-get item :post)
                                        (plist-get item :id)
                                        (plist-get item :depth)))
                     (lambda (item) (plist-get item :id))
                     :spacing 1)
         (unless loading
           (vui-text "No matching posts loaded." :face 'bluesky-muted)))
       (when cursor
         (vui-button "Load more"
           :on-click (lambda ()
                       (vui-set-state :extend-requested (current-time)))))))))

;;;; Config Helpers & Entry Commands

(defun bluesky-filter-save-feed (name spec)
  "Save filtered feed SPEC under NAME in `bluesky-filter-feeds'.
Replaces any existing entry with the same NAME and persists via Customize."
  (unless (bluesky-filter--non-empty-string-p name)
    (user-error "Feed name must be a non-empty string"))
  (let ((clean-name (bluesky-filter--sanitize-single-line name)))
    (when (string-empty-p clean-name)
      (user-error "Feed name must be a non-empty string"))
    (let* ((validated (bluesky-filter-validate-spec spec))
           (updated (cons (cons clean-name validated)
                          (cl-remove clean-name bluesky-filter-feeds
                                     :key #'car :test #'equal)))
           (print-escape-newlines t))
      (customize-save-variable 'bluesky-filter-feeds updated)
      validated)))

(defun bluesky-filter-format-config-snippet (name spec)
  "Return a formatted Elisp snippet adding NAME and SPEC to `bluesky-filter-feeds'."
  (unless (bluesky-filter--non-empty-string-p name)
    (user-error "Feed name must be a non-empty string"))
  (let* ((validated (bluesky-filter-validate-spec spec))
         (form `(add-to-list 'bluesky-filter-feeds ',(cons name validated)))
         (print-length nil)
         (print-level nil)
         (print-circle nil))
    (string-trim-right (pp-to-string form))))

(defun bluesky-filter-open-spec (name source spec host session &optional provider)
  "Open a filtered feed buffer named NAME for SOURCE and SPEC.
HOST and SESSION identify the authenticated Bluesky session.
Optional PROVIDER overrides the decision provider."
  (let* ((validated (bluesky-filter-validate-spec spec))
         (resolved-provider
          (when (plist-get validated :questions)
            (bluesky-filter-resolve-decision-provider provider)))
         (resolved-source (or source
                              (plist-get validated :source)
                              '(:type timeline)))
         (label (or (bluesky--clean-buffer-name-snippet name) "Feed"))
         (buffer-name (format "*Bluesky Filter: %s*" label))
         (root (bluesky--mount-feed-buffer
                buffer-name
                (vui-component 'bluesky-filter-timeline
                  :host host
                  :handle (plist-get session :handle)
                  :name name
                  :source resolved-source
                  :spec validated
                  :provider resolved-provider)
                host
                session
                t
                resolved-source)))
    (with-current-buffer (vui-instance-buffer root)
      (bluesky-filter-mode 1))
    root))

;;;###autoload
(defun bluesky-filter-open (name &optional username password host)
  "Open the saved filtered Bluesky feed named NAME.
USERNAME, PASSWORD, and HOST mirror `bluesky'."
  (interactive
   (list (progn
           (unless bluesky-filter-feeds
             (user-error "No saved feeds in `bluesky-filter-feeds'"))
           (completing-read "Filtered feed: "
                            (mapcar #'car bluesky-filter-feeds)
                            nil t))))
  (let ((entry (assoc name bluesky-filter-feeds)))
    (unless entry
      (user-error "Unknown filtered feed: %s" name))
    (let* ((spec (bluesky-filter-validate-spec (cdr entry)))
           (source (or (plist-get spec :source) '(:type timeline))))
      (when (plist-get spec :questions)
        (bluesky-filter-resolve-decision-provider))
      (bluesky--with-session
       (lambda (resolved-host session)
         (bluesky-filter-open-spec name source spec resolved-host session))
       username password host t))))

;;;###autoload
(defun bluesky-filter-apply (&optional username password host)
  "Apply a saved or newly compiled filter to the current Bluesky feed buffer.
USERNAME, PASSWORD, and HOST mirror `bluesky'."
  (interactive)
  (unless (and (derived-mode-p 'bluesky-mode)
               (bound-and-true-p bluesky-feed-source))
    (user-error "Not in a Bluesky feed buffer with an active source"))
  (let* ((source bluesky-feed-source)
         (buf-host (or host (and (boundp 'bluesky-host) bluesky-host)))
         (choices (mapcar #'car bluesky-filter-feeds))
         (input (string-trim
                 (completing-read
                  "Apply saved filter or describe new filter: "
                  choices nil nil))))
    (when (string-empty-p input)
      (user-error "Filter rule or description is required"))
    (if-let* ((entry (assoc input bluesky-filter-feeds)))
        (let ((spec (bluesky-filter-validate-spec (cdr entry))))
          (when (plist-get spec :questions)
            (bluesky-filter-resolve-decision-provider))
          (bluesky--with-session
           (lambda (resolved-host session)
             (bluesky-filter-open-spec input source spec resolved-host session))
           username password buf-host t))
      (unless (require 'bluesky-filter-workflow nil t)
        (user-error "Interactive rule compilation requires `bluesky-filter-workflow'"))
      (bluesky-filter-resolve-decision-provider)
      (bluesky--with-session
       (lambda (resolved-host session)
         (message "Bluesky filter: compiling rules for %S..." input)
         (futur-bind
          (bluesky-filter-workflow-compile-rules
           resolved-host (plist-get session :handle) source input)
          (lambda (compiled)
            (condition-case err
                (let* ((spec (bluesky-filter-validate-spec
                              (plist-get compiled :spec)))
                       (name (or (plist-get compiled :name) input)))
                  (bluesky-filter-open-spec name source spec resolved-host session))
              (error
               (message "Bluesky filter compilation failed: %s"
                        (bluesky--error-message err))))
            nil)
          (lambda (err)
            (message "Bluesky filter compilation failed: %s"
                     (bluesky--error-message err))
            nil)))
       username password buf-host t))))

;;;###autoload
(defun bluesky-filter-toggle-rejected ()
  "Toggle display of rejected posts in the current filtered feed buffer."
  (interactive nil bluesky-filter-mode)
  (unless (and bluesky-filter-mode (bound-and-true-p bluesky-feed-root))
    (user-error "Not in a Bluesky filtered feed buffer"))
  (bluesky-filter--toggle-rejected-in-root bluesky-feed-root))

(provide 'bluesky-filter)

;;; bluesky-filter.el ends here
