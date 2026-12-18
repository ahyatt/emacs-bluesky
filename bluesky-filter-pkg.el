;;; bluesky-filter-pkg.el --- Package definition for bluesky-filter -*- no-byte-compile: t -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; This defines the package for `bluesky-filter', an LLM-driven rule-based
;; feed filtering package for `bluesky'.

;;; Code:

(define-package "bluesky-filter" "0.1.0"
  "LLM-driven rule-based feed filtering for Bluesky."
  '((emacs "30.1")
    (bluesky "0.1.4")
    (llm "0.33.0")))

(provide 'bluesky-filter-pkg)
;;; bluesky-filter-pkg.el ends here
