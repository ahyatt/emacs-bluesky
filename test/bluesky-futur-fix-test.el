;;; bluesky-futur-fix-test.el --- Tests for the Futur wakeup freeze fix -*- lexical-binding: t; -*-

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

;;; Commentary:

;; These tests force Futur's timer path even when this session loaded
;; Futur with threads, so the fix is exercised everywhere Futur 2.1's
;; wakeup process variable exists.  On Futur versions without that
;; variable, such as Futur 1.7, the tests skip, matching the fix,
;; which is a no-op there.

;;; Code:

(require 'ert)
(require 'cl-lib)
(setq load-prefer-newer t)
(require 'bluesky-futur-fix)

(defun bluesky-futur-fix-test--force-timer-path (fn)
  "Run FN with `futur--background' nil and a live wakeup process.
Create a stock dummy wakeup PTY if needed, like Futur does when it
loads without threads, and restore the previous scheduler state
afterwards."
  (if (not (boundp 'futur--proc-bug80468))
      (ert-skip "futur--proc-bug80468 unbound (futur 1.7?)")
    (let ((old-background (and (boundp 'futur--background) futur--background))
          (old-proc futur--proc-bug80468)
          (created nil))
      (unwind-protect
          (progn
            (setq futur--background nil)
            (unless (and (processp futur--proc-bug80468)
                         (process-live-p futur--proc-bug80468))
              (let ((proc (start-process "futur-bug80468" nil nil)))
                (set-process-filter proc #'ignore)
                (set-process-sentinel proc #'ignore)
                (setq futur--proc-bug80468 proc)
                (setq created proc)))
            (funcall fn))
        (setq futur--background old-background)
        (when (and created (eq futur--proc-bug80468 created))
          (ignore-errors (delete-process created)))
        (setq futur--proc-bug80468 old-proc)))))

(ert-deftest bluesky-futur-fix-test-wakeup-process-is-pipe ()
  "After installation the wakeup process should be a pipe process.
`make-pipe-process' gives Emacs both ends of an OS pipe, so wakeup
sends become readable process output that Emacs itself drains, and
no external program (like `cat', which is missing on stock MS
Windows) is needed."
  (bluesky-futur-fix-test--force-timer-path
   (lambda ()
     (bluesky-futur-fix--install)
     (should (eq (process-type futur--proc-bug80468) 'pipe))
     (should (null (process-command futur--proc-bug80468))))))

(ert-deftest bluesky-futur-fix-test-timer-path-survives-stress ()
  "On the timer path, repeated dispatches should not freeze Emacs.

Stock Futur 2.1 stalls at roughly the 1,023rd `futur--funcall' because
wakeup sends exhaust the dummy PTY input.  With the fix, the wakeup
process is a pipe process whose sends Emacs itself drains.  A
regression hangs this test rather than failing it, which is an
acceptable regression signal."
  (bluesky-futur-fix-test--force-timer-path
   (lambda ()
     (bluesky-futur-fix--install)
     (should (eq (process-type futur--proc-bug80468) 'pipe))
     (dotimes (_i 2000)
       (futur--funcall #'ignore))
     (should (eq (process-type futur--proc-bug80468) 'pipe)))))

(ert-deftest bluesky-futur-fix-test-no-op-when-no-live-process ()
  "`bluesky-futur-fix--install' should not signal when there is no
live wakeup process to replace."
  (bluesky-futur-fix-test--force-timer-path
   (lambda ()
     (let ((old futur--proc-bug80468))
       (ignore-errors (delete-process old))
       (setq futur--proc-bug80468 nil)
       (unwind-protect
           (should (null (bluesky-futur-fix--install)))
         (setq futur--proc-bug80468 old))))))

(provide 'bluesky-futur-fix-test)

;;; bluesky-futur-fix-test.el ends here