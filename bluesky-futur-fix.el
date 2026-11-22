;;; bluesky-futur-fix.el --- Fix the Futur wakeup freeze -*- lexical-binding: t; -*-

;; Copyright (c) 2026  Andrew Hyatt <ahyatt@gmail.com>

;; Author: Andrew Hyatt <ahyatt@gmail.com>
;; Assisted-by: ChatGPT:chatgpt-5.5
;; Homepage: https://github.com/ahyatt/emacs-bluesky
;; Keywords: processes
;; Version: 0.1.5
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

;; Fix a freeze in Futur 2.1's timer-path scheduler.
;;
;; When `futur-use-threads' is nil at load time, Futur schedules
;; background work with timers instead of a thread.  Emacs bug#80468
;; ("Timers cannot enqueue timers", 2026-02-22, still open) makes
;; `timer_check_2' iterate a *copy* of the timer list, so timers
;; enqueued from timer callbacks fire late.  To work around this,
;; Futur creates a dummy process and synchronously sends it a newline
;; on every timer dispatch, forcing Emacs to re-consult the timer
;; list (`futur.el:197-204' and `futur.el:237-240').
;;
;; The problem: `start-process' with a nil program creates a
;; pseudoterminal without any subprocess reading its input.  After
;; roughly 1,023 sends the PTY input buffer is exhausted;
;; `process-send-string' then blocks inside `wait_reading_process
;; _output', timers fire reentrantly inside that wait, they nest
;; further sends, and Emacs freezes hard.  See
;; ~/Documents/futur-wakeup-freeze-2026-11-21.md for the full
;; analysis.
;;
;; Why not just use Futur threads instead?  On the macOS Nextstep
;; port, `message' or redisplay from a non-main thread raises an
;; NSException that deadlocks the GIL -- a worse freeze (documented in
;; the user's ~/src/ekg/ekg-agent.el around lines 47-54).  This
;; package's README therefore recommends `futur-use-threads' nil, and
;; the fix must work within the timer path.
;;
;; The fix: replace Futur's dummy PTY with a pipe process created by
;; `make-pipe-process'.  Emacs holds both ends of the pipe, so the
;; wakeup process needs no external program at all: every
;; `process-send-string' writes to the pipe's write end, and the data
;; immediately becomes readable process output that Emacs itself
;; drains.  This keeps Futur's wakeup mechanism intact (the send
;; generates process output, which wakes `select' and forces a fresh
;; timer re-check) while making a blocked send impossible -- if the
;; pipe ever fills, `wait_reading_process_output' drains the same pipe
;; it is waiting on.  It is pure Elisp with no external dependency, so
;; it works on every platform Emacs runs on, including MS Windows.
;; (An earlier version of this fix used a `cat' subprocess; `cat' is a
;; mandatory POSIX utility, but it is absent on stock MS Windows, where
;; Futur's timer path is also active.)  This is a pure post-load fix;
;; it does not touch `futur-use-threads', which only takes effect at
;; Futur load time.
;;
;; It is a no-op when Futur is on the thread path
;; (`futur--background' non-nil) and on Futur versions that lack the
;; `futur--proc-bug80468' variable, such as Futur 1.7.
;;
;; To use it, load this file after Futur (loading `bluesky' is
;; sufficient, since it requires Futur):
;;
;;    (require 'bluesky-futur-fix)

;;; Code:

(require 'futur)

(defun bluesky-futur-fix--install ()
  "Replace Futur's dummy wakeup process with a pipe process.

Futur 2.1 wakes its timer-path scheduler by sending a newline to
`futur--proc-bug80468' on every dispatch.  That process is created
with a nil program, so it is a PTY with no subprocess reading its
input; once its input buffer fills, `process-send-string' blocks and
reentrant timers freeze Emacs.  Replacing it with a pipe process
(created by `make-pipe-process') fixes this with no external
program: Emacs holds both ends of the pipe, so every send becomes
readable process output that Emacs itself drains, and a blocked send
is impossible.

No-op on the thread path and on Futur versions without the
`futur--proc-bug80468' variable."

  (when (and (boundp 'futur--proc-bug80468)
             (processp futur--proc-bug80468)
             (process-live-p futur--proc-bug80468)
             (not futur--background))
    ;; Give the old dummy PTY a chance to drain, then drop it.  It has
    ;; no reader, so this is best-effort only.
    (ignore-errors (accept-process-output futur--proc-bug80468 0.01))
    (ignore-errors (delete-process futur--proc-bug80468))
    (let ((proc (make-pipe-process :name "futur-bug80468"
                                   :buffer nil
                                   :filter #'ignore
                                   :sentinel #'ignore)))
      ;; `futur--proc-bug80468' is a `defconst', but `setq' works at
      ;; runtime and redirects Futur's wakeup sends to the new process.
      (setq futur--proc-bug80468 proc))))

(bluesky-futur-fix--install)

(provide 'bluesky-futur-fix)

;;; bluesky-futur-fix.el ends here
