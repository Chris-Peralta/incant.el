;;; incant-loop.el --- Voice commands in the command loop -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Voice commands arrive from a process filter, outside the command
;; loop.  One heard while Emacs waits for a command is queued here as a
;; simulacrum event, which an internal mode binds, so it runs as a
;; command that command hooks and keyboard macros see.

;;; Code:

(require 'simulacrum)

(simulacrum-define-event-type incant-say)

(defun incant-loop-event (type &rest data)
  "An event of TYPE carrying DATA, as simulacrum makes it, for the caller
to place: `simulacrum-generate-event' only appends."
  (let ((unread-command-events nil))
    (apply #'simulacrum-generate-event type data)
    (car unread-command-events)))

(defvar incant-loop--queued nil
  "Non-nil while a voice command runs from the command loop.")

(declare-function incant-voice-command "incant-actions")

(defvar-keymap incant-loop--events-map
  "<incant-say>" #'incant-voice-command)

(define-minor-mode incant-loop--events-mode
  "Run the events voice commands queue for the command loop."
  :global t :group 'incant :keymap incant-loop--events-map)

(defun incant-loop--events ()
  (unless incant-loop--events-mode (incant-loop--events-mode 1)))

(provide 'incant-loop)

;;; incant-loop.el ends here
