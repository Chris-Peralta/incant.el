;;; incant-mode.el --- Say phony's commands through Incant -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; `incant-mode' listens through Incant and runs what is said: the
;; commands of a command set and a user's `phony-defun' rules.  See README.md.

;;; Code:

(require 'incant-grammar)
(require 'incant-actions)
(require 'incant-process)
(require 'incant-install)
(require 'incant-record)
(require 'incant-heard)
(require 'incant-command-set)

(defvar incant-run-command-history nil)

(defvar incant-run-command-table #'ignore
  "Function giving the completion table `incant-run-command' offers: what
the command set can say.")

(defun incant-run-command (text)
  "Run command TEXT as if it had been spoken.  Called from Lisp, run it
now, as a phrase answering a running command's prompt does.
Interactively, complete over what can be said."
  (interactive (list (completing-read "Incant command: " (funcall incant-run-command-table)
                                      nil nil nil 'incant-run-command-history)))
  (if (called-interactively-p 'any)
      (incant--say-later text)
    (incant--execute-now text)))

(defconst incant--mode-line-entry '(incant-mode (:eval (incant--mode-line)))
  "The voice state, in `mode-line-misc-info', which mode lines that hide
minor mode lighters still show.")

(defun incant--mode-line ()
  (pcase (incant-status)
    ('off " Vox:off")
    ('starting " Vox:...")
    ('asleep " Vox:asleep")
    ('awake (concat (propertize (pcase incant-speech-mode
                                  ('dictation " Vox:DICTATE")
                                  ('mixed " Vox:MIXED")
                                  (_ " Vox:AWAKE"))
                                'face 'warning)
                    (incant-heard-mode-line)))))

(defcustom incant-phony-engine t
  "Whether `incant-mode' makes incant.el phony's recognition engine, so
the commands you define with `phony-defun' are said through incant.el.
Turn it off to keep another engine, such as Talon."
  :type 'boolean
  :group 'incant)

(defvar incant--phony-before nil
  "phony's engine, evaluation function and mode before `incant-mode',
and whether it made incant.el provide phony-stdlib's interfaces.")

(defvar incant-stdlib-module nil
  "The phony module whose rules provide phony-stdlib's interfaces, said
with the command set's words, while incant.el is phony's engine, or nil.")

(defun incant--provide-stdlib (on)
  "Provide phony-stdlib's interfaces from `incant-stdlib-module' when ON,
unless another module provides them, or stop providing them.  Return
whether it changed."
  (let ((now (incant-compat-provider-module 'phony-stdlib)))
    (cond
     ((and on (null now) incant-stdlib-module)
      (incant-compat-set-provider-module 'phony-stdlib incant-stdlib-module) t)
     ((and (not on) now (eq now incant-stdlib-module))
      (incant-compat-set-provider-module 'phony-stdlib nil) t))))

(defun incant-provide-stdlib ()
  "Provide phony-stdlib's interfaces from `incant-stdlib-module' when
incant.el is phony's engine and no module provides them yet: for a
command set loaded after `incant-mode' turned on."
  (when (and incant--phony-before (incant--provide-stdlib t))
    (setf (nth 3 incant--phony-before) t)))

(defun incant-unprovide-stdlib ()
  "Stop providing phony-stdlib's interfaces from `incant-stdlib-module',
for a command set that stops."
  (when (and incant--phony-before (nth 3 incant--phony-before) (incant--provide-stdlib nil))
    (setf (nth 3 incant--phony-before) nil)))

(defun incant--phony-take ()
  "Make incant.el phony's engine, as `incant-phony-engine' says."
  (when (and incant-phony-engine (not incant--phony-before))
    (setq incant--phony-before (list phony-recognition-engine phony-ast-evaluation-function phony-mode
                                      (incant--provide-stdlib t))
          incant--phony-evaluation-function phony-ast-evaluation-function
          phony-recognition-engine 'incant
          phony-ast-evaluation-function #'incant--evaluate-phony)
    (incant-compat-track-order t)
    (phony-mode 1)
    ;; phony exports when next idle; the helper may start before that.
    (incant-grammar--refresh-user (incant-compat-grammar))))

(defun incant--phony-release ()
  "Give phony back the engine it had before `incant--phony-take'."
  (when incant--phony-before
    (pcase-let ((`(,engine ,evaluate ,mode ,provided) incant--phony-before))
      (when provided (incant--provide-stdlib nil))
      (incant-compat-track-order nil)
      (setq phony-recognition-engine engine
            phony-ast-evaluation-function evaluate
            incant--phony-before nil)
      (if mode (phony-request-export) (phony-mode -1)))
    (incant-grammar-set-user-commands nil)))

(define-minor-mode incant-mode
  "Listen for voice commands, and show the voice state in the mode line.
The command set `incant-command-set' names starts and stops with it."
  :global t :group 'incant
  (if incant-mode
      (progn
        (add-to-list 'mode-line-misc-info incant--mode-line-entry)
        (add-hook 'incant-state-change-functions #'incant--on-state-change)
        (incant-loop--events-mode 1)
        (add-hook 'kill-emacs-hook #'incant--before-exit)
        (add-hook 'read-passwd-mode-hook #'incant--send-sensitive)
        (add-function :after after-focus-change-function #'incant--send-focus)
        (add-hook 'post-command-hook #'incant--after-command)
        (incant-command-set-start-or-warn)
        (incant--phony-take))
    (incant-off)
    (incant--phony-release)
    (incant-command-set--stop)
    (setq mode-line-misc-info (delete incant--mode-line-entry mode-line-misc-info))
    (remove-hook 'incant-state-change-functions #'incant--on-state-change)
    (incant-loop--events-mode -1)
    (remove-hook 'kill-emacs-hook #'incant--before-exit)
    (remove-hook 'read-passwd-mode-hook #'incant--send-sensitive)
    (remove-function after-focus-change-function #'incant--send-focus)
    (remove-hook 'post-command-hook #'incant--after-command)))

(defun incant-on ()
  "Start listening: run the helper and accept commands."
  (interactive)
  (unless incant-mode (incant-mode 1))
  (unless (incant-running-p)
    (incant--start)))

(defun incant-off ()
  "Stop the helper and close the microphone."
  (interactive)
  (incant--stop))

(defun incant--before-exit ()
  "Let the helper close the microphone."
  (incant--stop))

(defun incant-sleep ()
  "Stop acting on commands until the wake phrase, like saying \"sleep now\"."
  (interactive)
  (incant-set-state 'asleep))

(defun incant-wake ()
  "Act on commands again, like saying the wake phrase."
  (interactive)
  (incant-set-state 'awake))

(provide 'incant-mode)
;;; incant-mode.el ends here
