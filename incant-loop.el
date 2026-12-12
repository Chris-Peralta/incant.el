;;; voxmacs-loop.el --- Voice commands in the command loop -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Voice commands arrive from a process filter, outside the command
;; loop.  What must run as a command (a prompt, a command C-g quits, a
;; command `last-command' sees) is queued here as an event, which an
;; internal mode binds.

;;; Code:

(defvar voxmacs-loop--queued nil
  "While a voice command runs from the command loop, the number of events
it has queued; nil otherwise.")

(defun voxmacs-loop-next (&rest events)
  "Have the command loop read EVENTS after the ones queued before them.
In a voice command they go ahead of any waiting voice command and stay
out of keyboard macros, which record the voice command itself."
  (voxmacs-loop--events)
  (if voxmacs-loop--queued
      (let ((n voxmacs-loop--queued))
        (setq unread-command-events (append (take n unread-command-events)
                                            (mapcar (lambda (e) (cons 'no-record e)) events)
                                            (nthcdr n unread-command-events))
              voxmacs-loop--queued (+ n (length events))))
    (setq unread-command-events (append unread-command-events events))))

(defun voxmacs-loop-prompt (command)
  "Open M-x with COMMAND filled in, from the command loop.
A minibuffer opened while a command runs would block further input and
C-g would not quit it, so this queues an event.  The voice command is
done once COMMAND has run, or refused when the prompt is quit."
  (let ((done (and voxmacs-loop-call-function (funcall voxmacs-loop-call-function))))
    (voxmacs-loop-next `(voxmacs-run ,command ,@(when done (list done))))))

(defun voxmacs-loop--read (event)
  "Run M-x with the command carried by EVENT filled in, then call the
function EVENT carries after it, if any, with the error it signaled or
nil."
  (interactive "e")
  (let ((name (symbol-name (cadr event)))
        (done (nth 2 event)))
    (condition-case err
        (prog1 (minibuffer-with-setup-hook (lambda () (insert name))
                 (call-interactively #'execute-extended-command))
          (when done (funcall done nil)))
      (t (when done (funcall done err))
         (signal (car err) (cdr err))))))

(defvar voxmacs-loop-call-function nil
  "Function called when `voxmacs-loop-call' queues a call, or nil.  It
returns nil, or a function the call calls once it ran, with the error it
signaled or nil.")

(defun voxmacs-loop-call (fn)
  "Call FN from the command loop, as a command, so that it may prompt
and C-g quits it.  FN sees the command before the voice command as
`last-command'."
  (let ((previous last-command)
        (done (and voxmacs-loop-call-function (funcall voxmacs-loop-call-function))))
    (voxmacs-loop-next
     (list 'voxmacs-call
           (lambda ()
             (setq last-command previous)
             (condition-case err
                 (prog1 (funcall fn) (when done (funcall done nil)))
               (t (when done (funcall done err))
                  (signal (car err) (cdr err)))))))))

(defvar voxmacs-loop-refused-function #'ignore
  "Called when a function `voxmacs-loop-call' queued signals.  A
string it returns is added to the message of a `user-error'.")

(defun voxmacs-loop--call (event)
  "Call the function EVENT carries."
  (interactive "e")
  (condition-case err (funcall (cadr event))
    (t (let ((note (funcall voxmacs-loop-refused-function)))
         (if (and note (eq (car err) 'user-error))
             (signal 'user-error (list (concat (error-message-string err) note)))
           (signal (car err) (cdr err)))))))

(declare-function voxmacs-voice-command "voxmacs-actions")

(defvar-keymap voxmacs-loop--events-map
  "<voxmacs-say>" #'voxmacs-voice-command
  "<voxmacs-call>" #'voxmacs-loop--call
  "<voxmacs-run>" #'voxmacs-loop--read)

(defvar voxmacs-loop-command-functions nil
  "Functions called with (COMMANDS ON): COMMANDS run the events of voice
commands while ON, and no longer with ON nil.  multiple-cursors, for one,
runs them once rather than at each cursor.")

(define-minor-mode voxmacs-loop--events-mode
  "Run the events voice commands queue for the command loop."
  :global t :group 'voxmacs :keymap voxmacs-loop--events-map
  (run-hook-with-args 'voxmacs-loop-command-functions (voxmacs-loop-commands) voxmacs-loop--events-mode))

(defun voxmacs-loop-commands ()
  "The commands that run the events of voice commands."
  (let ((commands (list 'voxmacs-voice-command 'voxmacs-loop--call 'voxmacs-loop--read)))
    (mapatoms (lambda (s) (when (get s 'voxmacs-name) (push s commands))))
    commands))

(defun voxmacs-loop--events ()
  (unless voxmacs-loop--events-mode (voxmacs-loop--events-mode 1)))

(defvar voxmacs-loop--called nil
  "The command a voice command called last.")

(defun voxmacs-loop-interactively (command)
  "Call COMMAND interactively, or the command remapped in its place, as
the command the command loop runs, so `last-command' and repeat maps
see it."
  (let ((command (or (command-remapping command) command)))
    (setq this-command command real-this-command command voxmacs-loop--called command)
    (call-interactively command)))

(defun voxmacs-loop-call-command (command &optional count around)
  "Call COMMAND from the command loop, with COUNT as its prefix argument,
or else the one typed before the voice command.  AROUND, when given, is
called with a function that calls COMMAND."
  (let ((arg (or count current-prefix-arg)))
    (voxmacs-loop-call (lambda ()
                             (funcall (or around #'funcall)
                                      (lambda ()
                                        (let ((current-prefix-arg arg))
                                          (voxmacs-loop-interactively command))))))))

(defun voxmacs-loop-call-with-text (command text &optional around)
  "Call COMMAND from the command loop with TEXT typed at its first prompt,
which exits when the prompt takes any text or TEXT completes exactly.
AROUND is as for `voxmacs-loop-call-command'."
  (voxmacs-loop-call
   (lambda ()
     (funcall (or around #'funcall)
              (lambda ()
                (minibuffer-with-setup-hook
                    (lambda ()
                      (delete-minibuffer-contents)
                      (insert text)
                      (when (or (not minibuffer-completion-table)
                                (test-completion text minibuffer-completion-table
                                                 minibuffer-completion-predicate))
                        (push ?\r unread-command-events)))
                  (voxmacs-loop-interactively command)))))))

(defun voxmacs-loop-press (key)
  "Press KEY in the active minibuffer.  Return nil when there is none."
  (when (active-minibuffer-window)
    (voxmacs-loop-next key)
    t))

(provide 'voxmacs-loop)
;;; voxmacs-loop.el ends here
