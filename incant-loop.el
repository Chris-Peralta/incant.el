;;; incant-loop.el --- Voice commands in the command loop -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Voice commands arrive from a process filter, outside the command
;; loop.  What must run as a command (a prompt, a command C-g quits, a
;; command `last-command' sees) is queued here as an event, which an
;; internal mode binds.

;;; Code:

(defvar incant-loop--queued nil
  "While a voice command runs from the command loop, the number of events
it has queued; nil otherwise.")

(defun incant-loop-next (&rest events)
  "Have the command loop read EVENTS after the ones queued before them.
In a voice command they go ahead of any waiting voice command and stay
out of keyboard macros, which record the voice command itself."
  (incant-loop--events)
  (if incant-loop--queued
      (let ((n incant-loop--queued))
        (setq unread-command-events (append (take n unread-command-events)
                                            (mapcar (lambda (e) (cons 'no-record e)) events)
                                            (nthcdr n unread-command-events))
              incant-loop--queued (+ n (length events))))
    (setq unread-command-events (append unread-command-events events))))

(defun incant-loop-prompt (command)
  "Open M-x with COMMAND filled in, from the command loop.
A minibuffer opened while a command runs would block further input and
C-g would not quit it, so this queues an event.  The voice command is
done once COMMAND has run, or refused when the prompt is quit."
  (let ((done (and incant-loop-call-function (funcall incant-loop-call-function))))
    (incant-loop-next `(incant-run ,command ,@(when done (list done))))))

(defun incant-loop--read (event)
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

(defvar incant-loop-call-function nil
  "Function called when `incant-loop-call' queues a call, or nil.  It
returns nil, or a function the call calls once it ran, with the error it
signaled or nil.")

(defun incant-loop-call (fn)
  "Call FN from the command loop, as a command, so that it may prompt
and C-g quits it.  FN sees the command before the voice command as
`last-command'."
  (let ((previous last-command)
        (done (and incant-loop-call-function (funcall incant-loop-call-function))))
    (incant-loop-next
     (list 'incant-call
           (lambda ()
             (setq last-command previous)
             (condition-case err
                 (prog1 (funcall fn) (when done (funcall done nil)))
               (t (when done (funcall done err))
                  (signal (car err) (cdr err)))))))))

(defvar incant-loop-refused-function #'ignore
  "Called when a function `incant-loop-call' queued signals.  A
string it returns is added to the message of a `user-error'.")

(defun incant-loop--call (event)
  "Call the function EVENT carries."
  (interactive "e")
  (condition-case err (funcall (cadr event))
    (t (let ((note (funcall incant-loop-refused-function)))
         (if (and note (eq (car err) 'user-error))
             (signal 'user-error (list (concat (error-message-string err) note)))
           (signal (car err) (cdr err)))))))

(declare-function incant-voice-command "incant-actions")

(defvar-keymap incant-loop--events-map
  "<incant-say>" #'incant-voice-command
  "<incant-call>" #'incant-loop--call
  "<incant-run>" #'incant-loop--read)

(defvar incant-loop-command-functions nil
  "Functions called with (COMMANDS ON): COMMANDS run the events of voice
commands while ON, and no longer with ON nil.  multiple-cursors, for one,
runs them once rather than at each cursor.")

(define-minor-mode incant-loop--events-mode
  "Run the events voice commands queue for the command loop."
  :global t :group 'incant :keymap incant-loop--events-map
  (run-hook-with-args 'incant-loop-command-functions (incant-loop-commands) incant-loop--events-mode))

(defun incant-loop-commands ()
  "The commands that run the events of voice commands."
  (let ((commands (list 'incant-voice-command 'incant-loop--call 'incant-loop--read)))
    (mapatoms (lambda (s) (when (get s 'incant-name) (push s commands))))
    commands))

(defun incant-loop--events ()
  (unless incant-loop--events-mode (incant-loop--events-mode 1)))

(defvar incant-loop--called nil
  "The command a voice command called last.")

(defun incant-loop-interactively (command)
  "Call COMMAND interactively, or the command remapped in its place, as
the command the command loop runs, so `last-command' and repeat maps
see it."
  (let ((command (or (command-remapping command) command)))
    (setq this-command command real-this-command command incant-loop--called command)
    (call-interactively command)))

(defun incant-loop-call-command (command &optional count around)
  "Call COMMAND from the command loop, with COUNT as its prefix argument,
or else the one typed before the voice command.  AROUND, when given, is
called with a function that calls COMMAND."
  (let ((arg (or count current-prefix-arg)))
    (incant-loop-call (lambda ()
                             (funcall (or around #'funcall)
                                      (lambda ()
                                        (let ((current-prefix-arg arg))
                                          (incant-loop-interactively command))))))))

(defun incant-loop-call-with-text (command text &optional around)
  "Call COMMAND from the command loop with TEXT typed at its first prompt,
which exits when the prompt takes any text or TEXT completes exactly.
AROUND is as for `incant-loop-call-command'."
  (incant-loop-call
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
                  (incant-loop-interactively command)))))))

(defun incant-loop-press (key)
  "Press KEY in the active minibuffer.  Return nil when there is none."
  (when (active-minibuffer-window)
    (incant-loop-next key)
    t))

(provide 'incant-loop)
;;; incant-loop.el ends here
