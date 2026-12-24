;;; incant-actions.el --- Command executor for incant.el -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Runs parsed commands from the selected window's buffer: a user's
;; phony rule as phony evaluates it, any other through the command set's
;; `:run' (doc/command-set.md), one command of a chain at a time.

;;; Code:

(require 'cl-lib)
(require 'simulacrum)
(require 'incant-grammar)
(require 'incant-parse)
(require 'incant-loop)

(defvar incant-command-set--running nil
  "The plist of the command set incant.el hears, or nil.")

(defvar-local incant-vocabulary nil
  "Vocabulary used while awake in this buffer, a key of `templates' in the
vocabulary file.  nil picks the one the command set's
`:vocabulary-function' names, or `awake'.")

(defun incant--named-vocabulary ()
  (and (not incant-vocabulary)
       (when-let* ((fn (plist-get incant-command-set--running :vocabulary-function)))
         (with-demoted-errors "incant: :vocabulary-function: %S" (funcall fn)))))

(defun incant-buffer-vocabulary ()
  (or incant-vocabulary (incant--named-vocabulary) 'awake))

(defun incant-awake-vocabulary ()
  "The vocabulary while awake: that of the selected window's buffer, or
the one the command set names for another visible window's, since what
that window shows can be a target.  A prompt keeps the vocabulary of the
window it was opened from."
  (with-current-buffer (window-buffer (or (minibuffer-selected-window) (selected-window)))
    (let ((own (incant-buffer-vocabulary)))
      (or (and (eq own 'awake) (not incant-vocabulary)
               (seq-some (lambda (w) (with-current-buffer (window-buffer w) (incant--named-vocabulary)))
                         (window-list-1 nil 'nomini 'visible)))
          own))))

(defvar incant-state 'awake
  "Core listening state: `awake' or `asleep'.")

(defvar incant-speech-mode 'command
  "What awake speech is taken as, as in Talon: `command' (commands only),
`dictation' (everything typed but dictation mode's commands) or `mixed'
\(commands, and anything else typed).")

(defvar incant-dictation-available t
  "Nil when the helper has no dictation model, which dictation needs.")

(defvar incant-speech-mode-change-hook nil
  "Hook run when `incant-speech-mode' changes, before
`incant-state-change-functions'.")

(defvar incant-state-change-functions nil
  "Functions called with the new state after `incant-state' or
`incant-speech-mode' changes.")

(defun incant-listening-vocabulary ()
  "The vocabulary for the current state and speech mode."
  (cond ((eq incant-state 'asleep) 'asleep)
        ((eq incant-speech-mode 'dictation) 'dictation)
        ((eq incant-speech-mode 'mixed)
         (alist-get (incant-awake-vocabulary) (plist-get incant-command-set--running :mixed-vocabularies) 'mixed))
        (t (incant-awake-vocabulary))))

(defvar incant-command-functions nil
  "Functions called with (TEXT RESULT) after each command is handled.
RESULT is `executed', `ignored', `rejected' or `failed'.")

(defvar incant--queue nil)

(declare-function incant-command-set-run "incant-command-set")

(defvar incant-running-function nil
  "The command the voice command being reported ran, as the command
set's `:run' gave it, or nil.")

(defun incant-set-state (state)
  (unless (eq state incant-state)
    (setq incant-state state)
    (run-hook-with-args 'incant-state-change-functions state)
    (force-mode-line-update t)))

(defvar incant--speech-modes-used nil
  "Whether a speech mode other than `command' was used, so the helper
builds them ahead.")

(defun incant-set-speech-mode (mode)
  "Take awake speech as MODE says: `command', `dictation' or `mixed'."
  (unless (or (eq mode 'command) incant-dictation-available)
    (user-error "%s mode needs the dictation model; see the README" mode))
  (unless (eq mode 'command)
    (setq incant--speech-modes-used t))
  (unless (eq mode incant-speech-mode)
    (setq incant-speech-mode mode)
    (run-hooks 'incant-speech-mode-change-hook)
    (run-hook-with-args 'incant-state-change-functions incant-state)
    (force-mode-line-update t)))

(declare-function transient-active-prefix "transient")

(defun incant--idle-p ()
  "Whether a `incant-say' event would run as a command next: Emacs
waits for a command, not halfway through a key sequence or in a
transient menu, which refuses events it does not bind, under no map that
takes the event; or a voice command runs."
  (or incant-loop--queued
      (and (null this-command)
           (zerop (length (this-command-keys-vector)))
           (not (and (fboundp 'transient-active-prefix) (transient-active-prefix)))
           (eq (key-binding [incant-say] t) #'incant-voice-command))))

(defvar incant--answer-function nil
  "Function called with (ANSWER RESULT MESSAGE) for each command of a
phrase the helper waits to have answered, as `incant--report' reports.")

(defvar incant--answer nil
  "The answer the helper waits for of the phrase running, or nil.")

(defvar incant--waiting nil
  "While a voice command runs from the command loop, the events that
waited when it started: what it queues goes ahead of them.")

(defun incant-execute (text &optional said answer snapshot)
  "Run command TEXT in the selected window's buffer.  SAID is its
commands as the helper parsed them; without it, TEXT is parsed now.
ANSWER is passed to `incant--answer-function' with each command's
report.  SNAPSHOT, from the command set's `:screen-snapshot', is the
screen when an earlier part of the utterance ran.
When Emacs is idle, TEXT runs as a command, `incant-voice-command', so
command hooks and keyboard macros see it.  Otherwise it runs now, so it
can answer a running command's prompt."
  (incant-loop--events)
  (cond ((incant--idle-p) (incant--say-later text said answer snapshot))
        ((and defining-kbd-macro (not executing-kbd-macro) (minibufferp (window-buffer (selected-window)))
              (incant--parse-chain text said))
         ;; Recorded as said, so playing the macro says it in the prompt;
         ;; the keys it presses stay out.
         (store-kbd-macro-event (incant-loop-event 'incant-say text))
         (let ((incant-loop--queued t)
               (incant--waiting (copy-sequence unread-command-events)))
           (incant--execute-now text said answer snapshot)))
        (t (incant--execute-now text said answer snapshot))))

(defun incant--said-plist (said answer snapshot)
  `(:said ,said ,@(when answer (list :answer answer)) ,@(when snapshot (list :snapshot snapshot))))

(defun incant--say-later (text &optional said answer snapshot)
  "Queue TEXT, parsed as SAID, for the command loop.  Text that is not a
command is reported now instead, leaving `last-command' and any keyboard
macro alone."
  (incant-loop--events)
  (if (incant--parse-chain text said)
      (simulacrum-generate-event 'incant-say text (incant--said-plist said answer snapshot))
    (incant--execute-now text said answer snapshot)))

(defun incant--execute-now (text &optional said answer snapshot)
  (setq incant--queue (append incant--queue (list (if (or said answer)
                                                         (cons text (incant--said-plist said answer snapshot))
                                                       text))))
  (while incant--queue
    (let ((next (pop incant--queue)))
      (if (consp next) (incant--run (car next) (cdr next)) (incant--run next)))))

(defun incant--queue-ahead (event)
  "Queue EVENT after what the running voice command queued, ahead of the
events that waited when it started, and out of keyboard macros."
  (let* ((n (length incant--waiting))
         (at (or (and incant--waiting
                      (cl-loop for tail on unread-command-events for i from 0
                               when (and (>= (length tail) n)
                                         (cl-every #'eq (take n tail) incant--waiting))
                               return i))
                 (length unread-command-events))))
    (setq unread-command-events (append (take at unread-command-events)
                                        (list (cons 'no-record event))
                                        (nthcdr at unread-command-events)))))

(simulacrum-define-command incant-voice-command (text &optional plist)
  "Run the voice command TEXT, parsed as PLIST says.  It counts as the
command its command set ran, when that is a command, so `last-command'
and `repeat' see that; otherwise `repeat' says TEXT again."
  (when (and defining-kbd-macro (not executing-kbd-macro) (plist-get plist :said))
    ;; A macro says its words again where it is played.
    (cancel-kbd-macro-events)
    (store-kbd-macro-event (incant-loop-event 'incant-say text)))
  (let ((fn (let ((incant-loop--queued t)
                  (incant--waiting (copy-sequence unread-command-events)))
              ;; A repeated chain command's plist was used up.
              (incant--run text (unless (repeat-is-really-this-command) plist)))))
    (when (and (commandp fn) (eq this-command 'incant-voice-command))
      (setq this-command fn real-this-command fn))))

(defvar incant--chain-note nil
  "Added to the report of a refused command in a chain.")

(defun incant--report (text result &optional fmt &rest args)
  (let ((said (when fmt (apply #'format fmt args))))
    (when fmt (message "incant: %s%s" said (if (eq result 'failed) (or incant--chain-note "") "")))
    (when (and incant--answer incant--answer-function)
      (funcall incant--answer-function incant--answer result said)))
  (run-hook-with-args 'incant-command-functions text result))

;;;; Slots

(defvar incant--slot-providers nil
  "Alist of (SLOT . FUNCTION), the command set's `:slots'.")

(defun incant--update-slots ()
  "Fill the command set's slots for the selected window's buffer."
  (with-current-buffer (window-buffer (selected-window))
    (pcase-dolist (`(,slot . ,provider) incant--slot-providers)
      (with-demoted-errors "incant: a slot of the command set: %S"
        (let ((words (funcall provider)))
          (unless (equal words (cdr (assoc slot incant-grammar--runtime-slots)))
            (incant-grammar-set-runtime-slot slot words)))))))

;;;; Dispatch

(defun incant--parse (text)
  "TEXT parsed in the selected window's buffer, or nil."
  (car (incant--parse-chain text)))

(defun incant--parse-chain (text &optional said)
  "TEXT as a list of (WORDS . COMMAND), as `incant-parse-chain' reads
it, or nil: read from SAID, its commands as the helper parsed them, or
parsed now in the selected window's buffer."
  (if said
      (incant-parse-commands said)
    (incant--update-slots)
    (with-current-buffer (window-buffer (selected-window))
      (incant-parse-chain text (incant-listening-vocabulary)))))

(defvar incant--chain nil
  "The chain whose next command waits to run, or nil.  A chain is a plist:
:rest, the commands left, each (WORDS . COMMAND); :total, how many it
has; and :snapshot, what the command set's `:chain-snapshot' gave when
it was heard.")

(defun incant--snapshot (key &rest args)
  "What the command set's snapshot function KEY gives for ARGS, or nil."
  (when-let* ((fn (plist-get incant-command-set--running key)))
    (with-demoted-errors "incant: a snapshot of the command set: %S" (apply fn args))))

(defvar incant--chain-snapshots nil
  "(CHAIN . SNAPSHOT) for each utterance whose later phrases may still name
the screen as it was at incant.el's first; a keyboard macro replaying one
after it is forgotten finds the screen as it is.")

(defun incant-release-snapshot (snapshot)
  "Release the markers in SNAPSHOT."
  (dolist (marker (flatten-tree snapshot))
    (when (markerp marker) (set-marker marker nil))))

(defvar incant--chain-next nil
  "The event or queue entry of `incant--chain''s next command.")

(defun incant--chain-waiting-p ()
  "Whether a chain's next command is still queued."
  (when-let* ((next incant--chain-next))
    (or (memq next incant--queue)
        (seq-some (lambda (e) (or (eq e next) (eq (cdr-safe e) next))) unread-command-events))))

(defun incant--chain-note (chain)
  "The note for a refused command of CHAIN, or nil when none is left."
  (when-let* ((left (length (plist-get chain :rest)))
              ((> left 0)))
    (format " (command %d of %d; %d dropped)" (- (plist-get chain :total) left) (plist-get chain :total) left)))

(defun incant--end-chain (chain)
  "Release CHAIN's snapshot."
  (incant-release-snapshot (plist-get chain :snapshot))
  (when (eq chain incant--chain)
    (setq incant--chain nil incant--chain-next nil)))

(defun incant--ran (fn)
  "FN, what a command set's `:run' returned, when it names what ran."
  (and (symbolp fn) (functionp fn) fn))

(defvar incant--run-later nil
  "While a voice command runs, a function to call with the error or nil
when it calls back after it returned.")

(defun incant--run (text &optional chain)
  "Run the voice command TEXT, or the next command of CHAIN, whose words
are TEXT.  CHAIN may instead be (:said SAID), TEXT's commands as the
helper parsed them.  A chain's commands run one at a time: each queues
the next once it succeeds, so a prompt it opens reads the rest, and a
refusal drops the rest.  Return the command the command set ran, or
nil."
  (with-current-buffer (window-buffer (selected-window))
    (let* ((said (plist-get chain :said))
           (incant--answer (plist-get chain :answer))
           (run-snapshot (plist-get chain :snapshot))
           (chain (unless (plist-member chain :said) chain))
           (commands (if chain (list (pop (plist-get chain :rest))) (incant--parse-chain text said))))
      (when (and (not chain) (cdr commands))
        (setq chain (list :rest (cdr commands) :total (length commands)
                          :snapshot (unless run-snapshot (incant--snapshot :chain-snapshot (mapcar #'cdr commands)))
                          :answer incant--answer :run-snapshot run-snapshot)
              text (caar commands)))
      (when (and incant--chain (not (eq chain incant--chain)))
        (incant--end-chain incant--chain))
      (setq incant--chain nil incant--chain-next nil)
      (pcase-let* ((`(,words . ,cmd) (car commands))
                   (own (cond ((plist-get cmd :phony) #'incant--run-phony)
                              ((plist-get cmd :refused) #'incant--refuse)
                              ((plist-get cmd :drop) #'incant--drop)))
                   (rest (plist-get chain :rest)))
        (if (null cmd)
            (incant--report text (if (eq incant-state 'asleep) 'ignored 'rejected)
                             (unless (eq incant-state 'asleep) "not a command: %S") text)
          (let* ((chain-snapshot (plist-get chain :snapshot))
                 (screen-snapshot (let ((snapshot (or run-snapshot (plist-get chain :run-snapshot))))
                                    (and (rassq snapshot incant--chain-snapshots) snapshot)))
                 (incant--chain-note (incant--chain-note chain))
                 (answer incant--answer)
                 (set incant-command-set--running)
                 (incant--run-later
                  (lambda (err fn)
                    (let ((incant--answer answer)
                          (incant-running-function (incant--ran fn))
                          (incant--chain-note (incant--chain-note chain)))
                      (if err
                          (incant--report words 'failed "%s" (error-message-string err))
                        (incant--report words (if (eq fn 'ignored) 'ignored 'executed))))
                    ;; Not once the command set that ran it stopped.
                    (cond ((and rest (not err) (eq set incant-command-set--running))
                           (incant--run-next-of chain t))
                          (chain (incant--end-chain chain)))))
                 (incant-running-function nil)
                 (result (incant--dispatch
                          words
                          (if own
                              (lambda () (apply own (cddr cmd)))
                            (lambda ()
                              (let ((ran (incant-command-set-run
                                          (append cmd (list :chain-snapshot chain-snapshot
                                                            :screen-snapshot screen-snapshot)))))
                                (setq incant-running-function (incant--ran ran))
                                ran))))))
            (cond ((eq result 'pending))
                  ((and rest (not (eq result 'failed))) (incant--run-next-of chain))
                  (chain (incant--end-chain chain)))
            incant-running-function))))))

(defun incant--drop (&rest _)
  "Throw the utterance away, for the helper's drop phrase, quitting a
prompt that is open as \\[abort-recursive-edit] does."
  (when (active-minibuffer-window)
    ;; Once it is reported, from the prompt's own recursive edit.
    (run-at-time 0 nil (lambda () (when (active-minibuffer-window) (abort-recursive-edit)))))
  'ignored)

(cl-defun incant--refuse (&key message &allow-other-keys)
  "Refuse a command whose words could not be read, saying MESSAGE."
  (user-error "%s" message))

(cl-defun incant--run-phony (&key rule words &allow-other-keys)
  "Run the user's phony RULE, said as WORDS, with
`phony-evaluate-as-event', through `incant-run-function'."
  (pcase-let ((`(,ast . ,grammar) (or (incant-grammar-parse-user rule words (incant-listening-vocabulary))
                                      (user-error "`%s' does not take \"%s\"" rule words))))
    (incant--run-with-done (lambda (done)
                             (incant-compat-evaluate-as-event words ast grammar)
                             (funcall done nil)
                             nil))))

(defun incant-run-now (fn done)
  "Call FN, then DONE with nil: `incant-run-function''s default."
  (funcall fn)
  (funcall done nil))

(defcustom incant-run-function #'incant-run-now
  "Function each voice command runs through, a user's phony rule or a
command set's: called with FN, which runs the command, and DONE, to
call with nil or the error once it has run, after any prompt or call
it queued.  incant.el answers Incant once DONE and its own callback
for the command were called.  By default FN, then DONE."
  :type 'function
  :group 'incant)

(defun incant--run-with-done (fn)
  "Call FN with a function to call back with nil or the error once it has
run, through `incant-run-function'.  Return what FN returned when both
called back before this returns with no error; signal the error one
called back with; or return `pending' once `incant--run-later' is to
be called when they do, with the error or nil and what FN returned."
  (let* ((waiting 2) (failed nil) (later nil) result
         (finish (lambda (err)
                   (when (and err (not failed)) (setq failed err))
                   (when (and (zerop (cl-decf waiting)) later)
                     (funcall later failed result))))
         (once (lambda () (let ((called nil))
                            (lambda (err) (unless called (setq called t) (funcall finish err)))))))
    (funcall incant-run-function (lambda () (setq result (funcall fn (funcall once)))) (funcall once))
    (cond ((> waiting 0)
           (setq later (or incant--run-later #'ignore))
           'pending)
          (failed (signal (car failed) (cdr failed)))
          (t result))))

(defvar incant--phony-evaluation-function #'phony-generate-event
  "`phony-ast-evaluation-function' before `incant-mode' set it.")

(defun incant--evaluate-phony (ast)
  "Run AST, from phony's own parse: an incant.el command as if heard, any
other as `incant--phony-evaluation-function' does."
  (if (incant-phony-template-p (incant-compat-ast-rule ast) (incant-compat-exported-grammar))
      (incant--run (string-join (seq-filter #'stringp (flatten-tree ast)) " "))
    (funcall incant--phony-evaluation-function ast)))

(defun incant--run-next-of (chain &optional later)
  "Queue CHAIN's next command before any other waiting voice command.
LATER, once a command called back after it returned, queues it first."
  (let ((text (car (car (plist-get chain :rest))))
        next)
    (cond
     (later
      (setq next (incant-loop-event 'incant-say text chain)
            unread-command-events (cons (cons 'no-record next) unread-command-events)))
     (incant-loop--queued
      (incant--queue-ahead (setq next (incant-loop-event 'incant-say text chain))))
     (t
      (setq next (cons text chain)
            incant--queue (cons next incant--queue))))
    (setq incant--chain chain incant--chain-next next)))

(defun incant--dispatch (text fn)
  "Call FN for the command TEXT, report how it went and return that:
`executed', `ignored' or `failed'."
  (let ((result 'failed))
    (condition-case err
        (setq result (pcase (funcall fn) ('ignored 'ignored) ('pending 'pending) (_ 'executed)))
      ((debug error) (incant--report text 'failed "%s" (error-message-string err)))
      (quit (incant--report text 'failed)
            (signal (car err) (cdr err))))
    (unless (memq result '(failed pending)) (incant--report text result))
    result))

(provide 'incant-actions)

;;; incant-actions.el ends here
