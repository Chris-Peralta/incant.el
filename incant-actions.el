;;; incant-actions.el --- Command executor for incant.el -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Runs parsed commands from the selected window's buffer.  A command
;; (`incant-define-command') takes the fields the grammar fills; an
;; action, a command whose meanings name it, goes to the handler of
;; actions a command set gives, `incant-action-function'.  Each has a
;; handler, which signals a `user-error' to refuse, and a command named
;; after its words, the command set's prefix then say-WORDS, which a
;; voice command counts as and M-x runs, an action on the selection.

;;; Code:

(require 'cl-lib)
(require 'incant-grammar)
(require 'incant-parse)
(require 'incant-loop)
(require 'incant-history)

(defvar-local incant-vocabulary nil
  "Vocabulary used while awake in this buffer, a key of `templates' in the
vocabulary file.  nil picks the first that `incant-vocabulary-functions'
gives, or `awake'.")

(defvar incant-vocabulary-functions nil
  "Functions called in a buffer with no arguments, the first to return
non-nil naming the vocabulary it is heard with while awake, rather than
`awake'.  A command set names its code vocabulary with one.")

(defvar incant-mixed-vocabularies nil
  "Alist of (AWAKE . MIXED): the vocabulary that hears both commands and
dictation in mixed mode in place of AWAKE, rather than `mixed'.")

(defun incant--named-vocabulary ()
  (and (not incant-vocabulary)
       (run-hook-with-args-until-success 'incant-vocabulary-functions)))

(defun incant-buffer-vocabulary ()
  (or incant-vocabulary (incant--named-vocabulary) 'awake))

(defun incant-awake-vocabulary ()
  "The vocabulary while awake: that of the selected window's buffer, or
the one `incant-vocabulary-functions' names for another visible
window's, since what that window shows can be a target.  A prompt keeps
the vocabulary of the window it was opened from."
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
         (alist-get (incant-awake-vocabulary) incant-mixed-vocabularies 'mixed))
        (t (incant-awake-vocabulary))))

(defvar incant-command-functions nil
  "Functions called with (TEXT RESULT) after each command is handled.
RESULT is `executed', `ignored', `rejected' or `failed'.")

(defvar incant--queue nil)

(defvar incant-running-function nil
  "The command of the voice command being reported, as
`incant--say-symbol' names it, or nil when it is not a command.")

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

(defun incant--answer-later ()
  "Have the phrase running wait to be answered until the call
`incant-loop-call' queues has run, refused if it signals."
  (when-let* ((answer incant--answer))
    (when (car answer) (cl-incf (cadr answer)))
    (lambda (err)
      (when incant--answer-function
        (funcall incant--answer-function answer (if err 'failed 'executed)
                 (and err (error-message-string err)))))))

(setq incant-loop-call-function #'incant--answer-later)

(defun incant-execute (text &optional said answer snapshot)
  "Run command TEXT in the selected window's buffer.  SAID is its
commands as the helper parsed them; without it, TEXT is parsed now.
ANSWER is passed to `incant--answer-function' with each command's
report.  SNAPSHOT, from `incant-screen-snapshot-function', is the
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
         (store-kbd-macro-event (list 'incant-say text))
         (let ((incant-loop--queued 0)) (incant--execute-now text said answer snapshot)))
        (t (incant--execute-now text said answer snapshot))))

(defun incant--said-plist (said answer snapshot)
  `(:said ,said ,@(when answer (list :answer answer)) ,@(when snapshot (list :snapshot snapshot))))

(defun incant--event (text said &optional answer snapshot)
  "The event that runs TEXT, whose commands the helper parsed as SAID."
  (if (or said answer)
      (list 'incant-say text (incant--said-plist said answer snapshot))
    (list 'incant-say text)))

(defun incant--say-later (text &optional said answer snapshot)
  "Queue TEXT, parsed as SAID, for the command loop.  Text that is not a
command is reported now instead, leaving `last-command' and any keyboard
macro alone."
  (incant-loop--events)
  (if (incant--parse-chain text said)
      (setq unread-command-events (append unread-command-events (list (incant--event text said answer snapshot))))
    (incant--execute-now text said answer snapshot)))

(defun incant--execute-now (text &optional said answer snapshot)
  (setq incant--queue (append incant--queue (list (if (or said answer)
                                                         (cons text (incant--said-plist said answer snapshot))
                                                       text))))
  (while incant--queue
    (let ((next (pop incant--queue)))
      (if (consp next) (incant--run (car next) (cdr next)) (incant--run next)))))

(defun incant--run-next (texts)
  "Run the commands TEXTS before any other waiting voice command."
  (if incant-loop--queued
      (apply #'incant-loop-next (mapcar (lambda (text) (list 'incant-say text)) texts))
    (setq incant--queue (append texts incant--queue))))

(defvar incant--spoken nil
  "(COMMAND . TEXT): the last voice command \"again\" and `repeat' would
say again, as its say command, `incant--say-symbol', and its words.")

(defun incant-voice-command (event)
  "Run the voice command EVENT carries.  It counts as its say command,
`incant--say-symbol', so `last-command' and `repeat' see that."
  (interactive "e")
  (when (and defining-kbd-macro (not executing-kbd-macro) (plist-get (nth 2 event) :said))
    ;; A macro says its words again where it is played.
    (cancel-kbd-macro-events)
    (store-kbd-macro-event (list 'incant-say (cadr event))))
  (let* ((text (cadr event))
         (fn (let ((incant-loop--queued 0)) (incant--run text (nth 2 event)))))
    (when (and fn (eq this-command 'incant-voice-command))
      (setq this-command fn real-this-command fn))))

(defun incant--report (text result &optional fmt &rest args)
  (let ((said (when fmt (apply #'format fmt args))))
    (when fmt (message "incant: %s%s" said (if (eq result 'failed) (or incant--chain-note "") "")))
    (when (and incant--answer incant--answer-function)
      (funcall incant--answer-function incant--answer result said)))
  (run-hook-with-args 'incant-command-functions text result))

;;;; Registries

(defvar incant--actions nil
  "Alist of (NAME . PROPERTIES), the actions a command set registered.")

(defvar incant-action-function nil
  "Function of an action's name and its plist after the name, as
`incant-parse-command' reads it, that runs it.  The plist is nil when
the action's command runs it from M-x, on the selection.  A command set
with actions gives it.")

(defvar incant--commands nil
  "Alist of (NAME . PROPERTIES), the commands `incant-define-command' made.")

(eval-and-compile
  (defun incant--say-symbol (name)
    "The command that runs NAME from M-x: the command set's prefix, then
say-NAME with dashes for spaces."
    (intern (concat (incant-phony--prefix) "say-" (string-replace " " "-" name))))

  (defun incant--handler-symbol (name)
    (intern (concat (incant-phony--prefix) "-say-" (string-replace " " "-" name))))

  (defun incant--lax-arglist (arglist)
    "ARGLIST taking, and ignoring, any keywords it does not name."
    (cond ((memq '&allow-other-keys arglist) arglist)
          ((memq '&key arglist) (append arglist '(&allow-other-keys)))
          (t (append arglist '(&key &allow-other-keys)))))

  (defun incant--definition (registry name arglist docstring body)
    "Code defining NAME's handler, its command `incant--say-symbol', and
registering them in REGISTRY with the properties BODY starts with."
    (let ((handler (incant--handler-symbol name))
          (words (and (eq registry 'incant--commands)
                      (seq-some (lambda (a) (and (symbolp a) (not (memq a '(&key count))))) arglist)))
          props)
      (while (keywordp (car body))
        (push (pop body) props)
        (push (pop body) props))
      ;; `find-function' finds the command by its property in Emacs 31,
      ;; and in Emacs 30 by expanding this to the defalias.
      `(progn
         (cl-defun ,handler ,(incant--lax-arglist arglist) ,docstring ,@body)
         (defalias ',(incant--say-symbol name)
           (incant--say-command ',registry ,name ,(and words t)) ,docstring)
         (incant--register ',registry ,name
                            (list :function #',handler
                                  :command (incant--said-command ,name ,docstring)
                                  ,@(nreverse props)))
         (put ',(incant--say-symbol name) 'find-function-type-alist '((nil . incant--find-definition)))))))

(defun incant--say-command (registry name needs-words)
  "The body of NAME's command, which runs NAME from REGISTRY as
`incant--say-interactively' says.  With NEEDS-WORDS it refuses, since
only speech fills its arguments."
  (lambda (&optional arg)
    (interactive "P")
    (incant--say-interactively registry name arg needs-words)))

(defun incant--said-command (name doc)
  "Finish NAME's command `incant--say-symbol', documented by DOC, and
return it."
  (let ((fn (incant--say-symbol name)))
    (put fn 'incant-name name)
    (put fn 'function-documentation `(incant--say-doc ,doc ,name))
    (run-hook-with-args 'incant-loop-command-functions (list fn) incant-loop--events-mode)
    fn))

(defun incant--define-say (registry name doc &optional needs-words)
  "Define NAME's command `incant--say-symbol', documented by DOC, which runs
NAME from REGISTRY.  With NEEDS-WORDS it refuses.  Return the command."
  (defalias (incant--say-symbol name) (incant--say-command registry name needs-words) doc)
  (incant--said-command name doc))

(defun incant--say-doc (doc name)
  "DOC, then how to say NAME, as `incant-spoken-forms' has it now."
  (concat doc "\n\nSay: " (string-join (or (incant-grammar-sayings name) (list name)) "\n     ")))

(defun incant--say-interactively (registry name arg needs-words)
  "Run NAME from REGISTRY as a command: under `repeat', the words last
spoken for it again; otherwise an action on the selection or the cursor,
or a command with ARG as its count, refusing with NEEDS-WORDS."
  (let ((fn (incant--say-symbol name))
        (incant-loop--queued 0))
    (cond ((and (eq real-this-command 'repeat) (eq (car incant--spoken) fn))
           (incant--run (cdr incant--spoken)))
          (needs-words (user-error "`%s' takes words; say it instead" fn))
          (t (with-current-buffer (window-buffer (selected-window))
               (incant--run-parsed
                name (if (eq registry 'incant--actions)
                         (list :action name)
                       (append (list :command name) (and arg (list :count (prefix-numeric-value arg)))))
                (cdr (assoc name (symbol-value registry)))))))))

(defun incant--find-definition (fn)
  "Move to the definition that made FN in this buffer, for
`find-function'."
  (re-search-forward (format "^([^ ()]+-define-[a-z]+ %S" (get fn 'incant-name)) nil t))

(defun incant--register (registry name props)
  (when (assoc name (symbol-value (if (eq registry 'incant--actions) 'incant--commands 'incant--actions)))
    (error "incant: %S is both an action and a command" name))
  (setf (alist-get name (symbol-value registry) nil nil #'equal) props))

(defmacro incant-define-command (name arglist docstring &rest body)
  "Define the command NAME, the words the vocabulary names it by, and the
command `incant--say-symbol' names, whose prefix argument is the count.  BODY
takes the keywords ARGLIST names from the fields the grammar fills, such
as :count, and signals a `user-error' to refuse.  Returning `ignored'
reports the command ignored.  BODY may start with properties, a command
set's own or:
  :history nil   neither `repeat' nor a macro records it"
  (declare (indent 2) (doc-string 3))
  (incant--definition 'incant--commands name arglist docstring body))

(defun incant--action (name &optional property)
  "The properties of action NAME, or its PROPERTY."
  (let ((props (cdr (assoc name incant--actions))))
    (if property (plist-get props property) props)))

(defun incant--command (name)
  "The properties of command NAME."
  (cdr (assoc name incant--commands)))

(defvar incant--tables nil
  "Alist of (TABLE . NAMES), what `incant--register-table' registered.")

(defun incant--register-table (table registry entries function doc)
  "Register ENTRIES, each (SPOKEN COMMAND . OPTIONS), in REGISTRY in place
of what TABLE, a symbol, registered before.  Each is SPOKEN's command,
FUNCTION of COMMAND and OPTIONS, documented by DOC formatted with
COMMAND, with OPTIONS as its properties."
  (dolist (name (alist-get table incant--tables))
    (set registry (assoc-delete-all name (symbol-value registry))))
  (setf (alist-get table incant--tables) nil)
  (pcase-dolist (`(,spoken ,command . ,options) entries)
    (when (or (incant--action spoken) (incant--command spoken))
      (error "incant: %S already means something" spoken))
    (let ((handler (incant--handler-symbol spoken))
          (doc (format doc command)))
      (defalias handler (funcall function command options) doc)
      (incant--register registry spoken (append (list :function handler :calls command
                                                       :command (incant--define-say registry spoken doc))
                                                 options)))
    (push spoken (alist-get table incant--tables))))

;;;; Commands defined at runtime

(defun incant--register-command-rows (table entries)
  "Register ENTRIES, each (SPOKEN COMMAND . OPTIONS), for TABLE as commands
that call COMMAND.  A count said after one is its prefix argument.  With
the option :text FN, the words dictated after it, as FN returns them,
are typed at its first prompt (see `incant-loop-call-with-text').
With :edits t, what COMMAND changes is one voice command for \"scratch
that\"."
  (incant--register-table table 'incant--commands entries
                           (lambda (command options)
                             (let ((typed (plist-get options :text))
                                   (around (and (plist-get options :edits) #'incant--record-changes)))
                               (cl-function
                                (lambda (&key count text &allow-other-keys)
                                  (if typed
                                      (incant-loop-call-with-text command (funcall typed text) around)
                                    (incant-loop-call-command command count around))))))
                           "Call `%s'."))

(defvar incant--command-conditions nil
  "Alist of (TABLE . CONDITION), the tables of `incant-define-commands'.")

(defvar incant--action-conditions nil
  "Alist of (TABLE . CONDITION), the tables of actions a command set
registered with `incant--register-table', heard while CONDITION holds.")

(defvar incant--families nil
  "Alist of (MODE SPOKEN PREFIX SOURCE), the families of
`incant-define-family' whose mode has not been on yet.")

(defun incant-define-commands (table entries &rest options)
  "Make each of ENTRIES, (SPOKEN COMMAND . OPTIONS), a voice command that
calls COMMAND interactively, or the command remapped in its place, with
the options `incant--register-command-rows' takes; :count t lets a
count, its prefix argument, follow it.  They replace what TABLE, a
symbol, defined before.  With :when CONDITION they are heard only while
CONDITION holds in the selected window's buffer: a symbol names a mode,
major or minor, and a function is called with no arguments.  SPOKEN
must not already mean something."
  (incant--register-command-rows table entries)
  (setf (alist-get table incant--command-conditions) (plist-get options :when))
  (incant--update-slots))

(defun incant-define-family (spoken mode prefix &rest options)
  "Make the commands in MODE's keymap whose names start with PREFIX voice
commands while MODE is on: SPOKEN and the rest of the name, so with
\"merge\", `smerge-mode' and \"smerge-\", `smerge-keep-upper' is
\"merge keep upper\".  :map names the keymap's variable, MODE-map by
default.  For a mode whose keymap is empty, :commands gives the commands
instead, or t for every command named with PREFIX.  The commands are
read when MODE is first on, and skip names that already mean something."
  (incant--register-command-rows mode nil)
  (setq incant--command-conditions (assq-delete-all mode incant--command-conditions))
  (setf (alist-get mode incant--families)
        (list spoken prefix (or (plist-get options :commands) (plist-get options :map)
                                (intern (format "%s-map" mode))))))

(defvar incant-command-spoken-function
  (lambda (name) (and (string-match-p "\\`[a-z]+\\(-[a-z]+\\)*\\'" name) (string-replace "-" " " name)))
  "Function from part of a command's name to the words a family says it
with, or nil when it says none.")

(defun incant-family-entries (spoken prefix source)
  "Entries (SPOKEN COMMAND) for the commands named with PREFIX in SOURCE:
a keymap variable, a list of commands, or t for every command."
  (let (entries)
    (cl-flet ((add (command)
                (when (and (symbolp command) (commandp command)
                           (string-prefix-p prefix (symbol-name command)))
                  (when-let* ((rest (funcall incant-command-spoken-function (substring (symbol-name command) (length prefix)))))
                    (cl-pushnew (list (concat spoken " " rest) command) entries :test #'equal :key #'car)))))
      (cl-labels ((walk (keymap)
                    (map-keymap (lambda (_ binding) (if (keymapp binding) (walk binding) (add binding)))
                                keymap)))
        (cond ((eq source t) (mapatoms #'add))
              ((consp source) (mapc #'add source))
              ((boundp source) (walk (symbol-value source))))))
    (sort entries (lambda (a b) (string< (car a) (car b))))))

(defun incant--holds-p (condition)
  (cond ((null condition) t)
        ((symbolp condition) (if (boundp condition) (symbol-value condition) (derived-mode-p condition)))
        (t (funcall condition))))

(defvar incant--slot-providers nil
  "Alist of (SLOT . FUNCTION), the slots of `incant-define-slot'.")

(defvar incant--row-slots nil
  "Alist of (SLOT . KIND), the slots `incant-define-slot' fills with rows.")

(defun incant-define-slot (slot &rest options)
  "Fill the vocabulary's SLOT, a string, with the words the function
:words returns, called with no arguments in the selected window's buffer
before each voice command is parsed and after each command.  A slot
whose words change only on an event may return a list it keeps.
With :rows KIND instead, fill it with the words of the rows and
families heard here: KIND is `commands', `counts' (commands that take
a count) or `actions'."
  (let ((kind (plist-get options :rows)))
    (setf (alist-get slot incant--row-slots nil t #'equal) kind)
    (setf (alist-get slot incant--slot-providers nil nil #'equal)
          (if kind (lambda () (incant--heard-words kind)) (plist-get options :words))))
  (incant--update-slots))

(defun incant--row-slot-words (rows)
  "The row slots filled from ROWS, an alist from each kind to its words."
  (mapcar (pcase-lambda (`(,slot . ,kind)) (cons slot (alist-get kind rows))) (reverse incant--row-slots)))

(defvar incant--heard nil
  "The words of the conditional tables heard here, while slots update.")

(defun incant--update-slots ()
  "Fill the slots of `incant-define-slot' for the selected window's
buffer, loading the families whose mode is on there."
  (with-current-buffer (window-buffer (selected-window))
    (dolist (family (copy-sequence incant--families))
      (when (incant--holds-p (car family))
        (incant--load-family family)))
    (let ((incant--heard nil))
      (pcase-dolist (`(,slot . ,provider) incant--slot-providers)
        (let ((words (funcall provider)))
          (unless (equal words (cdr (assoc slot incant-grammar--runtime-slots)))
            (incant-grammar-set-runtime-slot slot words)))))))

(defun incant--heard-words (kind)
  "The words of KIND from the conditional tables heard here."
  (alist-get kind (with-memoization incant--heard
                    (incant--conditional-words (lambda (_ condition) (incant--holds-p condition))))))

(defun incant--family-rows (family)
  "The rows of FAMILY, an entry of `incant--families', whose words mean
nothing yet."
  (pcase-let ((`(,_ ,spoken ,prefix ,source) family))
    (seq-remove (lambda (e) (or (incant--action (car e)) (incant--command (car e))))
                (incant-family-entries spoken prefix source))))

(defun incant--load-family (family)
  "Register the commands of FAMILY, an entry of `incant--families'."
  (let ((mode (car family)))
    (setq incant--families (assq-delete-all mode incant--families))
    (incant--register-command-rows mode (incant--family-rows family))
    (setf (alist-get mode incant--command-conditions) mode)))

(defun incant--conditional-words (keep)
  "The words of the conditional tables for which KEEP of the table and its
condition holds, as an alist from each kind of `incant-define-slot''s
:rows to their sorted words."
  (let (commands counts actions)
    (pcase-dolist (`(,table . ,condition) incant--command-conditions)
      (when (funcall keep table condition)
        (dolist (word (alist-get table incant--tables))
          (if (plist-get (incant--command word) :count) (push word counts) (push word commands)))))
    (pcase-dolist (`(,table . ,condition) incant--action-conditions)
      (when (funcall keep table condition)
        (setq actions (append (alist-get table incant--tables) actions))))
    (list (cons 'commands (sort commands #'string<))
          (cons 'counts (sort counts #'string<))
          (cons 'actions (sort actions #'string<)))))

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
has; and :snapshot, what `incant-chain-snapshot-function' gave when it
was heard.")

(defvar incant-chain-snapshot-function #'ignore
  "Function of a chain's commands, as `incant-parse-command' reads them,
giving what a command set keeps of the screen as it was when the chain
was heard, which its later commands may change.  It is
`incant-chain-snapshot' while they run.  incant.el releases its markers
when the chain ends.")

(defvar incant-chain-snapshot nil
  "What `incant-chain-snapshot-function' gave for the running chain.")

(defvar incant-screen-snapshot-function #'ignore
  "Function giving what a command set keeps of the screen as it was when
incant.el ran its first phrase of an utterance that went to other clients
too.  It is `incant-run-snapshot' while the utterance's later phrases
run.  incant.el releases its markers when it forgets the utterance.")

(defvar incant-run-snapshot nil
  "What `incant-screen-snapshot-function' gave for the utterance a phrase
running is of, while incant.el keeps it.")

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

(defvar incant--chain-note nil
  "Added to the report of a refused command in a chain.")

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

(defun incant--drop-chain ()
  "Drop the waiting chain's commands, for a command the command loop ran
that was refused.  Return the note for its report."
  (when (incant--chain-waiting-p)
    (let ((next incant--chain-next)
          (chain incant--chain))
      (setq incant--queue (delq next incant--queue)
            unread-command-events (seq-remove (lambda (e) (or (eq e next) (eq (cdr-safe e) next)))
                                              unread-command-events))
      (prog1 (incant--chain-note chain)
        (incant--end-chain chain)))))

(setq incant-loop-refused-function #'incant--drop-chain)

(defun incant--run (text &optional chain)
  "Run the voice command TEXT, or the next command of CHAIN, whose words
are TEXT.  CHAIN may instead be (:said SAID), TEXT's commands as the
helper parsed them.  A chain's commands run one at a time: each queues
the next once it succeeds, so a prompt it opens reads the rest, and a
refusal drops the rest.  Return the say command, or nil when
TEXT is not a command."
  (with-current-buffer (window-buffer (selected-window))
    (let* ((said (plist-get chain :said))
           (incant--answer (plist-get chain :answer))
           (run-snapshot (plist-get chain :snapshot))
           (chain (unless (plist-member chain :said) chain))
           (commands (if chain (list (pop (plist-get chain :rest))) (incant--parse-chain text said))))
      (when (and (not chain) (cdr commands))
        (setq chain (list :rest (cdr commands) :total (length commands)
                          :snapshot (unless run-snapshot (funcall incant-chain-snapshot-function (mapcar #'cdr commands)))
                          :answer incant--answer :run-snapshot run-snapshot)
              text (caar commands)))
      (when (and incant--chain (not (eq chain incant--chain)))
        (incant--end-chain incant--chain))
      (setq incant--chain nil incant--chain-next nil)
      (pcase-let* ((`(,words . ,cmd) (car commands))
                   (props (cond ((plist-get cmd :action) (incant--action (plist-get cmd :action)))
                                ((plist-get cmd :phony) '(:function incant--run-phony :history nil))
                                ((plist-get cmd :refused) '(:function incant--refuse :history nil))
                                (t (incant--command (plist-get cmd :command)))))
                   (rest (plist-get chain :rest)))
        (if (null cmd)
            (incant--report text (if (eq incant-state 'asleep) 'ignored 'rejected)
                             (unless (eq incant-state 'asleep) "not a command: %S") text)
          (let* ((incant-chain-snapshot (plist-get chain :snapshot))
                 (incant-run-snapshot (let ((snapshot (or run-snapshot (plist-get chain :run-snapshot))))
                                         (and (rassq snapshot incant--chain-snapshots) snapshot)))
                 (incant--chain-note (incant--chain-note chain))
                 (result (incant--run-parsed words cmd props)))
            (unless (and (plist-member props :history) (not (plist-get props :history)))
              ;; Also from a prompt, where no command loop would set it.
              (setq last-repeatable-command (plist-get props :command)
                    incant--spoken (cons (plist-get props :command) words)))
            (cond ((and rest (not (eq result 'failed))) (incant--run-next-of chain))
                  (chain (incant--end-chain chain))))
          (plist-get props :command))))))

(cl-defun incant--refuse (&key message &allow-other-keys)
  "Refuse a command whose words could not be read, saying MESSAGE."
  (user-error "%s" message))

(cl-defun incant--run-phony (&key rule words &allow-other-keys)
  "Run the user's phony RULE, said as WORDS, as phony evaluates it, as
one voice command.  An error in it refuses the command."
  (pcase-let ((`(,ast . ,grammar) (or (incant-grammar-parse-user rule words (incant-listening-vocabulary))
                                      (user-error "`%s' does not take \"%s\"" rule words))))
    (condition-case err
        (incant--record-changes (lambda () (incant-compat-evaluate-ast ast grammar)))
      (error (user-error "%s" (error-message-string err)))))
  nil)

(defvar incant--phony-evaluation-function #'phony-generate-event
  "`phony-ast-evaluation-function' before `incant-mode' set it.")

(defun incant--evaluate-phony (ast)
  "Run AST, from phony's own parse: an incant.el command as if heard, any
other as `incant--phony-evaluation-function' does."
  (if (incant-phony-template-p (incant-compat-ast-rule ast) (incant-compat-exported-grammar))
      (incant--run (string-join (seq-filter #'stringp (flatten-tree ast)) " "))
    (funcall incant--phony-evaluation-function ast)))

(defun incant--run-next-of (chain)
  "Queue CHAIN's next command before any other waiting voice command."
  (let ((next (list 'incant-say (car (car (plist-get chain :rest))) chain)))
    (if incant-loop--queued
        (incant-loop-next next)
      (setq next (cons (cadr next) chain)
            incant--queue (cons next incant--queue)))
    (setq incant--chain chain incant--chain-next next)))

(defun incant--run-parsed (text cmd props)
  "Run CMD, parsed from TEXT, whose definition has PROPS, and report it.
Return how it went, as `incant--dispatch' does."
  (let ((action (plist-get cmd :action))
        (incant-running-function (plist-get props :command)))
    (incant--dispatch text (lambda ()
                              (cond (action (funcall (or incant-action-function (user-error "no action %s" action))
                                                     action (cddr cmd)))
                                    (props (apply (plist-get props :function) (cddr cmd)))
                                    (t (user-error "no command %s" (plist-get cmd :command))))))))

(defun incant--dispatch (text fn)
  "Call FN for the command TEXT, report how it went and return that:
`executed', `ignored' or `failed'."
  (let ((result 'failed))
    (condition-case err
        (setq result (if (eq (funcall fn) 'ignored) 'ignored 'executed))
      (user-error (incant--report text 'failed "%s" (error-message-string err)))
      (quit (incant--report text 'failed)
            (signal (car err) (cdr err))))
    (unless (eq result 'failed) (incant--report text result))
    result))

(provide 'incant-actions)
;;; incant-actions.el ends here
