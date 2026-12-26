;;; incant-process.el --- Speech helper process -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Runs Incant, the speech engine, and speaks its protocol, JSON-RPC 2.0
;; framed as LSP's, through `jsonrpc.el'.  incant.el reaches Incant's
;; daemon through `incant connect', which starts it if none runs (on
;; macOS, Incant.app), so the models and grammars stay loaded across
;; Emacs restarts; with `incant-transport' `stdio' it runs
;; `incant stdio' as its own process.  incant.el sends each vocabulary it
;; listens with as a grammar, `setGrammar', and listens with it,
;; `setContext'; runtime slots that change, and the tags of the user's
;; rules said here, are sent alone, `updateGrammar'.
;; Recognized phrases come as requests, which incant.el answers once
;; their commands have run or been refused.  The helper hears the
;; sleep words and the wake phrase itself and reports its state.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'jsonrpc)
(require 'incant-grammar)
(require 'incant-actions)

(defconst incant-protocol-version 6)

(defconst incant-schema-version 2
  "The grammar schema incant.el sends.")

(defconst incant--helper-file
  (if (eq system-type 'darwin) "Incant.app/Contents/MacOS/incant" "incant")
  "Where incant is in a release archive: on macOS inside Incant.app, the
app the microphone permission is Incant's through.")

(defcustom incant-program (locate-user-emacs-file (concat "incant/" incant--helper-file))
  "Path to incant, the speech engine: by default the release
`incant-install-helper' unpacks into `user-emacs-directory'.  Set it
to run another, such as a build of Incant's source."
  :type 'file
  :group 'incant)

(defcustom incant-transport (if (memq system-type '(gnu/linux darwin)) 'daemon 'stdio)
  "How incant.el runs Incant.
`daemon': Incant's daemon, shared with other clients and kept running
across Emacs restarts, so its models and grammars stay loaded; incant.el
runs `incant connect', which starts it if none runs.  `stdio': a
process of this Emacs's own, `incant stdio', which exits with it.
Only Linux and macOS have `daemon' so far: Incant reads which program
a client is there only.  On macOS the daemon is Incant.app, which holds
the microphone permission itself; with `stdio' this Emacs's app does,
which many Emacs builds cannot hold, so `stdio' is not recommended on
macOS."
  :type '(choice (const daemon) (const stdio))
  :group 'incant)

(defcustom incant-args nil
  "Extra arguments for the helper, such as (\"-threads\" \"4\").
To change the model, run `incant model set' in a shell instead: it
swaps a running daemon's model with its clients connected.  A model or
mode flag here (-mode, -model, -dictation-model) overrides it, and
takes effect only once no other client is connected to the daemon."
  :type '(repeat string)
  :group 'incant)

(defvar incant--restart-pending nil
  "Non-nil when a setting waits for the recording to stop.")

(defun incant--set-and-restart (sym val)
  "Set option SYM to VAL, restarting a running helper if that changes it."
  (let ((changed (and (boundp sym) (not (equal (symbol-value sym) val)))))
    (set-default sym val)
    (when (and changed (fboundp 'incant-running-p) (incant-running-p))
      (if (bound-and-true-p incant--recording)
          (progn (setq incant--restart-pending t)
                 (message "incant: `%s' applies when the recording stops" sym))
        (incant--restart)))))

(defcustom incant-trailing-silence nil
  "Seconds of silence that end what you say, or nil for what the model needs.
That is 0.3 for Incant's default model.  A shorter wait runs commands
sooner, but a pause inside a command may cut it in two.  A streaming
model needs a longer one, 0.9 for the 480 ms model, and Incant warns of
a number too short for it.
Setting it with `setopt' restarts a running helper, once a recording of
a session stops.  A `-trailing-silence' in `incant-args' wins."
  :type '(choice (const :tag "What the model needs" nil) number)
  :set (lambda (sym val)
         (unless (or (null val) (and (numberp val) (> val 0)))
           (user-error "incant: `%s' must be nil or a number above 0, not %S" sym val))
         (incant--set-and-restart sym val))
  :group 'incant)

(defcustom incant-normalize-microphone t
  "Non-nil to bring a quiet or clipping microphone's speech to a normal level.
The recognizer gets wrong words from speech under about -30 dBFS or
over -10; this changes nothing for speech between.  Setting it with
`setopt' restarts a running helper, unless it is recording a session."
  :type 'boolean
  :set #'incant--set-and-restart
  :group 'incant)

(defcustom incant-explain-rejections nil
  "Non-nil to have the helper say, for speech that is no command, the
command it came closest to and the first word that did not fit, in
*incant-log*.  It costs the helper a walk of every command for each,
and the command named is among those heard when it is asked, which may
have changed since the speech."
  :type 'boolean
  :group 'incant)

(defcustom incant-start-timeout 30
  "Seconds to wait for the helper to report its vocabulary set."
  :type 'number
  :group 'incant)

(defcustom incant-log-max-size 1000000
  "Characters kept in *incant-log*; the oldest lines go first."
  :type 'natnum
  :group 'incant)

(defcustom incant-macos-check t
  "Non-nil to check on macOS that this Emacs can be granted the microphone."
  :type 'boolean
  :group 'incant)

(defvar incant--connection nil "The helper's `jsonrpc' connection.")
(defvar incant--sent nil
  "Alist from each vocabulary sent to (KEY GRAMMAR TAGS): its
`incant-grammar-protocol-key', the grammar sent for it, and the
tags that are on, `unsent' before any are.")
(defvar incant--grammars-sent nil
  "The vocabularies sent on this connection.  Incant may still hear one
whose `incant--sent' entry a refusal forgot; a phrase of any other is
refused.")
(defvar incant--context nil "The vocabulary the helper listens with.")
(defvar incant--sent-base nil
  "A list of the base change last sent, as `incant-grammar-base-change'
gives it, or nil before one is.")
(defvar incant--refused nil
  "What `incant--send-vocabulary' sent when the helper last refused a
request of it, (BASE VOCABULARY KEY): nothing is sent while it stays so,
as the helper would refuse it again.")
(defvar incant--listening nil "Non-nil once the helper listens with the first vocabulary.")
(defvar incant--muted nil "Non-nil while the helper's microphone is closed.")
(defvar incant--asked nil
  "The microphone's switches asked of the helper, an alist, until it
answers: its state, which says what they became, comes first.")
(defvar incant--held nil
  "Non-nil with push-to-talk: `hold' while the helper hears, `released'
while it does not.")
(defvar incant--approved t
  "Nil while Incant has not approved this Emacs, as its state last said.")
(defvar incant--sensitive nil
  "Non-nil while a password is read: what is heard stays out of the
log and recordings.")
(defvar incant-event-functions nil
  "Functions called with each message from the helper, as an alist of its
`method' and `params'.")

(defun incant--log (fmt &rest args)
  (with-current-buffer (get-buffer-create "*incant-log*")
    (goto-char (point-max))
    (insert (format-time-string "%T.%3N ") (apply #'format fmt args) "\n")
    (when (> (buffer-size) incant-log-max-size)
      (save-excursion
        (goto-char (- (point-max) incant-log-max-size))
        (forward-line 1)
        (delete-region (point-min) (point))))))

(defun incant--lines (proc chunk fn)
  "Call FN on each whole line PROC has sent, CHUNK being its newest output."
  (let ((pending (concat (process-get proc 'pending) chunk))
        (start 0)
        end)
    (while (setq end (string-search "\n" pending start))
      (funcall fn (substring pending start end))
      (setq start (1+ end)))
    (process-put proc 'pending (substring pending start))))

(defun incant-running-p ()
  (and incant--connection (jsonrpc-running-p incant--connection)))

(defun incant-status ()
  "One of `off', `starting', `muted', `asleep' or `awake'."
  (cond ((not (incant-running-p)) 'off)
        ((not incant--listening) 'starting)
        (incant--muted 'muted)
        (t incant-state)))

;;;; The connection

(defclass incant-connection (jsonrpc-process-connection)
  ((log :initarg :log :initform nil
        :documentation "Function called with each message's direction and text, or nil."))
  "A connection to the helper.  Messages are read as alists, and a
`phrase' request reaches the notification dispatcher with its id as
`answer' in its params, to be answered once its commands have run.")

(defun incant--alist (value)
  "VALUE, read by `jsonrpc' with objects as plists, with them as alists."
  (cond ((and (consp value) (keywordp (car value)))
         (cl-loop for (k v) on value by #'cddr
                  collect (cons (intern (substring (symbol-name k) 1)) (incant--alist v))))
        ((vectorp value) (vconcat (mapcar #'incant--alist value)))
        ((eq value :json-false) nil)
        (t value)))

(cl-defmethod jsonrpc-convert-from-endpoint ((conn incant-connection) remote)
  (let ((message (cl-call-next-method)))
    (when-let* ((log (slot-value conn 'log)))
      (funcall log "<-" (or (plist-get remote :jsonrpc-json) (prin1-to-string message))
               (plist-get message :method)))
    (dolist (key '(:params :result))
      (when (plist-member message key)
        (setq message (plist-put message key (incant--alist (plist-get message key))))))
    (when (and (equal (plist-get message :method) "phrase") (plist-get message :id))
      (let ((id (plist-get message :id)))
        (cl-remf message :id)
        (setq message (plist-put message :params (cons (cons 'answer id) (plist-get message :params))))))
    message))

(cl-defmethod jsonrpc-convert-to-endpoint ((conn incant-connection) message subtype)
  (when-let* ((log (slot-value conn 'log)))
    (funcall log "->" (format "%s %s%s" subtype (or (plist-get message :method) "")
                              (let ((params (plist-get message :params)))
                                (if (assq 'grammar params)
                                    (format " %s (grammar)" (alist-get 'name params))
                                  (let ((print-length 8)) (format " %S" (or params (plist-get message :id)))))))))
  (cl-call-next-method))

(defun incant-connect (name command &rest args)
  "A `incant-connection' to the helper run as COMMAND, named NAME.
ARGS are more initargs.  Its standard error goes to *incant-log*."
  (apply #'make-instance 'incant-connection
         :name name
         :process (make-process :name name
                                :command command
                                :connection-type 'pipe
                                :coding 'binary
                                :noquery t
                                :stderr (make-pipe-process :name (concat name "-stderr")
                                                           :noquery t
                                                           :filter #'incant--stderr-filter))
         (append (when (fboundp 'jsonrpc--events-buffer-config) '(:events-buffer-config (:size 0)))
                 args)))

(defun incant-initialize-params (&rest more)
  "The params of `initialize', and MORE."
  `((protocolVersion . ,incant-protocol-version)
    (schemaVersion . ,incant-schema-version)
    (clientName . "incant.el")
    ,@more))

(defun incant--request (method params &optional then refused)
  "Ask the helper METHOD with PARAMS, calling THEN with the result.  An
error is reported, after calling REFUSED with it.  The reply may take
as long as a first start's model download, so it has no deadline."
  (when (incant-running-p)
    (jsonrpc-async-request incant--connection method params
                           :success-fn (or then #'ignore)
                           :error-fn (lambda (err)
                                       (when refused (funcall refused err))
                                       (message "incant: helper refused %s: %s" method (plist-get err :message)))
                           :timeout nil)))

;;;; Sending

(defun incant--set (switches)
  "Ask the helper to set SWITCHES, an alist of the fields of `state'."
  (let* ((asked (cl-loop for (switch . value) in switches
                         when (memq switch '(muted pushToTalk held))
                         collect (cons switch (eq value t))))
         (answered (lambda (_)
                     ;; Not what was asked since.
                     (setq incant--asked (seq-remove (lambda (a) (memq a asked)) incant--asked)))))
    (setq incant--asked (append asked (seq-remove (lambda (a) (assq (car a) asked)) incant--asked)))
    (incant--request "set" switches answered answered)))

(defun incant--switch (switch)
  "Whether SWITCH, `muted', `pushToTalk' or `held', is on once the helper
has done what it was asked."
  (alist-get switch incant--asked
             (pcase switch
               ('muted incant--muted)
               ('pushToTalk (and incant--held t))
               ('held (eq incant--held 'hold)))))

(defun incant--changed-lists (old new)
  "The lists NEW, a grammar, changes from OLD when nothing else changed,
as an alist of (NAME . ENTRIES), or t when more changed."
  (let ((rest (lambda (g) (assq-delete-all 'lists (copy-alist g)))))
    (if (not (equal (funcall rest old) (funcall rest new)))
        t
      (let ((old-lists (alist-get 'lists old))
            (new-lists (alist-get 'lists new)))
        (if (not (equal (mapcar #'car old-lists) (mapcar #'car new-lists)))
            t
          (seq-remove (lambda (l) (equal (cdr l) (alist-get (car l) old-lists))) new-lists))))))

(defun incant--send-grammar (vocab refused)
  "Send VOCAB's grammar unless the helper has it as it is now: whole, or
only the runtime slots that changed and the tags on here, in one
`updateGrammar'.  REFUSED is called if the helper refuses it."
  (let* ((key (incant-grammar-protocol-key vocab))
         (sent (alist-get vocab incant--sent))
         (name (symbol-name vocab))
         (tags (incant-grammar-tags vocab))
         ;; Incant keeps a grammar's tags across connections.
         (tags-changed (not (equal tags (if sent (nth 2 sent) 'unsent))))
         (grammar (unless (equal key (car sent)) (incant-grammar-protocol-vocabulary vocab)))
         (lists (cond ((not grammar) nil)
                      (sent (incant--changed-lists (nth 1 sent) grammar))
                      (t t))))
    ;; Recorded before sending: a refusal read while sending forgets it.
    (setf (alist-get vocab incant--sent) (list key (or grammar (nth 1 sent)) tags))
    (cl-pushnew vocab incant--grammars-sent)
    (when (eq lists t)
      (incant--request "setGrammar" `((name . ,name) (grammar . ,grammar)) nil refused))
    (when (or (consp lists) tags-changed)
      (incant--request "updateGrammar"
                        `((name . ,name)
                          ,@(when (consp lists) `((lists . ,lists)))
                          ,@(when tags-changed `((tags . ,(vconcat tags)))))
                        nil refused))))

(defconst incant--taken-back -32003
  "The helper's error for a change taken back with an earlier one that it
could not build: the change itself may be sent again.")

(defun incant--forget-refused (state err)
  "The helper refused, with ERR, a request sent in STATE: it forgets the
changes waiting with it, so everything goes again, whole: soon when the
change was only taken back with another, else once STATE changes."
  (if (eql (plist-get err :code) incant--taken-back)
      (incant--send-again)
    (setq incant--sent nil
          incant--context nil
          incant--sent-base nil
          incant--refused state)))

(defun incant--send-again ()
  "Forget what was sent and refused, and send it all again, whole, soon."
  (setq incant--sent nil
        incant--context nil
        incant--sent-base nil
        incant--refused nil)
  (run-at-time 0 nil (lambda () (when (incant-running-p) (incant--send-vocabulary)))))

(defun incant-context-vocabulary ()
  "The vocabulary the helper listens with awake: asleep it hears only the
wake phrase, whatever it is."
  (let ((incant-state 'awake)) (incant-listening-vocabulary)))

(defun incant--send-vocabulary (&optional force)
  "Give the helper the vocabulary incant.el listens with now in the
selected window's buffer, if it changed.  FORCE sends it even while a
chain waits."
  ;; The helper's messages are handled in a temporary buffer.
  (with-current-buffer (window-buffer (selected-window))
    (incant--update-slots)
    (let* ((base (incant-grammar-base-change))
           (vocab (incant-context-vocabulary))
           (state (list base vocab (incant-grammar-protocol-key vocab)))
           (refused (lambda (err) (incant--forget-refused state err))))
      (unless (equal state incant--refused)
        (unless (equal (list base) incant--sent-base)
          (setq incant--sent-base (list base))
          (incant--request "setBase" `((change . ,(or base (make-hash-table)))) nil refused))
        ;; A chain is heard with one vocabulary.
        (when (or force (not (incant--chain-waiting-p)))
          (incant--send-grammar vocab refused)
          (unless (eq vocab incant--context)
            (setq incant--context vocab)
            (incant--request "setContext" `((grammars . ,(vector (symbol-name vocab))))
                              (lambda (_)
                                (unless incant--listening
                                  (setq incant--listening t)
                                  (message "incant: listening")
                                  (force-mode-line-update t)))
                              refused)))))))

(defcustom incant-warm-count 3
  "How many recognizers the helper builds ahead, while Emacs is idle, for
the other speech modes, once one was used, and the vocabularies the
command set's `:slot-candidates' may hear next, so the first command
after either is heard at once.  Each costs
memory and a build of 0.4 to 1 s, several seconds for mixed mode's."
  :type 'natnum
  :group 'incant)

(defvar incant--warm-timer nil)

(defvar incant--warmed nil
  "(VOCABULARY TICK TABLES) of the last warming, so each is done once.")

(defun incant--warm ()
  "Have the helper build, without switching to them, up to
`incant-warm-count' vocabularies: first those of the other speech modes
once one was used, since speech follows a switch to one at once, then
those the command set may hear next.  The idle timer `incant--start'
sets runs it."
  (if (not (incant-running-p))
      (when (timerp incant--warm-timer)
        (cancel-timer incant--warm-timer)
        (setq incant--warm-timer nil))
    (when incant--listening
      (with-current-buffer (window-buffer (selected-window))
        (let* ((vocab (incant-context-vocabulary))
               (modes (take incant-warm-count (incant--warm-modes)))
               (candidates (take (- incant-warm-count (length modes)) (incant--warm-candidates)))
               (key (list vocab incant-grammar--runtime-tick modes candidates)))
          (unless (equal incant--warmed key)
            (setq incant--warmed key)
            (let ((names (append (mapcar #'incant--warm-mode modes)
                                 (seq-map-indexed (lambda (candidate i) (incant--warm-one vocab candidate i))
                                                  candidates))))
              (when names
                (incant--request "warmContext"
                                  `((contexts . ,(vconcat (mapcar #'vector names)))))))))))))

(defun incant--warm-modes ()
  "The vocabularies of the speech modes not heard now, once one was used
and when the helper can dictate."
  (when (and incant--speech-modes-used incant-dictation-available)
    (let ((now (incant-context-vocabulary)))
      (delete now (delete-dups
                   (mapcar (lambda (mode) (let ((incant-speech-mode mode)) (incant-context-vocabulary)))
                           '(dictation mixed command)))))))

(defun incant--warm-mode (vocab)
  "Send the helper VOCAB under its own name, so a switch to it sends
nothing new, and return the name."
  (incant--send-grammar vocab (lambda (_) (setf (alist-get vocab incant--sent nil t) nil)))
  (symbol-name vocab))

(defun incant--warm-candidates ()
  "What may be heard here next: the slots the command set's
:slot-candidates gives, each an alist of (SLOT . WORDS)."
  (when-let* ((candidates (plist-get incant-command-set--running :slot-candidates)))
    (with-demoted-errors "incant: :slot-candidates: %S"
      (with-current-buffer (window-buffer (selected-window)) (funcall candidates)))))

(defun incant--warm-one (vocab slots i)
  "Send the helper VOCAB as heard with SLOTS filled, as the grammar named
for VOCAB and I, and return its name."
  (let* ((name (format "%s~%d" vocab i))
         (incant-grammar--runtime-slots (append slots incant-grammar--runtime-slots)))
    (incant--request "setGrammar" `((name . ,name) (grammar . ,(incant-grammar-protocol-vocabulary vocab))))
    name))

(defvar incant--engine-asleep nil
  "Whether the helper, as it last said, is asleep.")

(defun incant--on-state-change (state)
  (when (incant-running-p)
    (unless (eq (eq state 'asleep) incant--engine-asleep)
      (setq incant--engine-asleep (eq state 'asleep))
      (incant--set `((asleep . ,(or incant--engine-asleep :json-false)))))
    (incant--send-vocabulary)))

(defun incant--on-grammar-change ()
  (when (incant-running-p) (incant--send-vocabulary)))

(add-hook 'incant-grammar-change-hook #'incant--on-grammar-change)

(defun incant--after-command ()
  "Send the vocabulary if the command changed it: another buffer or window,
a major or minor mode, a parser, a forced language, then the replies
to the phrases it ran."
  (when (incant-running-p)
    (incant--send-vocabulary)
    (incant--send-replies)))

(defvar incant--buffer-timer nil
  "The timer that sends the vocabulary after a buffer change, or nil.")

(defun incant--on-buffer-change (&optional frame)
  "Send the vocabulary soon: another buffer or window of FRAME, or another
major mode in the selected window's buffer, needs no command, as when
emacsclient opens a file."
  (when (and (incant-running-p)
             (not incant--buffer-timer)
             (or frame (eq (current-buffer) (window-buffer (selected-window)))))
    (setq incant--buffer-timer
          (run-at-time 0 nil (lambda ()
                               (setq incant--buffer-timer nil)
                               (when (incant-running-p) (incant--send-vocabulary)))))))

(defun incant--follow-buffers (on)
  "Send the vocabulary as the selected buffer changes, or stop if not ON."
  (let ((change (if on #'add-hook #'remove-hook)))
    (funcall change 'post-command-hook #'incant--after-command)
    (dolist (hook '(window-buffer-change-functions window-selection-change-functions
                    after-change-major-mode-hook))
      (funcall change hook #'incant--on-buffer-change))))

;;;; Receiving

(defun incant--stderr-filter (proc chunk)
  (incant--lines proc chunk (lambda (line) (incant--log "stderr %s" line))))

(defvar incant--phrases nil "Phrases heard and not run yet, oldest first.")
(defvar incant--running-phrases nil)

(defun incant--notification (_conn method params)
  "Handle METHOD, a notification or a phrase to answer, with PARAMS."
  (let ((method (if (symbolp method) (symbol-name method) method)))
    (run-hook-with-args 'incant-event-functions `((method . ,method) (params . ,params)))
    (let-alist params
      (pcase method
        ("phrase"
         (setq incant--phrases (append incant--phrases (list params)))
         (run-at-time 0 nil #'incant--run-phrases))
        ("state" (incant--engine-state params))
        ("rejected" (when (and incant-explain-rejections (not incant--sensitive) (length> .text 0))
                      (incant--explain-rejection .text)))
        ("audioLevel" (incant--report-level params))
        ("log"
         (if (equal .level "info")
             (message "incant: Incant: %s" .message)
           (message "incant: helper %s%s: %s%s" .level (if .code (format " %s" .code) "") .message
                    (if (and (equal .code "model_unavailable") (string-search "incant model add" .message))
                        "; M-x incant-setup-models runs it from Emacs"
                      ""))))))))

(defun incant--log-message (direction text &optional method)
  "Log a message to or from the helper, TEXT, in DIRECTION, without the
words heard while a password is read.  METHOD is a received message's."
  (incant--log "%s %s" direction
                (if (and incant--sensitive (member method '("phrase" "partial" "rejected")))
                    (format "%s (words not logged: a password is read)" method)
                  text)))

;;;; Rejections

(defun incant--explain-rejection (text)
  "Log the command TEXT, speech that was no command, came closest to."
  (incant--request "parse" `((text . ,text))
                    (lambda (result)
                      (let-alist result
                        (when .closest
                          (incant--log "%S came closest to %s of %s: %d words matched%s"
                                        text .closest.id .closest.grammar .closest.matched
                                        (if .closest.unfitted (format ", %S did not fit" .closest.unfitted) "")))))))

;;;; Focus

(defvar incant--focused 'unknown
  "Whether an Emacs frame had focus when incant.el last told Incant.")

(defun incant--send-focus ()
  "Tell Incant whether this Emacs has focus, so the commands heard are
its own while it has: `after-focus-change-function' runs it.  Another
client, such as one for the whole computer, says when another program
has focus.  A terminal frame that cannot tell (`unknown') says nothing."
  (when-let* ((states (delq 'unknown (mapcar #'frame-focus-state (frame-list)))))
    (let ((focused (and (memq t states) t)))
      (unless (eq focused incant--focused)
        (setq incant--focused focused)
        (when (incant-running-p)
          (incant--set `((focused . ,(or focused :json-false)))))))))

;;;; Sensitive input

(defun incant--send-sensitive ()
  "Tell Incant whether a password is read, so it keeps what it hears out
of its log, its observers and recordings.  `read-passwd-mode-hook' runs
it; a prompt in a terminal (`term', `vterm') it cannot tell apart."
  (let ((on (and (bound-and-true-p read-passwd-mode) t)))
    (setq incant--sensitive on)
    (run-hook-with-args 'incant-event-functions `((method . "sensitive") (params . ((on . ,on)))))
    (when (incant-running-p)
      (incant--set `((sensitive . ,(or on :json-false)))))))

(defconst incant--kept-snapshots 8
  "The most utterances whose screen incant.el keeps: a chain another client
drops never sends incant.el its last phrase.")

(defun incant--run-snapshot-for (chain place runs)
  "The screen a phrase of utterance CHAIN, at PLACE of RUNS, names: as it
was at incant.el's first phrase of it, when the utterance's commands are
several clients'.  It is kept until its last phrase is answered."
  (when (and chain (> runs 1))
    (if-let* ((kept (assq chain incant--chain-snapshots)))
        (cdr kept)
      (when (< (1+ place) runs)
        (let ((snapshot (with-current-buffer (window-buffer (selected-window))
                          (incant--snapshot :screen-snapshot))))
          (push (cons chain snapshot) incant--chain-snapshots)
          (dolist (old (nthcdr incant--kept-snapshots incant--chain-snapshots))
            (incant--release-chain (car old)))
          snapshot)))))

(defun incant--release-chain (chain)
  "Forget the screen kept for utterance CHAIN."
  (when-let* ((kept (assq chain incant--chain-snapshots)))
    (incant-release-snapshot (cdr kept))
    (setq incant--chain-snapshots (delq kept incant--chain-snapshots))))

(defun incant--run-phrases ()
  "Run the phrases heard, in order.  They run outside the process filter,
where a command could not wait for another process's output."
  (unless incant--running-phrases
    (let ((incant--running-phrases t))
      (while incant--phrases
        (let-alist (pop incant--phrases)
          (let ((answer (when .answer (list .answer (max 1 (length .commands))
                                            ;; Its snapshot goes with the utterance's last phrase or a refusal.
                                            (and .chain (cons .chain (>= (1+ (or .place 0)) (or .runs 1)))))))
                (unsent (incant--unsent-grammar .commands))
                (snapshot (incant--run-snapshot-for .chain (or .place 0) (or .runs 1))))
            (cond
             (unsent
              (incant--log "refused a phrase of grammar %S, which incant.el never sent" unsent)
              (incant--answer answer 'rejected (format "incant.el sent no grammar %s" unsent)))
             ((incant--stale-p .commands)
              (incant--log "dropped %S, heard before incant.el listened otherwise"
                            (if incant--sensitive "(words not logged)" .text))
              (incant--answer answer 'rejected "dropped: heard before incant.el listened otherwise"))
             ;; No commands leaves the parse to incant.el.
             (t (incant-execute .text (and (length> .commands 0) (incant-parse-lists .commands))
                                 answer snapshot)))))))))

(defun incant--unsent-grammar (commands)
  "The name of a grammar one of COMMANDS comes from that incant.el never
sent, or nil: incant.el runs only what it sent."
  (seq-some (lambda (c)
              (let ((grammar (alist-get 'grammar (alist-get 'command c))))
                (and grammar (not (equal grammar ""))
                     (not (seq-some (lambda (sent) (equal grammar (symbol-name sent))) incant--grammars-sent))
                     grammar)))
            commands))

(defun incant--stale-p (commands)
  "Whether COMMANDS, a phrase's, were heard before incant.el went to sleep
or listened with another vocabulary since."
  (or (eq incant-state 'asleep)
      (seq-some (lambda (c)
                  (let ((grammar (alist-get 'grammar (alist-get 'command c))))
                    (and grammar (not (equal grammar "")) incant--context
                         (not (equal grammar (symbol-name incant--context))))))
                commands)))

(defun incant--request-dispatcher (_conn method _params)
  (if (eq method 'ping)
      '(:alive t)
    (jsonrpc-error :code -32601 :message (format "incant.el answers no %s" method))))

(defun incant--engine-state (state &optional starting)
  "Take the helper's STATE, as its `state' notification says it.
STARTING, from `initialize', keeps incant.el's sleep, which it has asked
the helper for."
  (let-alist state
    (setq incant--muted .muted
          incant--held (and .pushToTalk (if .held 'hold 'released)))
    (when (and (seq-contains-p .changed "owner") (not (eq .owner t)))
      (message "incant: another Emacs took over speech; M-x incant-off, then M-x incant-on, takes it back"))
    (unless (eq (eq .approved t) incant--approved)
      (setq incant--approved (eq .approved t))
      ;; What Incant refused before is taken now.
      (when (and incant--approved (not starting))
        (incant--send-again))
      (message (if incant--approved "incant: Incant approved this Emacs"
                 "incant: Incant has not approved this Emacs: run `incant allow' in a shell")))
    (when (seq-contains-p .changed "capabilities")
      ;; A daemon swapped its model (incant model set).
      (setq incant-dictation-available (eq .capabilities.dictation t)))
    (unless starting
      (setq incant--engine-asleep (eq .asleep t))
      (incant-set-state (if incant--engine-asleep 'asleep 'awake)))
    (force-mode-line-update t)))

(defun incant--answer (answer result message)
  "Answer the helper's phrase ANSWER, (ID REMAINING (CHAIN . LAST)), once
its commands have run: refused at the first that is RESULT `failed' or
`rejected', saying MESSAGE."
  (when (and (car answer) (incant-running-p))
    (let ((id (car answer))
          (chain (nth 2 answer)))
      (cond ((memq result '(failed rejected))
             (setcar answer nil)
             (when chain (incant--release-chain (car chain)))
             (incant--reply :id id :error `(:code 1 :message ,(or message (symbol-name result)))))
            ((<= (cl-decf (cadr answer)) 0)
             (setcar answer nil)
             (when (cdr chain) (incant--release-chain (car chain)))
             (incant--reply :id id :result nil))))))

(defvar incant--replies nil
  "Replies to phrases, held until the vocabulary their commands changed is sent.")

(defun incant--reply (&rest reply)
  "Send REPLY once the command it answers has run: the helper hears what
follows it with the vocabulary sent before."
  (unless incant--replies
    (run-at-time 0 nil #'incant--send-replies))
  (setq incant--replies (append incant--replies (list reply))))

(defun incant--send-replies ()
  (when incant--replies
    (let ((replies incant--replies))
      (setq incant--replies nil)
      (when (incant-running-p)
        (incant--send-vocabulary)
        (dolist (reply replies)
          (apply #'jsonrpc-connection-send incant--connection reply))))))

(setq incant--answer-function #'incant--answer)

;;;; Microphone level

(defvar incant--level-requested nil
  "Non-nil while `incant-check-microphone' waits for its report.")

(defvar incant--level-timeout 15
  "Seconds `incant-check-microphone' waits for its report.")

(defconst incant--level-advice
  '(("clipping" . "it clips: lower the input volume")
    ("quiet" . "speech is quiet: raise the input volume or move closer")
    ("noisy" . "the background is loud next to speech: move closer or use another microphone")
    ("no_speech" . "it heard no speech")))

(defun incant-check-microphone ()
  "Measure the microphone over the next five seconds, while you speak.
The helper also measures its first five seconds when it starts, and
reports only problems then."
  (interactive)
  (unless (incant-running-p) (user-error "incant.el is off"))
  (let ((token (list 'check)))
    (setq incant--level-requested token)
    (incant--request "checkAudio" nil)
    (run-at-time incant--level-timeout nil
                 (lambda ()
                   (when (eq incant--level-requested token)
                     (setq incant--level-requested nil)
                     (message "incant: the microphone check got too little audio; see *incant-log*")))))
  (message "incant: measuring the microphone; say something for five seconds"))

(defun incant--report-level (level)
  (let-alist level
    (let* ((requested (and .requested incant--level-requested))
           (problems (if requested
                         (append .problems nil)
                       (remove "no_speech" (append .problems nil))))
           (advice (mapconcat (lambda (p) (alist-get p incant--level-advice p nil #'equal))
                              problems "; ")))
      (cond (requested
             (setq incant--level-requested nil)
             (message "incant: microphone speech %s dBFS, noise %s dBFS: %s"
                      .speechDb .noiseDb (if problems advice "fine")))
            (problems
             (message "incant: microphone: %s (M-x incant-check-microphone measures again)"
                      advice))))))

;;;; Microphone, mute and push-to-talk

(defun incant--running-or-error ()
  (unless (incant-running-p) (user-error "incant.el is off")))

(defun incant-mute ()
  "Close the microphone until `incant-unmute': nothing is heard, not even
the wake phrase."
  (interactive)
  (incant--running-or-error)
  (incant--set '((muted . t))))

(defun incant-unmute ()
  "Open the microphone `incant-mute' closed."
  (interactive)
  (incant--running-or-error)
  (incant--set '((muted . :json-false))))

(defun incant-toggle-mute ()
  "Close the microphone, or open it again."
  (interactive)
  (if (incant--switch 'muted) (incant-unmute) (incant-mute)))

(defun incant-hold ()
  "Push to talk: hear from now until `incant-release'.  Once held, the
helper hears only while held, until `incant-listen-always'."
  (interactive)
  (incant--running-or-error)
  (incant--set '((pushToTalk . t) (held . t))))

(defun incant-release ()
  "Stop hearing, ending what was said at once."
  (interactive)
  (incant--running-or-error)
  (incant--set '((held . :json-false))))

(defun incant-listen-always ()
  "Hear without holding again, after `incant-hold'."
  (interactive)
  (incant--running-or-error)
  (incant--set '((pushToTalk . :json-false))))

(defun incant-select-microphone ()
  "Choose the microphone the helper listens to.  The helper keeps the
choice, for every later start."
  (interactive)
  (incant--running-or-error)
  (let-alist (incant--alist (jsonrpc-request incant--connection "listMicrophones" nil))
    (let* ((default "System default")
           (names (cons default (mapcar (lambda (d) (alist-get 'name d)) .devices)))
           (choice (completing-read (format "Microphone (now %s): " (if (equal .chosen "") default .chosen))
                                    names nil t)))
      (incant--request "setMicrophone" `((id . ,(if (equal choice default) "" choice)))
                        (lambda (_) (message "incant: listening to %s" choice))))))

(defvar incant--missing-key-message)

(defun incant--on-shutdown (conn)
  (let ((proc (jsonrpc--process conn)))
    (incant--log "process exited: %s %s" (process-status proc) (process-exit-status proc))
    (when (and (eq conn incant--connection) (not (process-get proc 'stopping)))
      (if (and (eq (process-status proc) 'signal) (eql (process-exit-status proc) 6)
               (incant--app-lacks-mic-key-p))
          (message "%s; see *incant-log*" incant--missing-key-message)
        (message "incant: helper exited unexpectedly (status %s); see *incant-log*"
                 (process-exit-status proc))))
    (when (eq conn incant--connection)
      (mapc #'incant--release-chain (mapcar #'car incant--chain-snapshots))
      (setq incant--connection nil incant--listening nil incant--sent nil incant--grammars-sent nil
            incant--context nil incant--phrases nil
            incant--sent-base nil incant--refused nil incant--level-requested nil incant--muted nil incant--held nil
            incant--asked nil incant--restart-pending nil incant-dictation-available t))
    (force-mode-line-update t)))

;;;; macOS microphone permission

;; macOS grants the microphone to the app responsible for the helper:
;; GUI Emacs, or the terminal running Emacs.  An app whose Info.plist lacks
;; the usage key gets the helper killed with SIGABRT, without a prompt.

(defconst incant--mic-key "NSMicrophoneUsageDescription")

(defconst incant--missing-key-message
  "incant: this Emacs.app cannot ask for the microphone: its Info.plist \
lacks NSMicrophoneUsageDescription.  Use emacs-plus, or Emacs in a terminal; \
see the README's macOS section")

(defun incant--app-info-plist ()
  "The Info.plist of the app bundle Emacs runs from, or nil."
  (let ((dir (directory-file-name invocation-directory)))
    (while (and dir (not (string-suffix-p ".app" dir)))
      (let ((up (directory-file-name (file-name-directory dir))))
        (setq dir (unless (equal up dir) up))))
    (when dir (expand-file-name "Contents/Info.plist" dir))))

(defun incant--plist-has-mic-key (file)
  ;; A binary plist stores its keys as plain ASCII too.
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (search-forward incant--mic-key nil t)))

(defun incant--app-lacks-mic-key-p ()
  "Non-nil in GUI Emacs on macOS whose Info.plist lacks the microphone key."
  (and (eq system-type 'darwin) (not (daemonp)) initial-window-system
       (let ((plist (incant--app-info-plist)))
         (and plist (file-readable-p plist) (not (incant--plist-has-mic-key plist))))))

(defun incant--macos-check ()
  "Refuse to start where macOS cannot grant the helper the microphone."
  (when (and (eq system-type 'darwin) (eq incant-transport 'stdio) incant-macos-check)
    (cond
     ((and (daemonp) (not (getenv "TERM")))
      (user-error "incant: an Emacs daemon started by launchd has no app to hold \
the microphone permission; start the daemon from a terminal, or use GUI Emacs \
(set `incant-macos-check' to nil to try anyway)"))
     ((incant--app-lacks-mic-key-p)
      (user-error "%s (set `incant-macos-check' to nil to try anyway)"
                  incant--missing-key-message))
     ((and (not (daemonp)) initial-window-system))
     (t
      (message "incant: macOS will ask to give the microphone to your terminal, \
which lets every program run from it record")))))

;;;; Commands

(defun incant--start ()
  (when (eq system-type 'windows-nt)
    (user-error "incant: Incant runs on Linux and macOS, not Windows"))
  (when (and (eq incant-transport 'daemon) (not (memq system-type '(gnu/linux darwin))))
    (user-error "incant: Incant's daemon runs on Linux and macOS only so far; set `incant-transport' to `stdio'"))
  (unless (file-executable-p incant-program)
    (user-error "incant: helper not found at %s; M-x incant-install-helper downloads it"
                incant-program))
  (when (and (eq system-type 'darwin) (eq incant-transport 'daemon)
             (not (string-match-p "\\.app/Contents/MacOS/[^/]+\\'" (file-truename incant-program))))
    (user-error "incant: on macOS Incant's daemon is Incant.app, and %s is not in one; M-x incant-install-helper installs it, or set `incant-transport' to `stdio'"
                incant-program))
  (incant--macos-check)
  (setq incant--listening nil incant--sent nil incant--grammars-sent nil incant--context nil
        incant--sent-base nil incant--refused nil incant--replies nil
        incant--warmed nil incant--muted nil incant--held nil incant--asked nil incant--engine-asleep nil incant--approved t
        incant--restart-pending nil)
  (incant-set-state 'awake)
  (unless (timerp incant--warm-timer)
    (setq incant--warm-timer (run-with-idle-timer 2 t #'incant--warm)))
  (setq incant--connection
        (incant-connect "incant"
                         `(,incant-program
                           ,(if (eq incant-transport 'daemon) "connect" "stdio")
                           ,@(when incant-trailing-silence
                               (list "-trailing-silence" (number-to-string incant-trailing-silence)))
                           ,@(unless incant-normalize-microphone '("-front-end" "none"))
                           ,@incant-args)
                         :log #'incant--log-message
                         :notification-dispatcher #'incant--notification
                         :request-dispatcher #'incant--request-dispatcher
                         :on-shutdown #'incant--on-shutdown))
  (let ((conn incant--connection))
    (jsonrpc-async-request
     conn "initialize"
     (incant-initialize-params '(role . "owner"))
     :success-fn (lambda (result)
                   (let-alist result
                     (setq incant-dictation-available (eq .capabilities.dictation t))
                     (when (eq conn incant--connection)
                       (incant--engine-state .state t)
                       (when (bound-and-true-p read-passwd-mode) (incant--send-sensitive))
                       (setq incant--focused 'unknown)
                       (incant--send-focus)
                       (incant--send-vocabulary t))))
     :error-fn (lambda (err)
                 (message "incant: the helper refused to start: %s; stopping it" (plist-get err :message))
                 (when (eq conn incant--connection) (incant--stop t)))
     :timeout incant-start-timeout
     :timeout-fn (lambda ()
                   (message "incant: the helper did not answer; if it is old, M-x incant-install-helper updates it")))))

(defun incant--restart ()
  "Restart the helper, keeping its sleep, mute and push-to-talk."
  (let ((state incant-state)
        (muted (incant--switch 'muted))
        (push-to-talk (incant--switch 'pushToTalk))
        (held (incant--switch 'held)))
    (incant--stop)
    (incant--start)
    ;; Now, not once the helper answers: before the vocabulary, so
    ;; nothing is heard between, and before what the user does next.
    (when muted (incant--set '((muted . t))))
    (when push-to-talk (incant--set `((pushToTalk . t) (held . ,(or held :json-false)))))
    (incant-set-state state)))

(defun incant--stop (&optional no-wait)
  "Stop the helper, killing it if it is still alive after 2 s: leave
Incant's daemon, which keeps running for the next start, or ask a
process of incant.el's own to shut down.  With NO-WAIT, as from inside the
process filter, return at once."
  (when (incant-running-p)
    (let* ((conn incant--connection)
           (proc (jsonrpc--process conn)))
      (process-put proc 'stopping t)
      (if (member "connect" (process-command proc))
          (ignore-errors (process-send-eof proc))
        (ignore-errors (jsonrpc-async-request conn "shutdown" nil :success-fn #'ignore :error-fn #'ignore
                                              :timeout-fn #'ignore)))
      (if no-wait
          (run-at-time 2 nil (lambda () (when (process-live-p proc) (delete-process proc))))
        (with-timeout (2 (delete-process proc))
          (while (process-live-p proc)
            (accept-process-output proc 0.05)))
        ;; The sentinel cleans up when Emacs next reads process output.
        (accept-process-output nil 0)))))

(provide 'incant-process)

;;; incant-process.el ends here
