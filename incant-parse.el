;;; incant-parse.el --- Commands the helper parses -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; The helper parses each phrase into commands: for each, the template
;; it matched, its parts and values, and the meanings the vocabulary
;; gives them.  This reads them into the plists the dispatch runs, as
;; the command set takes them.  Words
;; typed rather than heard are parsed by a helper of their own, started
;; with -parse-only, which loads no model and opens no microphone.  The
;; helper hears the sleep words and the wake phrase itself; a parse of
;; them is read as the commands that sleep and wake here.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'incant-grammar)
(require 'incant-phony)

;;;; Reading commands

(defun incant-parse--literal (said)
  "The literal SAID stands for, as `incant-spoken-forms' renames it."
  (or (cdr (assoc said (incant-grammar-literals))) said))

(defvar incant-provider-checks nil
  "Alist of (INTERFACE . PREDICATE): a command set's check of the value a
user's provider of its INTERFACE, a phony interface the vocabulary says,
gives.  A provider whose value fails it is left out, with a warning.")

(defvar incant-parse--heard-in 'awake
  "The vocabulary the command being read was heard in.")

(defun incant-parse--provider-value (provider words)
  "The value the user's PROVIDER, a rule's name, gives for WORDS, a
string, or a `user-error' when it does not say them or fails."
  (pcase-let ((`(,ast . ,grammar) (or (incant-grammar-parse-user provider words incant-parse--heard-in)
                                      (user-error "`%s' does not say \"%s\"" provider words))))
    (condition-case err
        (incant-compat-evaluate-ast ast grammar)
      (error (user-error "%s" (error-message-string err))))))

(defun incant-parse-provided (value)
  "The value a user's provider gave, if VALUE, a reader's binding's, is
one, else nil."
  (and (eq (car-safe value) :provided) (cdr value)))

(defun incant-parse-value (ref value &optional words)
  "VALUE of a capture of the list or rule REF, said as WORDS, as a command
set's reader takes it: a rule's as its bindings, a base list's entry as
the value the base gives it, however it was said, any other as it is,
and a user's provider's as (:provided . ITS-VALUE), which
`incant-parse-provided' reads.  A provider's that is no longer REF's,
heard in a grammar sent before it changed, is a `user-error'."
  (let ((table (pcase ref
                 ("letter" 'letters)
                 ("ordinal" 'ordinals)
                 ((or "zero" "unit" "teen" "tens" "digit") 'numbers)))
        (id (and (consp value) (alist-get 'id value)))
        (provided (and (consp value) (alist-get 'id value)
                       (equal (alist-get 'id value) (cadr (assoc ref incant-grammar--user-providers)))
                       (intern (alist-get 'id value)))))
    (when (and id (not provided)
               (eq (incant-compat-rule-type (incant-phony-symbol ref) (incant-phony-grammar)) 'interface))
      (user-error "`%s' no longer provides `%s'" id (incant-phony-symbol ref)))
    (cond
     (provided
      (let ((given (incant-parse--provider-value provided words))
            (check (alist-get (incant-phony-symbol ref) incant-provider-checks)))
        (when (and check (not (funcall check given)))
          (user-error "`%s' gives %S, which incant.el cannot use" provided given))
        (cons :provided given)))
     ((and (consp value) (assq 'alt value))
      (incant-parse--bindings (alist-get 'parts value) (alist-get 'values value)))
     (table
      (if (and (eq table 'numbers) (stringp value)) (string-to-number value) value))
     (t value))))

(defun incant-parse--bindings (parts values)
  "PARTS of a parse, with the captures' VALUES, as bindings in spoken
order: (REF . VALUE) for each capture of the list or rule REF, a rule's
VALUE its own bindings, and (\"{LITERAL}\" . LITERAL) for each literal,
a said optional's in its place."
  (mapcan (lambda (part)
            (let-alist part
              (cond
               (.literal (let ((literal (incant-parse--literal .literal)))
                           (list (cons (format "{%s}" literal) literal))))
               ((eq .optional t) (incant-parse--bindings .parts values))
               (.capture
                (list (cons .ref (incant-parse-value .ref (alist-get (intern .capture) values) .words)))))))
          parts))

(defun incant-parse-captures (parts)
  "The captures of PARTS at their own level, a said optional's in its
place, as an alist from each capture's name to its part."
  (mapcan (lambda (part)
            (let-alist part
              (cond ((eq .optional t) (incant-parse-captures .parts))
                    (.capture (list (cons .capture part))))))
          parts))

(defun incant-parse--read (command)
  "COMMAND as a command set's `:run' takes it, after the action or command
it names: each field as a keyword and its capture's value, then
:captures, each capture of its own level as (NAME REF . VALUE), and
:meanings, as the helper gave them.  Base values are as the base gives
them: a letter's character, a number's or ordinal's integer."
  (let-alist command
    (let ((captures (mapcar (pcase-lambda (`(,name . ,part))
                              (cons name (cons (alist-get 'ref part)
                                               (incant-parse-value (alist-get 'ref part)
                                                                   (alist-get (intern name) .values)
                                                                   (alist-get 'words part)))))
                            (incant-parse-captures .parts))))
      (append (mapcan (pcase-lambda (`(,field . ,capture))
                        (list (intern (format ":%s" field)) (cddr (assoc capture captures))))
                      .meanings.fields)
              (list :captures captures :meanings .meanings)))))

(defun incant-parse-command (said)
  "The command SAID, one of a parse's commands: ((words . WORDS) (command
. COMMAND)), as (WORDS . PLIST), PLIST nil when it means nothing.  A
user's phony rule is (:phony t :rule RULE :words WORDS), and a command
whose words cannot be read is (:refused t
:message MESSAGE).  Otherwise COMMAND's meanings say what it is: (:action
A . READ) when they name an action A, else (:command C . READ), C the
words that name it, such as \"scratch that\" or \"scroll up\".  READ is
what `incant-parse--read' gives: (:command \"scroll up\" :count 3)."
  (let-alist said
    (cons .words
          (condition-case err
              (incant-parse--meaning .words .command)
            (user-error (list :refused t :message (error-message-string err)))))))

(defun incant-parse--meaning (words command)
  "The plist COMMAND, said as WORDS, is read as, as for `incant-parse-command'."
  (let-alist command
    (let ((incant-parse--heard-in (if (member .grammar '(nil "")) 'awake (intern .grammar))))
      (cond
       ((when-let* ((rule (car (cl-rassoc-if (lambda (templates) (member .id templates))
                                             (incant-grammar--user-active incant-parse--heard-in)))))
          (list :phony t :rule rule :words words)))
       ;; The helper's drop phrase is no grammar's.
       ((and (equal .id "drop") (not .grammar)) (list :drop t))
       (.meanings.action (cons :action (cons .meanings.action (incant-parse--read command))))
       (.meanings.command (cons :command (cons .meanings.command (incant-parse--read command))))))))

(defun incant-parse-lists (value)
  "VALUE, read from JSON with arrays as vectors, with them as lists."
  (cond ((vectorp value) (mapcar #'incant-parse-lists value))
        ((consp value) (cons (incant-parse-lists (car value)) (incant-parse-lists (cdr value))))
        (t value)))

(defun incant-parse-commands (said)
  "The commands SAID, a parse's, as `incant-parse-command' reads each,
or nil when one of them means nothing."
  (let ((commands (mapcar #'incant-parse-command said)))
    (unless (memq nil (mapcar #'cdr commands))
      commands)))

;;;; The parser

(defvar incant-parse--connection nil
  "The helper that parses typed words, a `incant-connection'.")

(defvar incant-parse--sent nil
  "Alist from each vocabulary to (KEY TAGS): the `incant-grammar-protocol-key'
of the grammar last sent for it, or the grammar itself when it was
given, and the tags last on in it.")

(defvar incant-parse--base nil
  "A list of the base change last sent, or nil before one is.")

(defvar incant-parse-timeout 10
  "Seconds to wait for the parser's answer.")

(defvar incant-parse-program nil
  "The program that parses typed words, or nil for `incant-program'.")

(defvar incant-program)
(declare-function incant-connect "incant-process")
(declare-function incant-initialize-params "incant-process")

(defun incant-parse--program ()
  "The program that parses typed words, or nil when it is not installed."
  (let ((program (or incant-parse-program incant-program)))
    (and program (file-executable-p program) program)))

(defun incant-parse--refused (&optional why)
  (when incant-parse--connection
    (ignore-errors (delete-process (jsonrpc--process incant-parse--connection))))
  (setq incant-parse--connection nil)
  (user-error "incant: the helper could not parse typed words%s; if it is old, M-x incant-install-helper updates it"
              (if why (format " (%s)" why) "")))

(defun incant-parse--start ()
  "Start the parser if it is not running."
  (unless (and incant-parse--connection (jsonrpc-running-p incant-parse--connection))
    (let ((program (or (incant-parse--program)
                       (user-error "incant: the helper that parses typed words is not at %s; M-x incant-install-helper downloads it"
                                   (or incant-parse-program incant-program)))))
      (require 'incant-process)
      (setq incant-parse--sent nil
            incant-parse--base nil
            incant-parse--connection (incant-connect "incant-parse" (list program "stdio" "-parse-only")))
      (let ((result (condition-case err
                        (jsonrpc-request incant-parse--connection "initialize" (incant-initialize-params)
                                         :timeout incant-parse-timeout)
                      (jsonrpc-error (incant-parse--refused (alist-get 'jsonrpc-error-message (cdr err)))))))
        (unless (eq (alist-get 'parseOnly (alist-get 'capabilities result)) t)
          (incant-parse--refused "it is not a parser"))))))

(defun incant-parse--send (method params)
  "Send METHOD with PARAMS, whose answer the next parse waits behind."
  (jsonrpc-async-request incant-parse--connection method params
                         :success-fn #'ignore
                         :error-fn (lambda (err)
                                     ;; A refused grammar is sent again with the next parse.
                                     (setq incant-parse--sent nil)
                                     (message "incant: parser refused %s: %s" method (plist-get err :message)))
                         :timeout-fn #'ignore))

(defun incant-parse--vocabulary (vocabulary &optional grammar)
  "Give the parser the base change and VOCABULARY's grammar, or GRAMMAR,
each if it changed since it was last sent, every tag of a GRAMMAR on.  A
grammar is heard with the base it was sent after, so a changed base
sends each grammar again."
  (let ((base (incant-grammar-base-change)))
    (unless (equal (list base) incant-parse--base)
      (incant-parse--send "setBase" `((change . ,(or base (make-hash-table)))))
      (setq incant-parse--base (list base) incant-parse--sent nil)))
  (unless (eq vocabulary 'asleep)
    (let ((key (or grammar (incant-grammar-protocol-key vocabulary)))
          (tags (if grammar (incant-grammar-every-tag grammar) (incant-grammar-tags vocabulary)))
          (sent (alist-get vocabulary incant-parse--sent))
          (name (symbol-name vocabulary)))
      (unless (equal key (car sent))
        (incant-parse--send "setGrammar" `((name . ,name)
                                            (grammar . ,(or grammar (incant-grammar-protocol-vocabulary vocabulary))))))
      (unless (and sent (equal tags (cadr sent)))
        (incant-parse--send "updateGrammar" `((name . ,name) (tags . ,(vconcat tags)))))
      (setf (alist-get vocabulary incant-parse--sent) (list key tags)))))

(defun incant-parse--state-command (id words)
  "The command the helper's state change ID, said as WORDS, runs here."
  `((words . ,words) (command (id . ,id) (meanings (command . ,(if (equal id "sleep") "sleep now" id))))))

(defun incant-parse--answer (result text)
  "The commands RESULT, a parse's, says TEXT means, the sleep words and
the wake phrase as the commands that sleep and wake here, or nil."
  (let-alist result
    (let ((commands (incant-parse-lists .commands)))
      (cond (.wake (list (incant-parse--state-command "wake" (incant-phony-normalize text))))
            (.sleep (append commands
                            (list (incant-parse--state-command
                                   "sleep" (incant-phony-normalize (incant-grammar--spoken "sleep now"))))))
            (t commands)))))

(defun incant-parse--results (texts vocabulary &optional grammar)
  "The helper's results of parsing each of TEXTS in VOCABULARY, a result
it refused as (error . MESSAGE).  GRAMMAR, when given, is VOCABULARY's.
In `asleep' only the wake phrase is heard."
  (incant-parse--start)
  (incant-parse--vocabulary vocabulary grammar)
  (let* ((results (make-vector (length texts) 'unanswered))
         (conn incant-parse--connection)
         (deadline (+ (float-time) incant-parse-timeout)))
    (seq-do-indexed
     (lambda (text i)
       (jsonrpc-async-request conn "parse"
                              (if (eq vocabulary 'asleep)
                                  `((text . ,text) (asleep . t))
                                `((text . ,text) (grammars . ,(vector (symbol-name vocabulary)))))
                              :success-fn (lambda (result) (aset results i result))
                              :error-fn (lambda (err) (aset results i (cons 'error (plist-get err :message))))
                              :timeout-fn #'ignore))
     texts)
    (while (and (eq (aref results (1- (length results))) 'unanswered)
                (jsonrpc-running-p conn)
                (< (float-time) deadline))
      (accept-process-output (jsonrpc--process conn) 0.05 nil t))
    (unless (jsonrpc-running-p conn) (incant-parse--refused "it exited"))
    (when (memq 'unanswered (append results nil))
      (error "incant: the parser did not answer"))
    (append results nil)))

(defun incant-parse--ask (texts vocabulary &optional grammar)
  "The answers to parsing each of TEXTS in VOCABULARY, each the commands
of its parse as the helper sends them, or nil.  GRAMMAR, when given, is
VOCABULARY's.  In `asleep' only the wake phrase is heard."
  (when texts
    (cl-mapcar (lambda (result text)
                 (pcase result
                   (`(error . ,message) (error "incant: the parser could not parse: %s" message))
                   (_ (incant-parse--answer result text))))
               (incant-parse--results texts vocabulary grammar)
               texts)))

(defun incant-parse-said (text vocabulary)
  "The commands of TEXT, parsed by the helper in VOCABULARY, as it sends
them, or nil."
  (car (incant-parse--ask (list text) vocabulary)))

(defun incant-parse-chain (text vocabulary)
  "Parse TEXT as one or more commands in VOCABULARY, or return nil.
Return a list of (WORDS . COMMAND): each command's own words, and the
command as `incant-parse-command' reads it."
  (incant-parse-commands (incant-parse-said text vocabulary)))

(defun incant-parse (text vocabulary)
  "Parse TEXT as a complete command in VOCABULARY, or return nil.  The
command is as `incant-parse-command' reads it; in a chain the commands
after the first follow as :then COMMANDS."
  (when-let* ((chain (incant-parse-chain text vocabulary)))
    (append (cdar chain) (when (cdr chain) (list :then (mapcar #'cdr (cdr chain)))))))

;;;; Overlaps with the user's rules

;; A user's command that takes the same words as one of the command
;; set's runs instead of it (`incant-grammar--parse-order').
;; `incant lint' finds the phrases they share.

(defconst incant-grammar--placeholder "xyzzy"
  "A word no vocabulary has, said for free words in a phrase.")

(defun incant-parse--phrase (nodes rules slots)
  "A phrase of the template NODES as (WORDS), or nil when none can be
said: optional parts left out, a rule's first alternative that can be
said, a slot's first entry.  RULES and SLOTS are alists of
alternatives' nodes and of words."
  (let ((parts (mapcar (lambda (node) (incant-parse--node-phrase node rules slots)) nodes)))
    (when (seq-every-p #'identity parts)
      (list (mapcan (lambda (part) (copy-sequence (car part))) parts)))))

(defun incant-parse--node-phrase (node rules slots)
  "A phrase of the template NODE, as `incant-parse--phrase' gives one."
  (pcase node
    (`(:word ,word) (list (list word)))
    (`(:literal ,literal) (list (split-string (incant-grammar--spoken literal))))
    (`(:optional ,_) (list nil))
    (`(:repeat ,inner) (incant-parse--node-phrase inner rules slots))
    ((or '(:slot "text") '(:slot "word")) (list (list incant-grammar--placeholder)))
    (`(:slot ,name)
     (if-let* ((alternatives (cdr (assoc name rules))))
         (seq-some (lambda (a) (incant-parse--phrase a rules slots)) alternatives)
       (when-let* ((entry (cadr (assoc name slots))))
         (list (split-string (incant-grammar--spoken entry))))))))

(defun incant-parse--own-grammar ()
  "The command set's awake vocabulary, as the helper is sent it, without
the user's rules and the templates said alone."
  (let* ((incant-grammar--user-commands nil)
         (grammar (copy-alist (incant-grammar-protocol-vocabulary 'awake))))
    (setf (alist-get 'templates grammar)
          (vconcat (seq-remove (lambda (template) (equal (alist-get 'chain template) "alone"))
                               (alist-get 'templates grammar))))
    grammar))

(defun incant-parse--own-command (phrase)
  "The action or command PHRASE is in the command set's awake
vocabulary, or nil."
  (when-let* ((said (car (incant-parse--ask (list phrase) 'incant-own (incant-parse--own-grammar))))
              (command (and (null (cdr said)) (cdr (incant-parse-command (car said))))))
    (or (plist-get command :action) (plist-get command :command))))

(defun incant-parse--lint-grammar (commands)
  "The awake vocabulary, as the helper is sent it, without the
templates said alone, and with the user's rules COMMANDS, as
`incant-phony-user-rules' gives them, in place of those said: each of
their templates first, its id \"<user N>\" for its place in them."
  (let* ((state (incant-grammar--user-state commands nil))
         (incant-grammar--user-commands (nth 0 state))
         ;; The user's providers stay, and what they use.
         (incant-grammar--user-rules (append (nth 1 state) incant-grammar--user-rules))
         (incant-grammar--user-slots (append (nth 2 state) incant-grammar--user-slots))
         (incant-grammar--user-marks (nth 3 state))
         (grammar (copy-alist (incant-grammar-protocol-vocabulary 'awake)))
         (sent (alist-get 'templates grammar))
         (own (incant-grammar--own-templates 'awake))
         (n -1))
    (setf (alist-get 'templates grammar)
          (vconcat (mapcan (lambda (c)
                             (mapcar (lambda (template)
                                       (let ((said (copy-alist (seq-find (lambda (s) (equal (alist-get 'id s) template)) sent))))
                                         (setf (alist-get 'id said) (format "<user %d>" (cl-incf n)))
                                         said))
                                     (cdr c)))
                           incant-grammar--user-commands)
                   (seq-filter (lambda (s) (and (member (alist-get 'id s) own)
                                                (not (equal (alist-get 'chain s) "alone"))))
                               sent)))
    grammar))

(defvar incant-parse--lint-cache nil
  "(KEY . OVERLAPS): the last overlaps found, as
`incant-parse-user-overlaps' gives them, and the grammar and base they
were found in.")

(defvar incant-parse--linting nil
  "The `incant lint' process finding overlaps, while it runs.")

(defun incant-parse--overlaps (warnings ids rules)
  "From `incant lint''s WARNINGS of templates IDS, each of the user's
RULES, (RULE PHRASE TEMPLATE) for each rule's first phrase shared with
a template of the command set's."
  (let (found)
    (dolist (warning warnings)
      (let-alist warning
        (let ((user (seq-find (lambda (id) (member id ids)) .templates))
              (own (seq-find (lambda (id) (not (member id ids))) .templates)))
          (when (and (equal .kind "shared") user own)
            (let ((rule (nth (seq-position ids user) rules)))
              (unless (assq rule found)
                (push (list rule .phrase own) found)))))))
    (nreverse found)))

(defun incant-parse-user-overlaps (commands callback)
  "Call CALLBACK with what the user's rules COMMANDS, as
`incant-phony-user-rules' gives them, share with the command set's: a
list of (RULE PHRASE NAME), a phrase of RULE that the command set says
as its action or command NAME, with as few free words.  `incant lint'
finds them while Emacs runs on, so CALLBACK may run later; asked again
meanwhile, the first lint is stopped and its CALLBACK never runs."
  (let* ((rules (mapcan (lambda (c) (mapcar (lambda (_) (car c)) (plist-get (cdr c) :templates))) commands))
         (ids (seq-map-indexed (lambda (_ i) (format "<user %d>" i)) rules))
         (grammar (and ids (incant-parse--lint-grammar commands)))
         (base (incant-grammar-base-change))
         (key (list grammar base)))
    (when (process-live-p incant-parse--linting)
      (delete-process incant-parse--linting))
    (cond ((null ids) (funcall callback nil))
          ((equal key (car incant-parse--lint-cache)) (funcall callback (cdr incant-parse--lint-cache)))
          (t
           (let ((proc (make-process
                        :name "incant-lint" :buffer (generate-new-buffer " *incant-lint*")
                        :connection-type 'pipe :noquery t
                        :stderr (with-current-buffer (get-buffer-create " *incant-lint-stderr*")
                                  (erase-buffer)
                                  (current-buffer))
                        :command (append (list (incant-parse--program) "lint" "-json"
                                               "-templates" (string-join ids ","))
                                         (and base (list "-base" (json-serialize base :false-object :json-false)))
                                         '("-"))
                        :sentinel
                        (lambda (proc _)
                          (unless (process-live-p proc)
                            (when (eq proc incant-parse--linting)
                              (setq incant-parse--linting nil))
                            (let ((out (with-current-buffer (process-buffer proc) (buffer-string))))
                              (kill-buffer (process-buffer proc))
                              (cond ((not (eq (process-status proc) 'exit)))
                                    ((/= (process-exit-status proc) 0)
                                     (message "incant: incant lint failed: %s"
                                              (with-current-buffer " *incant-lint-stderr*"
                                                (string-trim (buffer-string)))))
                                    (t
                                     (let ((overlaps
                                            (mapcar (pcase-lambda (`(,rule ,phrase ,own))
                                                      (list rule phrase (or (incant-parse--own-command phrase) own)))
                                                    (incant-parse--overlaps
                                                     (json-parse-string out :object-type 'alist :array-type 'list)
                                                     ids rules))))
                                       (setq incant-parse--lint-cache (cons key overlaps))
                                       (funcall callback overlaps))))))))))
             (setq incant-parse--linting proc)
             (process-send-string proc (json-serialize grammar :null-object nil :false-object :json-false))
             (process-send-eof proc))))))

(defun incant-parse-provider-refusal (interface export)
  "Why incant.el leaves out the user's provider of INTERFACE, EXPORT as
`incant-phony-user-providers' gives it, or nil: it refers to INTERFACE
itself, or for a phrase of its it fails or gives a value the command
set's check refuses, whatever modes are on."
  (let ((provider (plist-get export :provider))
        (check (alist-get interface incant-provider-checks)))
    (if (incant-grammar-refers-p export (incant-phony--name interface))
        (format "`%s' refers to `%s' itself" provider interface)
      (let* ((rules (mapcar (lambda (r) (cons (car r) (mapcar #'incant-grammar--parse-template (cdr r))))
                            (append (let ((incant-grammar--user-rules nil) (incant-grammar--user-providers nil))
                                      (incant-grammar-rules 'awake))
                                    (plist-get export :rules))))
           (slots (append (let ((incant-grammar--user-slots nil)) (incant-grammar-slots))
                          (mapcar (lambda (d) (cons (incant-phony-user-slot d) (mapcar #'car (phony-dictionary-alist d))))
                                  (plist-get export :dictionaries))))
           (words (car (seq-some (lambda (alternative)
                                   (incant-parse--phrase (incant-grammar--parse-template alternative) rules slots))
                                 (plist-get export :alternatives))))
           (phrase (string-join words " ")))
      (condition-case err
          (let ((value (let ((global-minor-modes (append (incant-compat-modes (incant-compat-grammar))
                                                         global-minor-modes)))
                         (incant-parse--provider-value provider phrase))))
            (unless (or (not check) (funcall check value))
              (format "`%s' gives %S for \"%s\", not what `%s' takes" provider value phrase interface)))
        (error (format "`%s' fails on \"%s\": %s" provider phrase (error-message-string err))))))))

(defun incant-parse-provider-warnings (grammar)
  "Warnings of the user's providers in GRAMMAR, phony's, of the
vocabulary's interfaces that incant.el leaves out."
  (seq-keep (pcase-lambda (`(,interface . ,export))
              (when-let* ((reason (or (plist-get export :unsayable)
                                      (incant-parse-provider-refusal interface export))))
                (format "incant.el leaves out `%s': %s" (plist-get export :provider) reason)))
            (incant-phony-user-providers grammar)))

(defun incant-parse-user-warnings (grammar &optional commands)
  "Warnings of the user's rules of GRAMMAR, COMMANDS as
`incant-grammar-user-rules' gives them, that incant.el leaves out, and
of entries of their dictionaries never heard."
  (let ((commands (or commands (incant-grammar-user-rules grammar))))
    (append (incant-phony-left-out grammar commands)
            (incant-parse-provider-warnings grammar)
            (incant-grammar-dictionary-warnings commands))))

(defun incant-parse-user-overlap-warnings (commands callback)
  "Call CALLBACK with warnings of the user's rules COMMANDS, as
`incant-grammar-user-rules' gives them, that take the words of a
command set's command, which they then replace, as
`incant-parse-user-overlaps' finds them: none while the helper is not
installed."
  (if (incant-parse--program)
      (incant-parse-user-overlaps
       (seq-filter (lambda (c) (plist-get (cdr c) :templates)) commands)
       (lambda (overlaps)
         (funcall callback
                  (mapcar (pcase-lambda (`(,rule ,phrase ,name))
                            (format "`%s' takes the words of the command set's `%s', \"%s\", and runs instead of it"
                                    rule name phrase))
                          overlaps))))
    (funcall callback nil)))

(provide 'incant-parse)

;;; incant-parse.el ends here
