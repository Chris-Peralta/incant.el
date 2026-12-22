;;; incant-grammar.el --- Command grammar for incant.el -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Builds the vocabulary the helper is sent from the command set's
;; phony definitions, with its words and meanings.  A user's phony rule
;; is parsed with phony, from the words the helper gives it.  No buffer
;; access.

;;; Code:

(require 'json)
(require 'subr-x)
(require 'cl-lib)
(require 'incant-phony)

(defgroup incant nil "Voice editing." :group 'editing)

(defconst incant-grammar--lisp-dir
  (file-name-directory (or load-file-name buffer-file-name)))

(defcustom incant-wake-phrase nil
  "Wake phrase, or nil to use the vocabulary's."
  :type '(choice (const nil) string)
  :group 'incant)

(defcustom incant-optional-separator nil
  "Whether a one-word command may join a chain without \"then\".
By default a command said in one word, or after \"over\", joins a chain
only after \"then\".  t lets it join without, `required' keeps the
default, and nil leaves it to Incant's config (`incant base separator
optional'), which either value overrides.  t makes Incant mishear more:
about 1 in 300 commands said with \"then\", and up to 1 in 50 of some
kinds, mostly as a one-word command added or dropped (\"take pit\"
heard as \"take pit go back\")."
  :type '(choice (const :tag "As Incant's config says" nil)
                 (const :tag "Optional" t)
                 (const :tag "Required" required))
  :group 'incant)

(defvar incant-grammar--cache nil
  "List of `incant-grammar--definitions', the vocabulary alist and its
meanings as the helper is sent them.")

(defun incant-grammar--definitions ()
  "A value that is `equal' while the vocabulary's definitions, its
dictionaries' entries and the phony modules enabled stay the same."
  (list incant-compat-definitions-tick (incant-compat-enabled-modules)
        (incant-compat-dictionaries-state)))

(defun incant-grammar--build ()
  "Build the vocabulary again if a definition changed since."
  (unless (equal (car incant-grammar--cache) (incant-grammar--definitions))
    (let ((json (incant-phony-vocabulary-json (incant-phony-grammar))))
      (setq incant-grammar--cache
            (list (incant-grammar--definitions)
                  (json-parse-string json :object-type 'alist :array-type 'list)
                  ;; The roles are for the target reader alone.
                  (assq-delete-all 'roles (alist-get 'meanings (json-parse-string json :object-type 'alist))))))))

(defun incant-grammar-vocabulary ()
  "The vocabulary of the phony definitions as an alist, shaped as
`json-parse-string' reads grammar/vocabulary.json, which is written
from the same definitions.  Built again when a definition changes."
  (incant-grammar--build)
  (nth 1 incant-grammar--cache))

(defun incant-grammar--sent-meanings ()
  "The meanings the helper is sent, for `json-serialize'."
  (incant-grammar--build)
  (nth 2 incant-grammar--cache))

(defvar incant-grammar--word-slots nil
  "Cons of the vocabulary and a table from each word of its slots to
their names.")

(defun incant-grammar-word-slots (word)
  "The slots of the vocabulary file whose lists hold WORD, as symbols."
  (let ((vocab (incant-grammar-vocabulary)))
    (unless (eq (car incant-grammar--word-slots) vocab)
      (let ((table (make-hash-table :test #'equal)))
        (pcase-dolist (`(,slot . ,words) (alist-get 'slots vocab))
          (dolist (w words) (push slot (gethash w table))))
        (setq incant-grammar--word-slots (cons vocab table))))
    (gethash word (cdr incant-grammar--word-slots))))

(defun incant-grammar--get (&rest path)
  (let ((v (incant-grammar-vocabulary)))
    (dolist (k path v)
      (setq v (alist-get k v)))))

(defun incant-grammar-wake-phrase ()
  (incant-phony-normalize (or incant-wake-phrase (incant-grammar--get 'wake 'phrase))))

(defvar incant-grammar--runtime-slots nil
  "Alist of (NAME-STRING . WORDS) for slots filled at runtime, such as \"emacs\".")

(defvar incant-grammar--runtime-tick 0
  "Incremented whenever a runtime slot changes.")

(defvar incant-grammar-change-hook nil
  "Hook run after a runtime slot or the user's active rules change.")

(defun incant-grammar-set-runtime-slot (name words)
  "Fill slot NAME (a string) with WORDS, overriding the vocabulary file."
  (setf (alist-get name incant-grammar--runtime-slots nil nil #'equal) words)
  (setq incant-grammar--runtime-tick (1+ incant-grammar--runtime-tick))
  (run-hooks 'incant-grammar-change-hook))

(defcustom incant-spoken-forms nil
  "Alist of (ENTRY . SPOKEN): say SPOKEN for a word or phrase from the
vocabulary's word lists (letters, actions, commands, scopes, colors,
symbols...), as Cursorless's spoken form files.  Joining words such as
\"at\" and \"with\" keep their words.  For example, (\"air\" .
\"alpha\") makes the letter a \"alpha\", (\"start of\" . \"beginning
of\") renames the modifier and (\"scratch that\" . \"undo that\") the
command.  An entry in several lists is renamed in each.  Renaming leading
words renames them in every longer entry too: (\"split\" . \"window\")
makes \"split right\" \"window right\"."
  :type '(alist :key-type string :value-type string)
  :group 'incant
  :initialize #'custom-initialize-default
  :set (lambda (symbol value)
         (set-default symbol value)
         (setq incant-grammar--runtime-tick (1+ incant-grammar--runtime-tick))
         (run-hooks 'incant-grammar-change-hook)))

(defun incant-grammar--spoken (entry)
  "How ENTRY, a word list entry, is said, after `incant-spoken-forms',
whose spoken forms are taken as Incant writes them."
  (or (when-let* ((to (alist-get entry incant-spoken-forms nil nil #'equal)))
        (incant-phony-normalize to))
      (seq-some (pcase-lambda (`(,from . ,to))
                  (and (string-prefix-p (concat from " ") entry)
                       (concat (incant-phony-normalize to) (substring entry (length from)))))
                incant-spoken-forms)
      entry))

(defvar incant-grammar--user-commands nil
  "Alist of (RULE . TEMPLATES): the user's phony rules said in the awake
vocabulary where they are interactive.")

(defvar incant-grammar--user-rules nil
  "Alist of (NAME-STRING . ALTERNATIVES): the rules the user's rules and
providers use.")

(defvar incant-grammar--user-slots nil
  "Alist of (NAME-STRING . WORDS): the dictionaries the user's rules say.")

(defvar incant-grammar--user-marks nil
  "Alist of (TEMPLATE . MARK): the chain mark of each template of the
user's rules anchored by phony, \"start\", \"end\" or \"alone\".")

(defvar incant-grammar--user-providers nil
  "Alist of (NAME-STRING ID . ALTERNATIVES): the vocabulary's rules whose
interface a user's provider replaces, ID naming the provider.")

(defun incant-grammar--user-state (commands providers)
  "What `incant-grammar-set-user-commands' sets for COMMANDS and
PROVIDERS: a list of the values of `incant-grammar--user-commands',
`incant-grammar--user-rules', `incant-grammar--user-slots',
`incant-grammar--user-marks' and `incant-grammar--user-providers'."
  (let ((of (lambda (key) (delete-dups (mapcan (lambda (c) (copy-sequence (plist-get (cdr c) key)))
                                               (append commands providers))))))
    (list (mapcar (lambda (c) (cons (car c) (plist-get (cdr c) :templates))) commands)
          (funcall of :rules)
          (mapcar (lambda (dictionary)
                    (cons (incant-phony-user-slot dictionary)
                          (delete "" (delete-dups (mapcar (lambda (entry) (incant-phony-normalize (car entry)))
                                                          (phony-dictionary-alist dictionary))))))
                  (funcall of :dictionaries))
          (mapcan (lambda (c)
                    (when-let* ((mark (pcase (plist-get (cdr c) :anchors)
                                        ('(t . t) "alone") ('(t . nil) "start") ('(nil . t) "end"))))
                      (mapcar (lambda (template) (cons template mark)) (plist-get (cdr c) :templates))))
                  commands)
          (mapcar (pcase-lambda (`(,interface . ,export))
                    (cl-list* (incant-phony--name interface)
                              (symbol-name (plist-get export :provider))
                              (plist-get export :alternatives)))
                  providers))))

(defun incant-grammar-set-user-commands (commands &optional providers)
  "Say the user's phony rules COMMANDS, an alist of (RULE . EXPORT) as
`incant-phony-user-rules' gives them, in the awake vocabulary, with the
words their dictionaries have now.  PROVIDERS, an alist of (INTERFACE
. EXPORT) as `incant-phony-user-providers' gives them, replace the
vocabulary's rules for those interfaces."
  (let ((state (incant-grammar--user-state commands providers)))
    (unless (equal state (list incant-grammar--user-commands incant-grammar--user-rules incant-grammar--user-slots
                               incant-grammar--user-marks incant-grammar--user-providers))
      (setq incant-grammar--user-commands (nth 0 state)
            incant-grammar--user-rules (nth 1 state)
            incant-grammar--user-slots (nth 2 state)
            incant-grammar--user-marks (nth 3 state)
            incant-grammar--user-providers (nth 4 state)
            incant-grammar--runtime-tick (1+ incant-grammar--runtime-tick))
      (run-hooks 'incant-grammar-change-hook))))

(defun incant-grammar-slots ()
  "Slots as an alist of (NAME-STRING . WORDS).  A copy has the words of
its original unless it was filled at runtime.  The dictionaries of the
user's rules follow."
  (let ((slots (mapcar (lambda (s)
                         (let ((name (symbol-name (car s))))
                           (cons name (cdr (or (assoc name incant-grammar--runtime-slots) s)))))
                       (incant-grammar--get 'slots))))
    (append slots
            (mapcar (pcase-lambda (`(,copy . ,original))
                      (let ((name (symbol-name copy)))
                        (cons name (cdr (or (assoc name incant-grammar--runtime-slots)
                                            (assoc original slots))))))
                    (incant-grammar--get 'copies))
            incant-grammar--user-slots)))

(defun incant-grammar-unset-runtime-slots (names)
  "Give the slots NAMES, strings, their words from the vocabulary file again."
  (setq incant-grammar--runtime-slots
        (seq-remove (lambda (s) (member (car s) names)) incant-grammar--runtime-slots)
        incant-grammar--runtime-tick (1+ incant-grammar--runtime-tick))
  (run-hooks 'incant-grammar-change-hook))

(defun incant-grammar--parts (vocabulary)
  "The vocabularies VOCABULARY is made of: its mix, or itself."
  (or (mapcar #'intern (alist-get vocabulary (incant-grammar--get 'mixes)))
      (list vocabulary)))

(defun incant-grammar-chained-p (vocabulary)
  "Whether an utterance in VOCABULARY may be several commands."
  (member (symbol-name vocabulary) (incant-grammar--get 'chain 'vocabularies)))

(defun incant-grammar-chain-ends ()
  "The templates that end a chain."
  (incant-grammar--get 'chain 'ends))

;;;; Templates

(defun incant-grammar--tokenize (template)
  "TEMPLATE's words, brackets, <slots> and {literals}, a literal's words
joined by single spaces.  Slots keep their case, as Incant has them."
  (let ((start 0) tokens)
    (while (string-match "{\\([^}]*\\)}\\|[][]\\|[^][{} \t\n]+" template start)
      (setq start (match-end 0))
      (push (if (match-beginning 1)
                (concat "{" (incant-phony-normalize (match-string 1 template)) "}")
              (let ((token (match-string 0 template)))
                (if (string-prefix-p "<" token) token (downcase token))))
            tokens))
    (nreverse tokens)))

(defun incant-grammar--parse-seq (tokens)
  "Parse TOKENS into nodes.  Return (NODES . REST)."
  (let (nodes)
    (while (and tokens (not (equal (car tokens) "]")))
      (let ((tok (pop tokens)))
        (cond
         ((equal tok "[")
          (pcase-let ((`(,inner . ,rest) (incant-grammar--parse-seq tokens)))
            (unless (equal (car rest) "]")
              (error "Unclosed [ in template"))
            (push (list :optional inner) nodes)
            (setq tokens (cdr rest))))
         ((string-match "\\`\\(.+\\)\\+\\'" tok)
          (push (list :repeat (car (car (incant-grammar--parse-seq (list (match-string 1 tok)))))) nodes))
         ((string-match "\\`<\\(.+\\)>\\'" tok)
          (push (list :slot (match-string 1 tok)) nodes))
         ((string-match "\\`{\\(.+\\)}\\'" tok)
          (push (list :literal (match-string 1 tok)) nodes))
         (t (push (list :word tok) nodes)))))
    (cons (nreverse nodes) tokens)))

(defun incant-grammar--parse-template (template)
  (pcase-let ((`(,nodes . ,rest) (incant-grammar--parse-seq (incant-grammar--tokenize template))))
    (when rest (error "Unexpected %S in template %S" (car rest) template))
    nodes))

(defun incant-grammar-rules (vocabulary)
  "Rules of VOCABULARY as an alist of (NAME-STRING . ALTERNATIVES), a
user's provider's in place of its interface's.  The rules the user's
rules and providers use follow."
  (let (rules)
    (dolist (part (incant-grammar--parts vocabulary))
      (dolist (r (alist-get part (incant-grammar--get 'rules)))
        (let ((name (symbol-name (car r))))
          (unless (assoc name rules)
            (push (cons name (if-let* ((provided (assoc name incant-grammar--user-providers)))
                                 (cddr provided)
                               (cdr r)))
                  rules)))))
    (append (nreverse rules) incant-grammar--user-rules)))

;;; Parsing user rules with phony

(defvar incant-grammar--synced nil
  "The grammar `incant-grammar--parse-grammar' last gave and what its
dictionaries were made from.")

(defun incant-grammar--parse-grammar ()
  "The grammar a user's rule is parsed in, its vocabulary's dictionaries
holding the slots' words as said now.  The definitions keep theirs,
which the export reads."
  (incant-grammar-vocabulary)
  (let* ((modules (incant-phony-modules))
         (grammar (incant-compat-grammar modules t))
         (user (mapcan (pcase-lambda (`(,slot . ,_))
                         (let ((dictionary (incant-phony-user-dictionary slot)))
                           (when (incant-compat-dictionary-generation dictionary)
                             (list (cons dictionary (phony-dictionary-alist dictionary))))))
                       incant-grammar--user-slots))
         (key (list modules (car incant-grammar--cache) incant-grammar--runtime-tick
                    incant-spoken-forms (and modules (incant-grammar-wake-phrase)) user)))
    (unless (and (eq grammar (car incant-grammar--synced)) (equal key (cdr incant-grammar--synced)))
      (cl-flet ((set (name alist)
                  (when (and (incant-compat-defined-p name grammar)
                             (eq (incant-compat-rule-type name grammar) 'dictionary))
                    (incant-compat-set-dictionary name alist grammar))))
        (when modules
          (pcase-dolist (`(,name . ,entries) (incant-grammar-slots))
            (set (incant-phony-symbol name)
                 (mapcar (lambda (entry)
                           (cons (incant-phony-normalize (incant-grammar--spoken entry)) entry))
                         entries)))
          (let ((wake (incant-grammar-wake-phrase)))
            (set (incant-phony-symbol "wake") (list (cons wake wake))))
          (dolist (name (incant-compat-rule-names grammar))
            (when-let* ((literal (plist-get (incant-compat-rule-properties name grammar) :literal)))
              (set name (list (cons (incant-phony-normalize (incant-grammar--spoken literal)) literal))))))
        (pcase-dolist (`(,dictionary . ,alist) user)
          (when (eq (incant-compat-rule-type dictionary grammar) 'dictionary)
            (incant-compat-set-dictionary
             dictionary (mapcar (pcase-lambda (`(,words . ,value)) (cons (incant-phony-normalize words) value))
                                alist)
             grammar))))
      (setq incant-grammar--synced (cons grammar key)))
    grammar))

(defun incant-grammar--modes (vocabulary grammar)
  "The modes under which phony parses VOCABULARY's rules in GRAMMAR: its
parts' and the versions of rules whose first part it has."
  (let ((parts (and incant-phony--set (incant-grammar--parts vocabulary))))
    (append
     (when (and parts (incant-grammar-chained-p vocabulary)) (list (incant-phony-chain-mode)))
     (mapcar #'incant-phony-part-mode parts)
     (seq-keep
      (lambda (name)
        (when (and (incant-compat-defined-p name grammar) (eq (incant-compat-rule-type name grammar) 'open))
          (let ((versions (incant-compat-rule-alternatives name grammar)))
            (seq-some (lambda (part)
                        (car (memq (intern (format "%s@%s" name part)) versions)))
                      parts))))
      (incant-compat-rule-names grammar)))))

(defun incant-grammar-parse-user (rule words vocabulary)
  "The AST of WORDS, a string, said as the user's phony RULE in
VOCABULARY, and the grammar it is of, as (AST . GRAMMAR), or nil."
  (let* ((grammar (incant-grammar--parse-grammar))
         (global-minor-modes (append (incant-grammar--modes vocabulary grammar) global-minor-modes)))
    (when-let* ((ast (incant-compat-parse-rule (split-string words) rule grammar #'downcase)))
      (cons (incant-grammar--written ast) grammar))))

(defun incant-grammar--written (ast)
  "AST with the words of each user's dictionary in it, as heard, put back
as the dictionary writes them, so phony finds their values."
  (pcase ast
    ((and `(,dictionary ,heard)
          (guard (and (stringp heard)
                      (assoc (incant-phony-user-slot dictionary) incant-grammar--user-slots)
                      (incant-compat-dictionary-generation dictionary))))
     (list dictionary
           (or (car (seq-find (lambda (entry) (equal (incant-phony-normalize (car entry)) heard))
                              (phony-dictionary-alist dictionary)))
               heard)))
    (`(,type . ,arguments) (cons type (mapcar #'incant-grammar--written arguments)))
    (_ ast)))

(defun incant-grammar-sayings (name)
  "How to say the action or command NAME, in template order: each
template with a slot that names it, with the slot's words for it, or
with NAME as a {literal}, after `incant-spoken-forms'."
  (let* ((meanings (incant-grammar--get 'meanings))
         (templates (delete-dups (mapcan (lambda (v) (copy-sequence (incant-grammar--get 'templates v)))
                                         '(awake dictation))))
         ;; A target that takes text, as "seek <text>" does, is said as <target> is.
         (searches (mapcan (lambda (r) (unless (equal (cdr r) "") (list (car r))))
                           (alist-get 'targets (incant-grammar--get 'meanings))))
         (naming (mapcan (pcase-lambda (`(,slot . ,words))
                           (let ((head (alist-get (intern slot) (alist-get 'commands meanings))))
                             (cond ((equal head name) (list (cons slot (format "<%s>" slot))))
                                   ((and (or (equal head "") (member slot (alist-get 'actions meanings)))
                                         (member name words))
                                    (list (cons slot (incant-grammar--spoken name)))))))
                         (incant-grammar-slots)))
         sayings)
    (dolist (template templates)
      (pcase-dolist (`(,slot . ,said) naming)
        (when (and (string-search (format "<%s>" slot) template)
                   (incant-grammar--names-p template slot meanings)
                   (not (seq-some (lambda (r) (string-search (format "<%s>" r) template)) searches)))
          (push (incant-grammar--saying (string-replace (format "<%s>" slot) said template)) sayings)))
      (when (string-search (format "{%s}" name) template)
        (push (incant-grammar--saying template) sayings)))
    (nreverse (delete-dups sayings))))

(defun incant-grammar--names-p (template slot meanings)
  "Whether SLOT names the action or command in TEMPLATE, as the parser
reads it: the first action slot, or without one the first {literal} or
command slot.  \"{spell that} [<formatter>] <letters>\" is not named by
<formatter>, nor \"<pair> <wrap> <target>\" by <pair>."
  (let* ((actions (alist-get 'actions meanings))
         (in (lambda (slots text) (seq-some (lambda (s) (string-search (format "<%s>" s) text)) slots)))
         (before (substring template 0 (string-search (format "<%s>" slot) template))))
    (if (member slot actions)
        (not (funcall in actions before))
      (not (or (funcall in actions template)
               (string-search "{" before)
               (funcall in (mapcar (lambda (c) (symbol-name (car c))) (alist-get 'commands meanings)) before))))))

(defun incant-grammar--said (template &optional braces)
  "TEMPLATE with each {literal} said as `incant-spoken-forms' has it, in
BRACES when non-nil."
  (replace-regexp-in-string "{\\([^}]*\\)}"
                            (lambda (m)
                              (let ((spoken (incant-grammar--spoken (substring m 1 -1))))
                                (if braces (concat "{" spoken "}") spoken)))
                            template t t))

(defun incant-grammar--saying (template)
  "TEMPLATE as said, with each one-word slot that only joins, as
<pasted>, said as its word."
  (let ((meanings (incant-grammar--get 'meanings)))
    (replace-regexp-in-string
     "<\\([^>]*\\)>"
     (lambda (m)
       (let* ((slot (substring m 1 -1))
              (words (cdr (assoc slot (incant-grammar-slots)))))
         (if (and words (null (cdr words))
                  (not (assq (intern slot) (alist-get 'commands meanings)))
                  (not (member slot (alist-get 'actions meanings)))
                  (not (assq (intern slot) (alist-get 'fields meanings))))
             (incant-grammar--spoken (car words))
           m)))
     (incant-grammar--said template) t t)))

;;;; The grammar the helper hears

(defconst incant-grammar-base-names
  '("digit" "digits" "letter" "number" "ordinal" "quantity" "quantityhundreds"
    "quantitythousands" "small" "teen" "tens" "unit" "wake" "zero")
  "The names of the helper's base vocabulary: a grammar refers to them
and never sends them.")

(defun incant-grammar--used (texts rules)
  "The names TEXTS refer to as <name> or <name:capture>, directly or
through RULES, an alist of (NAME . ALTERNATIVES), but the base's and
the reserved ones."
  (let (used)
    (cl-labels ((visit (text)
                  (dolist (m (save-match-data
                               (let (found (start 0))
                                 (while (string-match "<\\([^>:]+\\)[^>]*>" text start)
                                   (push (match-string 1 text) found)
                                   (setq start (match-end 0)))
                                 (nreverse found))))
                    (unless (or (member m used) (member m '("text" "word")) (member m incant-grammar-base-names))
                      (push m used)
                      (mapc #'visit (cdr (assoc m rules)))))))
      (mapc #'visit texts))
    (nreverse used)))

(defun incant-grammar--entry (entry)
  "ENTRY of a word list as the grammar sends it: as said, standing for
ENTRY when said otherwise."
  (let ((spoken (incant-grammar--spoken entry)))
    (if (equal spoken entry) entry `((words . ,spoken) (value . ,entry)))))

(defun incant-grammar--with-modes (vocabulary function)
  "Call FUNCTION with phony's grammar, with the modes of VOCABULARY on, as
while it is heard."
  (let* ((grammar (incant-compat-grammar))
         (global-minor-modes (append (incant-grammar--modes vocabulary grammar) global-minor-modes)))
    (funcall function grammar)))

(defun incant-grammar--user-active (vocabulary)
  "The user's rules said, as `incant-grammar--user-commands', that are
interactive in the current buffer while VOCABULARY is heard."
  (incant-grammar--with-modes
   vocabulary (lambda (grammar)
                (seq-filter (lambda (c) (incant-compat-rule-interactive-p (car c) grammar))
                            incant-grammar--user-commands))))

(defun incant-grammar-protocol-key (vocabulary)
  "A value that is `equal' while what `incant-grammar-protocol-vocabulary'
gives for VOCABULARY stays the same."
  (list vocabulary incant-grammar--runtime-tick (incant-grammar--definitions) incant-spoken-forms))

(defun incant-grammar--own-templates (vocabulary)
  "Templates of VOCABULARY's parts as written, without the user's."
  (mapcan (lambda (part) (copy-sequence (incant-grammar--get 'templates part)))
          (incant-grammar--parts vocabulary)))

(defun incant-grammar--sent-templates (vocabulary)
  "Templates of VOCABULARY as written, each once, the user's first, so
a user's command wins a tie with incant.el's on the same words.  Every
rule of the user's is sent, interactive here or not, so a buffer
switch builds nothing: `incant-grammar-tags' says which are on."
  (delete-dups (append (when (memq 'awake (incant-grammar--parts vocabulary))
                         (mapcan (lambda (c) (copy-sequence (cdr c))) incant-grammar--user-commands))
                       (incant-grammar--own-templates vocabulary))))

;; Incant hears a template or a rule's alternative while one of its tags
;; is on.  A rule of the user's has two: whether it may be said alone here
;; and whether others may use it differ.

(defun incant-grammar--alone-tag (rule)
  "The tag of the templates of the user's RULE."
  (format "alone/%s" rule))

(defun incant-grammar--rule-tag (rule)
  "The tag of the vocabulary rule the user's RULE is said through."
  (format "rule/%s" rule))

(defun incant-grammar--template-tags (template own)
  "The tags of TEMPLATE, those of each of the user's rules that says it,
or nil when it is one of OWN, the command set's, which is always heard."
  (unless (member template own)
    (seq-keep (pcase-lambda (`(,rule . ,templates))
                (when (member template templates) (incant-grammar--alone-tag rule)))
              incant-grammar--user-commands)))

(defun incant-grammar--said-through (name)
  "The user's rule, a symbol, said through the vocabulary rule NAME, or nil:
one that others use, or an interface's provider."
  (if-let* ((id (cadr (assoc name incant-grammar--user-providers))))
      (intern id)
    (incant-phony-user-rule name)))

(defun incant-grammar-tags (vocabulary)
  "The tags of VOCABULARY's grammar that are on in the current buffer,
sorted: of the user's rules interactive here, and of those active here
that others use or that provide an interface."
  (sort (append
         (when (memq 'awake (incant-grammar--parts vocabulary))
           (mapcar (lambda (c) (incant-grammar--alone-tag (car c))) (incant-grammar--user-active vocabulary)))
         (incant-grammar--with-modes
          vocabulary
          (lambda (grammar)
            (seq-keep (lambda (name)
                        (when-let* ((rule (incant-grammar--said-through name))
                                    ((or (not (incant-compat-rule-defined-p rule grammar))
                                         ;; Its modes are the vocabulary's.
                                         (incant-compat-defined-p rule grammar)
                                         (incant-compat-rule-active-p rule grammar))))
                          (incant-grammar--rule-tag rule)))
                      (mapcar #'car (append incant-grammar--user-rules incant-grammar--user-providers))))))
        #'string<))

(defun incant-grammar-every-tag (grammar)
  "Every tag of GRAMMAR, as the helper is sent it."
  (delete-dups
   (seq-mapcat (lambda (said) (and (consp said) (append (alist-get 'when said) nil)))
               (append (alist-get 'templates grammar)
                       (seq-mapcat (lambda (rule) (append (cdr rule) nil)) (alist-get 'rules grammar))))))

(defvar incant-grammar--literals nil
  "Cons of what `incant-grammar-literals' was made from and its value.")

(defun incant-grammar-literals ()
  "Alist from each {literal} of the vocabulary renamed by
`incant-spoken-forms', as said, to the literal."
  (let ((key (list (car incant-grammar--cache) incant-spoken-forms)))
    (unless (equal key (car incant-grammar--literals))
      (let (literals)
        (dolist (text (append (seq-mapcat #'cdr (incant-grammar--get 'templates))
                              (seq-mapcat #'cdr (seq-mapcat #'cdr (incant-grammar--get 'rules)))))
          (dolist (token (incant-grammar--tokenize text))
            (when (string-prefix-p "{" token)
              (let* ((literal (substring token 1 -1))
                     (said (incant-phony-normalize (incant-grammar--spoken literal))))
                (unless (or (equal said literal) (assoc said literals))
                  (push (cons said literal) literals))))))
        (setq incant-grammar--literals (cons key (nreverse literals)))))
    (cdr incant-grammar--literals)))

(defun incant-grammar--dictation-p (template rules)
  "Whether TEMPLATE is <text> and nothing else, or one of the user's RULES
that is, repeated or not."
  (or (equal template "<text>")
      (and (string-match "\\`<\\(user-rule/[^<>:]+\\)>\\+?\\'" template)
           (pcase (cdr (assoc (match-string 1 template) rules))
             (`(,only) (incant-grammar--dictation-p only rules))))))

(defun incant-grammar-protocol-vocabulary (vocabulary)
  "The grammar the helper is sent for VOCABULARY.  Each template's id is
its text as written, and its text as said.  In a vocabulary that does
not chain every template is alone; in one that does, free words alone
and the drop phrase are, and the chain's ends end it."
  (let* ((templates (incant-grammar--sent-templates vocabulary))
         (rules (incant-grammar-rules vocabulary))
         (slots (incant-grammar-slots))
         (own (incant-grammar--own-templates vocabulary))
         (used (incant-grammar--used templates rules))
         (chained (incant-grammar-chained-p vocabulary))
         (drop (incant-grammar--get 'drop))
         (ends (incant-grammar-chain-ends))
         (lists (seq-keep (lambda (name)
                            (when-let* ((slot (and (not (assoc name rules)) (assoc name slots))))
                              (cons (intern name) (vconcat (mapcar #'incant-grammar--entry (cdr slot))))))
                          used))
         (sent-rules (seq-keep (lambda (name)
                                 (when-let* ((rule (assoc name rules)))
                                   (let ((id (cadr (assoc name incant-grammar--user-providers)))
                                         (user (incant-grammar--said-through name)))
                                     (cons (intern name)
                                           (vconcat (mapcar (lambda (a)
                                                              (let ((said (incant-grammar--said a t)))
                                                                (if (not user) said
                                                                  `((text . ,said)
                                                                    ,@(when id `((id . ,id)))
                                                                    (when . [,(incant-grammar--rule-tag user)])))))
                                                            (cdr rule)))))))
                               used)))
    `((schema . 2)
      (extensions . ["meanings/1"])
      (templates . ,(vconcat
                     (mapcar (lambda (tm)
                               `((id . ,tm)
                                 (text . ,(incant-grammar--said tm t))
                                 ,@(cond ((or (not chained) (incant-grammar--dictation-p tm rules) (equal tm drop))
                                          '((chain . "alone")))
                                         ((member tm ends) '((chain . "end")))
                                         ((assoc tm incant-grammar--user-marks)
                                          `((chain . ,(cdr (assoc tm incant-grammar--user-marks))))))
                                 ,@(when-let* ((tags (incant-grammar--template-tags tm own)))
                                     `((when . ,(vconcat tags))))))
                             templates)))
      ,@(when lists `((lists . ,lists)))
      ,@(when sent-rules `((rules . ,sent-rules)))
      (meanings . ,(append (incant-grammar--sent-meanings)
                           (when-let* ((literals (incant-grammar-literals)))
                             `((literals . ,(mapcar (pcase-lambda (`(,said . ,literal)) (cons (intern said) literal))
                                                    literals)))))))))

(defun incant-grammar-base-change ()
  "The user's change to the helper's base vocabulary, as `setBase'
carries it, or nil: the wake phrase `incant-wake-phrase' sets, the
sleep words and the words of the base's lists `incant-spoken-forms'
renames, and `incant-optional-separator'.  The drop phrase and the
chain's words are not renamed."
  (let* ((words (append (ensure-list (incant-grammar--get 'sleep))
                        (mapcan (lambda (slot)
                                  (and (member (car slot) incant-grammar-base-names) (copy-sequence (cdr slot))))
                                (incant-grammar-slots))))
         (rename (seq-keep (lambda (word)
                             (let ((spoken (incant-phony-normalize (incant-grammar--spoken word))))
                               (unless (equal spoken word) (cons (intern word) spoken))))
                           (delete-dups words))))
    `(,@(when incant-wake-phrase `((wake . ,(incant-phony-normalize incant-wake-phrase))))
      ,@(when rename `((rename . ,rename)))
      ,@(when incant-optional-separator
          `((optionalSeparator . ,(if (eq incant-optional-separator 'required) :json-false t)))))))

;;;; The incant.el engine

(defvar incant-grammar--user-generations nil
  "Alist of the dictionaries the user's rules said last use and how many
times each had changed then.")

(defun incant-grammar--generations (commands)
  "The dictionaries the user's COMMANDS use, as for
`incant-grammar--user-generations'."
  (mapcar (lambda (dictionary) (cons dictionary (incant-compat-dictionary-generation dictionary)))
          (delete-dups (mapcan (lambda (c) (copy-sequence (plist-get (cdr c) :dictionaries))) commands))))

(defun incant-grammar-dictionary-warnings (commands)
  "Warnings of the entries of the dictionaries the user's COMMANDS use
that are never heard: those with no words, and those said as an earlier
entry, written otherwise, is."
  (mapcan (lambda (dictionary)
            (let ((first nil) (warnings nil))
              (dolist (entry (phony-dictionary-alist dictionary))
                (let* ((said (incant-phony-normalize (car entry)))
                       (earlier (cdr (assoc said first))))
                  (cond
                   ((string-empty-p said)
                    (push (format "`%s': \"%s\" is never heard: it has no letters or digits" dictionary (car entry))
                          warnings))
                   ((equal earlier (car entry)))
                   (earlier
                    (push (format "`%s': \"%s\" and \"%s\" are both said \"%s\"; saying it gives the value of \"%s\""
                                  dictionary earlier (car entry) said earlier)
                          warnings))
                   (t (push (cons said (car entry)) first)))))
              (nreverse warnings)))
          (mapcar #'car (incant-grammar--generations commands))))

(declare-function incant-parse-provider-refusal "incant-parse")

(defun incant-grammar-refers-p (export name)
  "Whether EXPORT, a user's rule or provider as `incant-phony' exports
it, refers to the vocabulary's rule NAME."
  (let ((reference (format "<%s>" name)))
    (seq-some (lambda (text) (string-search reference text))
              (append (plist-get export :templates) (plist-get export :alternatives)
                      (mapcan (lambda (r) (copy-sequence (cdr r))) (plist-get export :rules))))))

(defun incant-grammar--said-providers (providers)
  "Those of PROVIDERS, as `incant-phony-user-providers' gives them, that
incant.el says: those it can say whose value the command set takes."
  (seq-filter (pcase-lambda (`(,interface . ,export))
                (and (plist-get export :alternatives)
                     (not (incant-parse-provider-refusal interface export))))
              providers))

(defun incant-grammar--without-refused (commands refused)
  "COMMANDS, as `incant-phony-user-rules' gives them, each that refers to
one of the interfaces REFUSED, symbols, unsayable: phony gives it the
user's provider incant.el left out."
  (mapcar (pcase-lambda (`(,name . ,export))
            (if-let* ((interface (seq-find (lambda (i) (incant-grammar-refers-p export (incant-phony--name i)))
                                           refused)))
                (cons name (list :unsayable (format "it takes `%s', whose provider incant.el leaves out" interface)))
              (cons name export)))
          commands))

(defun incant-grammar--user (grammar)
  "The user's providers and rules in GRAMMAR, phony's, as (ALL PROVIDERS
COMMANDS): ALL as `incant-phony-user-providers' gives them, PROVIDERS
those incant.el says, and COMMANDS as `incant-phony-user-rules' gives
them, those on a provider incant.el leaves out unsayable."
  (let* ((all (incant-phony-user-providers grammar))
         (providers (incant-grammar--said-providers all)))
    (list all providers
          (incant-grammar--without-refused (incant-phony-user-rules grammar)
                                            (mapcar #'car (seq-difference all providers))))))

(defun incant-grammar-user-rules (grammar)
  "The user's rules of GRAMMAR, phony's, as `incant-grammar--user' gives
them."
  (nth 2 (incant-grammar--user grammar)))

(defun incant-grammar--refresh-user (grammar)
  "Say the user's rules of GRAMMAR that incant.el can say, where they are
interactive, and the user's providers it takes, and return all the
rules, as `incant-grammar-user-rules'."
  (pcase-let ((`(,all ,providers ,commands) (incant-grammar--user grammar)))
    (setq incant-grammar--user-generations (incant-grammar--generations (append commands all)))
    (incant-grammar-set-user-commands
     (seq-filter (lambda (c) (plist-get (cdr c) :templates)) commands)
     providers)
    commands))

(declare-function incant-parse-user-warnings "incant-parse")
(declare-function incant-parse-user-overlap-warnings "incant-parse")

(defun incant-grammar-sync-user (grammar &optional warn)
  "Say the user's rules of GRAMMAR, the incant.el engine's.  With WARN,
warn of those incant.el leaves out, and, once `incant lint' has found
them, of those that take the command set's words."
  (let ((commands (incant-grammar--refresh-user grammar)))
    (when warn
      (dolist (message (incant-parse-user-warnings grammar commands))
        (display-warning 'incant message))
      (incant-parse-user-overlap-warnings
       commands (lambda (messages)
                  (dolist (message messages)
                    (display-warning 'incant message)))))))

(defun incant-grammar-sync-user-dictionaries (grammar)
  "Say the user's rules of GRAMMAR again if a dictionary they use changed."
  (unless (seq-every-p (pcase-lambda (`(,dictionary . ,generation))
                         (eql generation (incant-compat-dictionary-generation dictionary)))
                       incant-grammar--user-generations)
    (incant-grammar--refresh-user grammar)))

(provide 'incant-grammar)
;;; incant-grammar.el ends here
