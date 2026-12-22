;;; incant-phony.el --- The incant.el grammar as phony rules -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; A command set defines its grammar with phony: each slot is a
;; dictionary, each rule and template a procedure rule, in the module
;; its vocabulary names, and gives the meanings of each rule in its
;; vocabulary, as doc/command-set.md describes; `incant-phony-use'
;; keeps them in `incant-compat'.  `incant-phony-vocabulary' builds the
;; vocabulary Emacs sends the helper, and `incant-phony-write' writes it
;; to the file the Go tests, the bake-off and `testaudio' read.
;;
;; A vocabulary part (awake, code-scopes, dictation) is a
;; pseudo-mode, PREFIXvocabulary-PART: its templates are
;; interactive under it, and its rules name it among their modes,
;; besides `global', which keeps them always active.  A rule that
;; differs between parts has a version per part, each contributing to
;; an open rule of its name and active under its own name, NAME@PART,
;; which `incant-grammar--modes' turns on for the vocabularies where
;; that part's version wins.
;;
;; The export reads all this from phony: a slot's words from its
;; dictionary, a template's part from its interactive mode, a rule's
;; parts from its modes, and leaves out the templates and versions a
;; disabled module holds, which phony makes neither interactive nor
;; contributing.  A plain rule there is exported still, since phony's
;; grammar may still refer to it.  A rule the vocabulary gives meanings
;; is the command set's; any other the user's.
;;
;; The helper parses what is said; phony parses only a user's rule,
;; from the words the helper gives it.
;;
;; A renamable literal is a dictionary of one entry, which
;; `incant-grammar' fills with the literal as said now.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'phony)
(require 'incant-compat)

(defvar incant-phony--data nil
  "Plist of the vocabulary's settings that are not rules: :version,
:parts, :letters, :ordinals, :numbers, :drop, :sleep (the base's sleep
words), :chain, :mixes, :wake and :text (the meaning of free words).")

(defvar incant-phony--set nil
  "(PREFIX . MODULE) of the command set in use: the prefix of its phony
rules' names, a string, and the phony module they are in.
`incant-phony-use' sets it.")

(defun incant-phony--prefix ()
  (or (car incant-phony--set)
      (error "incant: no command set is in use")))

(defun incant-phony-module ()
  "The phony module of the command set's definitions."
  (or (cdr incant-phony--set)
      (error "incant: no command set is in use")))

(defun incant-phony-modules ()
  "The command set's phony modules: none before one is named."
  (and incant-phony--set (list (incant-phony-module))))

(defvar incant-phony--vocabulary nil
  "The vocabulary `incant-phony-use' exports, a plist or a function
giving one, or nil.")

(defun incant-phony--vocabulary ()
  (if (functionp incant-phony--vocabulary) (funcall incant-phony--vocabulary) incant-phony--vocabulary))

(defun incant-phony-use (vocabulary)
  "Export VOCABULARY, a command set's, or with nil none: a plist, or a
function giving one, of its phony :module, the :prefix of its rules'
names, its :rules, an alist of each rule's name and meanings oldest
first, with :module for a rule in a module of its own, and the settings
`incant-phony--data' lists.  A function is called again for the rules
of each phony definition; the settings are read once, here."
  (incant-compat-forget)
  (setq incant-phony--vocabulary vocabulary)
  (incant-compat-note-definitions vocabulary)
  (let ((plist (incant-phony--vocabulary)))
    (setq incant-phony--set (and plist (cons (plist-get plist :prefix) (plist-get plist :module)))
          incant-phony--data plist)
    (pcase-dolist (`(,name . ,properties) (plist-get plist :rules))
      (incant-compat-define name properties (or (plist-get properties :module) (plist-get plist :module))))))

(defun incant-phony--defined (name)
  "Record the meanings of the rule NAME phony just defined, when the
vocabulary `incant-phony-use' exports has it."
  (when-let* ((plist (and incant-phony--vocabulary
                          (with-demoted-errors "incant: the vocabulary: %S" (incant-phony--vocabulary))))
              (entry (assq name (plist-get plist :rules))))
    (incant-compat-define name (cdr entry) (or (plist-get (cdr entry) :module) (plist-get plist :module)))))

(add-hook 'incant-compat-define-functions #'incant-phony--defined)

(defun incant-phony-data (key)
  "The vocabulary setting KEY, from `incant-phony-use'."
  (plist-get incant-phony--data key))

(defun incant-phony-symbol (name)
  "The phony rule for the slot or rule NAME, a string or symbol."
  (intern (format "%s%s" (incant-phony--prefix) name)))

(defun incant-phony-part-mode (part)
  "The pseudo-mode of the vocabulary PART, a symbol: PREFIXvocabulary-PART."
  (intern (format "%svocabulary-%s" (incant-phony--prefix) part)))

(defun incant-phony-chain-mode ()
  "The pseudo-mode the chain's separator and ender are said under: PREFIXchain."
  (intern (concat (incant-phony--prefix) "chain")))

;;;; Export

(defun incant-phony--name (symbol)
  "The vocabulary's name for its phony rule SYMBOL: a version's is its
rule's."
  (if (eq symbol 'phony--builtin-phrase)
      "text"
    (replace-regexp-in-string "@.*\\'" "" (string-remove-prefix (incant-phony--prefix) (symbol-name symbol)))))

(defun incant-phony--literal (symbol grammar)
  "The renamable literal whose dictionary is SYMBOL in GRAMMAR, or nil."
  (and (not (eq symbol 'phony--builtin-phrase))
       (plist-get (incant-compat-rule-properties symbol grammar) :literal)))

(defun incant-phony--text (pattern word reference rule)
  "PATTERN, from `incant-compat-rule-pattern', as vocabulary text: a sequence's
items joined, (? X) as [X], (+ X) as X+ and (* X) as [X+].  WORD gives
a string's text, REFERENCE a rule symbol's.  RULE gives the <name> of a
rule with the alternatives it is given, for a nested (| ...) and for
what repeats when it is more than one word or name."
  (cl-labels ((text (p)
                (pcase p
                  ((pred stringp) (funcall word p))
                  ((pred symbolp) (funcall reference p))
                  (`(seq . ,items) (string-join (mapcar #'text items) " "))
                  (`(,(or ?\s '\?) . ,items) (format "[%s]" (text (cons 'seq items))))
                  (`(| . ,alternatives) (funcall rule (mapcar #'text alternatives)))
                  (`(+ . ,items) (repeat (text (cons 'seq items))))
                  (`(* . ,items) (format "[%s]" (repeat (text (cons 'seq items)))))
                  (`(,(pred symbolp) ,inner) (text inner))
                  (_ (error "incant: cannot export pattern %S" p))))
              (repeat (once)
                (cond ((equal once "<text>") once)
                      ((string-match-p "\\`\\(<[^<> ]+>\\|[^][{}<> ]+\\)\\'" once) (concat once "+"))
                      (t (concat (funcall rule (list once)) "+")))))
    (text pattern)))

(defun incant-phony--rule-name (prefix alternatives)
  "The name, starting with PREFIX, of a rule made for ALTERNATIVES."
  (concat prefix (substring (secure-hash 'sha1 (string-join alternatives "|")) 0 16)))

(defun incant-phony--made-rules (made)
  "MADE, rules as (NAME . ALTERNATIVES) newest first, oldest first and
once each.  Two alternative groups named alike are an error."
  (let ((rules (reverse (delete-dups made))))
    (when-let* ((clash (seq-find (lambda (r) (assoc (car r) (cdr (member r rules)))) rules)))
      (error "incant: two alternative groups share the rule name %s" (car clash)))
    rules))

(defun incant-phony--top (pattern)
  "PATTERN's alternatives when it is one (| ...), else PATTERN alone."
  (pcase pattern
    ((or `(seq (| . ,alternatives)) `(seq (,(pred symbolp) (| . ,alternatives)))) alternatives)
    (_ (list pattern))))

(defun incant-phony--reference (symbol grammar)
  "How the vocabulary refers to the incant.el rule SYMBOL of GRAMMAR."
  (if-let* ((literal (incant-phony--literal symbol grammar)))
      (format "{%s}" literal)
    (format "<%s>" (incant-phony--name symbol))))

(defun incant-phony--render (pattern grammar plain &optional made)
  "PATTERN, from `incant-compat-rule-pattern', as template text.  Strings are
plain words when PLAIN is t or they are in PLAIN, {literals} otherwise.
The rules it makes are pushed onto the car of MADE, as (NAME
. ALTERNATIVES)."
  (incant-phony--text pattern
                       (lambda (s) (if (or (eq plain t) (member s plain)) s (format "{%s}" s)))
                       (lambda (symbol) (incant-phony--reference symbol grammar))
                       (lambda (alternatives)
                         (let ((name (incant-phony--rule-name "alt-" alternatives)))
                           (when made (push (cons name alternatives) (car made)))
                           (format "<%s>" name)))))

(defun incant-phony--alternatives (name grammar &optional made)
  "Rule NAME's alternatives in GRAMMAR, an interface's those of its
default provider, as template text, MADE as for `incant-phony--render'."
  (let ((rule (or (plist-get (incant-compat-rule-properties name grammar) :provider) name)))
    (mapcar (lambda (a) (incant-phony--render a grammar t made))
            (incant-phony--top (incant-compat-rule-pattern rule grammar)))))

(defun incant-phony--parts (modes)
  "The vocabulary parts, as symbols, of the pseudo-modes in MODES."
  (let ((prefix (concat (incant-phony--prefix) "vocabulary-")))
    (seq-keep (lambda (mode)
                (let ((name (symbol-name mode)))
                  (and (string-prefix-p prefix name)
                       (intern (string-remove-prefix prefix name)))))
              modes)))

(defun incant-phony--walk (grammar)
  "The rules of GRAMMAR that are exported, in definition order, each as
(NAME KIND . PARTS).  KIND is `slot' for a slot of the vocabulary,
`rule' for its rule, a version of one or an interface, said by its
default provider, `template' for its template,
and `user' for a user's interactive procedure rule; PARTS are the
vocabulary parts a rule or template is of.  A template, a version or a
user's rule in a disabled module is left out."
  (let ((versions (make-hash-table :test #'eq))
        (names (incant-compat-rule-names grammar)))
    (dolist (name names)
      (when (and (incant-compat-defined-p name grammar) (eq (incant-compat-rule-type name grammar) 'open))
        (dolist (version (incant-compat-rule-alternatives name grammar))
          (puthash version t versions))))
    (seq-keep
     (lambda (name)
       (let ((type (incant-compat-rule-type name grammar))
             (props (incant-compat-rule-properties name grammar)))
         (cond
          ((not (incant-compat-defined-p name grammar))
           (and (eq type 'procedure) (incant-compat-rule-interactive-modes name grammar)
                (list name 'user)))
          ((eq type 'dictionary)
           (unless (or (plist-get props :literal) (eq name (incant-phony-symbol "wake")))
             (list name 'slot)))
          ((eq type 'interface)
           (when-let* ((parts (incant-phony--parts (incant-compat-rule-modes name grammar))))
             (cons name (cons 'rule parts))))
          ((not (eq type 'procedure)) nil)
          ((plist-get props :provider-of) nil)
          ((incant-compat-rule-wrapped-p name grammar)
           (when-let* ((parts (incant-phony--parts (incant-compat-rule-interactive-modes name grammar))))
             (cons name (cons 'template parts))))
          ((gethash name versions)
           (let ((mode (symbol-name (car (incant-compat-rule-modes name grammar)))))
             (list name 'rule (intern (substring mode (1+ (string-search "@" mode)))))))
          (t (when-let* ((parts (incant-phony--parts (incant-compat-rule-modes name grammar))))
               (cons name (cons 'rule parts)))))))
     names)))

(defun incant-phony--part (part walked grammar)
  "The vocabulary PART of GRAMMAR, whose rules WALKED are from
`incant-phony--walk', as (PART RULES TEMPLATES): an alist of its rules'
names and alternatives, with the rules export made, and a list of its
templates."
  (let* ((made (list nil))
         (of (lambda (kind)
               (seq-keep (pcase-lambda (`(,name ,k . ,parts)) (and (eq k kind) (memq part parts) name))
                         walked)))
         (own (mapcar (lambda (name)
                        (cons (incant-phony--name name)
                              (vconcat (incant-phony--alternatives name grammar made))))
                      (funcall of 'rule)))
         (templates (mapcar (lambda (name)
                              (incant-phony--render (incant-compat-rule-pattern name grammar) grammar
                                                     (plist-get (incant-compat-rule-properties name grammar) :plain)
                                                     made))
                            (funcall of 'template))))
    (list part
          (append own (mapcar (pcase-lambda (`(,name . ,alternatives)) (cons name (vconcat alternatives)))
                              (incant-phony--made-rules (car made))))
          templates)))

(defun incant-phony-vocabulary (grammar)
  "The vocabulary file's contents for the finalized phony GRAMMAR, as an
alist in the order the file has its keys.  A key whose members' order
means nothing has them sorted, so the file changes only when what it
says does."
  (let* ((walked (incant-phony--walk grammar))
         (meant (seq-keep (pcase-lambda (`(,name ,kind . ,_))
                            (when (memq kind '(slot rule))
                              (cons name (incant-compat-rule-properties name grammar))))
                          walked))
         (named (lambda (key)
                  (seq-keep (pcase-lambda (`(,name . ,props))
                              (and (plist-member props key)
                                   (cons (incant-phony--name name) (plist-get props key))))
                            meant)))
         (text (incant-phony-data :text))
         (rendered (mapcar (lambda (part) (incant-phony--part part walked grammar))
                           (incant-phony-data :parts))))
    `((version . ,(incant-phony-data :version))
      (slots . ,(incant-phony--sorted (seq-keep (pcase-lambda (`(,name ,kind . ,_))
                            (when (and (eq kind 'slot)
                                       (not (plist-get (incant-compat-rule-properties name grammar) :copy-of)))
                              (cons (incant-phony--name name)
                                    (vconcat (incant-compat-dictionary-words name grammar)))))
                          walked)))
      (copies . ,(incant-phony--sorted (funcall named :copy-of)))
      (letters . ,(incant-phony-data :letters))
      (ordinals . ,(incant-phony-data :ordinals))
      (numbers . ,(incant-phony-data :numbers))
      (drop . ,(incant-phony-data :drop))
      (sleep . ,(incant-phony-data :sleep))
      (chain . ,(let ((chain (incant-phony-data :chain)))
                  `((separator . ,(plist-get chain :separator))
                    (ender . ,(plist-get chain :ender))
                    (vocabularies . ,(vconcat (mapcar #'symbol-name (plist-get chain :vocabularies))))
                    (ends . ,(vconcat (plist-get chain :ends))))))
      (mixes . ,(mapcar (lambda (mix) (cons (car mix) (vconcat (mapcar #'symbol-name (cdr mix)))))
                        (incant-phony-data :mixes)))
      (meanings
       (targets . ,(incant-phony--sorted (funcall named :target)))
       (actions . ,(vconcat (mapcar #'car (seq-filter #'cdr (funcall named :action)))))
       (commands . ,(incant-phony--sorted (append (funcall named :command) (list (cons "text" (plist-get text :command))))))
       (fields . ,(incant-phony--sorted (append (funcall named :field) (list (cons "text" (plist-get text :field))))))
       (roles . ,(let ((roles (seq-uniq (funcall named :role))))
                   (when-let* ((twice (seq-find (lambda (r) (cdr (assoc (car r) (cdr (member r roles))))) roles)))
                     (error "%s has two roles" (car twice)))
                   (incant-phony--sorted roles))))
      (wake . ,(let ((wake (incant-phony-data :wake)))
                 `((phrase . ,(plist-get wake :phrase))
                   (candidates . ,(vconcat (plist-get wake :candidates))))))
      (rules . ,(incant-phony--sorted
                 (seq-keep (pcase-lambda (`(,part ,rules ,_)) (and rules (cons part (incant-phony--sorted rules))))
                           rendered)))
      (templates . ,(incant-phony--sorted
                     (seq-keep (pcase-lambda (`(,part ,_ ,templates)) (and templates (cons part (vconcat templates))))
                               rendered))))))

(defun incant-phony--sorted (alist)
  "ALIST sorted by its keys' names, a key given twice kept in its order."
  (sort alist :key (lambda (entry) (format "%s" (car entry)))))

(defun incant-phony--json (value indent)
  "VALUE as JSON, indented by INDENT spaces, each array item and object
member on its own line.  An alist is an object, a vector an array."
  (let ((inner (make-string (+ indent 2) ?\s)))
    (cond
     ((stringp value) (json-serialize value))
     ((and value (symbolp value)) (json-serialize (symbol-name value)))
     ((numberp value) (number-to-string value))
     ((vectorp value)
      (if (zerop (length value)) "[]"
        (concat "[\n" (mapconcat (lambda (v) (concat inner (incant-phony--json v (+ indent 2)))) value ",\n")
                "\n" (make-string indent ?\s) "]")))
     ((null value) "{}")
     (t (concat "{\n"
                (mapconcat (pcase-lambda (`(,k . ,v))
                             (concat inner (json-serialize (format "%s" k)) ": " (incant-phony--json v (+ indent 2))))
                           value ",\n")
                "\n" (make-string indent ?\s) "}")))))

;;;; User rules

(defun incant-phony--escaped (symbol)
  "SYMBOL's name with what a template's <name> cannot hold as %HEX;."
  (replace-regexp-in-string "[][{}<>:+%[:blank:]\n\r\f\v]" (lambda (s) (format "%%%x;" (aref s 0)))
                            (symbol-name symbol) t t))

(defun incant-phony--unescaped (name)
  "The symbol whose `incant-phony--escaped' name is NAME."
  (intern (replace-regexp-in-string "%\\([0-9a-f]+\\);"
                                    (lambda (s) (string (string-to-number (substring s 1 -1) 16)))
                                    name t t)))

(defun incant-phony-user-slot (dictionary)
  "The slot a user's DICTIONARY, a symbol, is said through."
  (concat "user-" (incant-phony--escaped dictionary)))

(defun incant-phony-user-dictionary (slot)
  "The user's dictionary, a symbol, said through SLOT."
  (incant-phony--unescaped (string-remove-prefix "user-" slot)))

(defun incant-phony-normalize (text)
  "TEXT as Incant writes what it hears: lower case, in words of letters,
digits and apostrophes, any other character ending a word.  It keeps the
match data, for callers such as `replace-regexp-in-string'."
  (save-match-data
    (string-join (split-string (downcase text) "[^[:alnum:]']+" t) " ")))

(defun incant-phony--user-text (pattern grammar exported needs)
  "PATTERN, of a user's rule in GRAMMAR, as vocabulary text.  What it
needs is added to NEEDS, a cons (RULES . DICTIONARIES): RULES an alist
of rule names and alternatives, DICTIONARIES symbols.  EXPORTED, a hash
table, keeps each rule referred to as (TEXT . NEEDS), or the reason it
cannot be said.  Throw `unsayable' with the reason when the vocabulary
cannot say it."
  (incant-phony--text
   pattern
   (lambda (s)
     (let ((words (string-join (split-string (downcase s)) " ")))
       (unless (equal words (incant-phony-normalize words))
         (throw 'unsayable (format "\"%s\" is never heard, as Incant writes words of letters, digits and apostrophes: write \"%s\""
                                   s (incant-phony-normalize s))))
       words))
   (lambda (symbol) (incant-phony--user-reference symbol grammar exported needs))
   (lambda (alternatives)
     (let ((name (incant-phony--rule-name "user-alt/" alternatives)))
       (push (cons name alternatives) (car needs))
       (format "<%s>" name)))))

(defun incant-phony--vocabulary-p (symbol grammar)
  "Whether the rule SYMBOL of GRAMMAR is a slot, rule or literal of the
vocabulary, rather than a template, an interface's default provider, which
a user's provider replaces, or a user's."
  (and (incant-compat-defined-p symbol grammar)
       (not (incant-compat-rule-wrapped-p symbol grammar))
       (not (plist-get (incant-compat-rule-properties symbol grammar) :provider-of))))

(defun incant-phony--user-reference (symbol grammar exported needs)
  "The text of a reference to the rule SYMBOL from a user's rule, as
`incant-phony--user-text' has it.  An incant.el rule is said by its words,
an interface by its provider, a dictionary by its `user-' slot, a
procedure rule with one alternative in place and other rules as rules of
their own, as is any of the user's with modes, which has a tag of its
own."
  (let ((text (incant-phony--user-said symbol grammar exported needs))
        (name (incant-phony--user-rule-name symbol)))
    (if (or (memq symbol '(phony--builtin-phrase phony--builtin-word))
            (incant-compat-defined-p symbol grammar)
            (null (incant-compat-rule-modes symbol grammar))
            (equal text (format "<%s>" name)))
        text
      (push (list name text) (car needs))
      (format "<%s>" name))))

(defun incant-phony--user-rule-name (symbol)
  "The name of the vocabulary rule a user's rule SYMBOL is said through."
  (concat "user-rule/" (incant-phony--escaped symbol)))

(defun incant-phony-user-rule (name)
  "The user's rule, a symbol, said through the vocabulary rule NAME, or nil."
  (when (string-prefix-p "user-rule/" name)
    (incant-phony--unescaped (string-remove-prefix "user-rule/" name))))

(defun incant-phony--user-said (symbol grammar exported needs)
  "The text of a reference to SYMBOL, as for `incant-phony--user-reference',
whatever its modes."
  (pcase symbol
    ('phony--builtin-phrase "<text>")
    ('phony--builtin-word "<word>")
    ((guard (not (incant-compat-rule-defined-p symbol grammar)))
     (throw 'unsayable (format "`%s' is not defined" symbol)))
    ((guard (incant-phony--vocabulary-p symbol grammar)) (incant-phony--reference symbol grammar))
    (_
     (pcase (incant-compat-rule-type symbol grammar)
       ('dictionary (push symbol (cdr needs)) (format "<%s>" (incant-phony-user-slot symbol)))
       ('interface
        (incant-phony--user-reference (or (incant-compat-interface-provider symbol grammar)
                                           (throw 'unsayable (format "`%s' has no provider" symbol)))
                                       grammar exported needs))
       (_
        (pcase-let ((`(,text . ,more) (incant-phony--user-rule symbol grammar exported)))
          (incant-phony--add-needs needs more)
          text))))))

(defun incant-phony--add-needs (needs more)
  "Add the rules and dictionaries of MORE to NEEDS, both as for
`incant-phony--user-text'."
  (setcar needs (append (car more) (car needs)))
  (setcdr needs (append (cdr more) (cdr needs))))

(defun incant-phony--user-rule (symbol grammar exported)
  "The procedure or open rule SYMBOL of GRAMMAR as (TEXT . NEEDS), as
`incant-phony--user-text' has them, from EXPORTED when it is there."
  (pcase (gethash symbol exported)
    ('visiting (throw 'unsayable (format "`%s' refers to itself" symbol)))
    ((and (pred stringp) reason) (throw 'unsayable reason))
    ((and (pred consp) done) done)
    (_
     (puthash symbol 'visiting exported)
     (let ((done
            (catch 'unsayable
              (let* ((needs (list nil))
                     (procedure (eq (incant-compat-rule-type symbol grammar) 'procedure))
                     (alternatives
                      (if procedure
                          (mapcar (lambda (p) (incant-phony--user-text p grammar exported needs))
                                  (incant-phony--top (incant-compat-rule-pattern symbol grammar)))
                        (incant-phony--user-open symbol grammar exported needs)))
                     (name (incant-phony--user-rule-name symbol)))
                (cond
                 ((and procedure (null (cdr alternatives))) (cons (car alternatives) needs))
                 (t (cons (format "<%s>" name) (cons (cons (cons name alternatives) (car needs)) (cdr needs)))))))))
       (puthash symbol done exported)
       (if (stringp done) (throw 'unsayable done) done)))))

(defun incant-phony--user-open (symbol grammar exported needs)
  "The alternatives of the open rule SYMBOL of GRAMMAR that can be said,
as `incant-phony--user-text' has them, or throw why none can."
  (let (reason)
    (or (seq-keep (lambda (alternative)
                    (let* ((more (list nil))
                           (text (catch 'unsayable
                                   (list (incant-phony--user-reference alternative grammar exported more)))))
                      (if (stringp text)
                          (ignore (setq reason (or reason text)))
                        (incant-phony--add-needs needs more)
                        (car text))))
                  (incant-compat-rule-alternatives symbol grammar))
        (throw 'unsayable (or reason (format "`%s' has no alternatives" symbol))))))

(defun incant-phony--user-command (name grammar exported)
  "The user's rule NAME of GRAMMAR as (:templates TEMPLATES :rules RULES
:dictionaries DICTIONARIES :anchors ANCHORS), or (:unsayable REASON).
ANCHORS are as `incant-compat-rule-anchors' gives them.  EXPORTED is as
for `incant-phony--user-text'."
  (let* ((needs (list nil))
         (templates (catch 'unsayable
                      (mapcar (lambda (p) (incant-phony--user-text p grammar exported needs))
                              (incant-phony--top (incant-compat-rule-pattern name grammar))))))
    (cond
     ((stringp templates) (list :unsayable templates))
     (t (list :templates (delete-dups templates)
              :rules (incant-phony--made-rules (car needs))
              :dictionaries (reverse (delete-dups (cdr needs)))
              :anchors (incant-compat-rule-anchors name grammar))))))

(defun incant-phony-user-rules (grammar)
  "The user's interactive procedure rules of GRAMMAR, as an alist of (NAME
. EXPORT), EXPORT from `incant-phony--user-command'."
  (let ((exported (make-hash-table :test #'eq)))
    (seq-keep (pcase-lambda (`(,name ,kind . ,_))
                (when (eq kind 'user)
                  (cons name (incant-phony--user-command name grammar exported))))
              (incant-phony--walk grammar))))

(defun incant-phony-user-providers (grammar)
  "The user's providers of the vocabulary's interfaces in GRAMMAR, which
replace their default ones, as an alist of (INTERFACE . EXPORT): EXPORT
is (:provider RULE :alternatives ALTERNATIVES :rules RULES :dictionaries
DICTIONARIES), as for `incant-phony--user-command', or (:provider RULE
:unsayable REASON)."
  (let ((exported (make-hash-table :test #'eq)))
    (seq-keep
     (pcase-lambda (`(,name ,kind . ,_))
       (when-let* (((eq kind 'rule))
                   ((eq (incant-compat-rule-type name grammar) 'interface))
                   (provider (incant-compat-interface-provider name grammar))
                   ((not (incant-compat-defined-p provider grammar))))
         (let* ((needs (list nil))
                (alternatives
                 (catch 'unsayable
                   (unless (eq (incant-compat-rule-type provider grammar) 'procedure)
                     (throw 'unsayable (format "`%s' provides `%s' but is no `phony-defun'" provider name)))
                   (mapcar (lambda (p) (incant-phony--user-text p grammar exported needs))
                           (incant-phony--top (incant-compat-rule-pattern provider grammar))))))
           (cons name
                 (if (stringp alternatives)
                     (list :provider provider :unsayable alternatives)
                   (list :provider provider
                         :alternatives (delete-dups alternatives)
                         :rules (incant-phony--made-rules (car needs))
                         :dictionaries (reverse (delete-dups (cdr needs)))))))))
     (incant-phony--walk grammar))))

(defun incant-phony-template-p (name grammar)
  "Whether the rule NAME of GRAMMAR is a template of the vocabulary."
  (and (incant-compat-defined-p name grammar)
       (incant-phony--parts (incant-compat-rule-wrapper-modes name grammar))
       t))

(defun incant-phony-grammar ()
  "The finalized grammar of the current definitions with the vocabulary's
module enabled, which its export reads."
  (incant-compat-grammar (incant-phony-modules)))

(defun incant-phony-left-out (grammar &optional commands)
  "Warnings of the user's rules of GRAMMAR that incant.el cannot say.
COMMANDS, if given, are what `incant-phony-user-rules' gives for it."
  (seq-keep (pcase-lambda (`(,name . ,export))
              (when-let* ((reason (plist-get export :unsayable)))
                (format "incant.el leaves out `%s': %s" name reason)))
            (or commands (incant-phony-user-rules grammar))))

(defun incant-phony-vocabulary-json (grammar)
  "The vocabulary of GRAMMAR as JSON text, as the vocabulary file has it."
  (incant-phony--json (incant-phony-vocabulary grammar) 0))

(defun incant-phony-write (path)
  "Write the vocabulary file of the current definitions to PATH."
  (with-temp-file path
    (insert (incant-phony-vocabulary-json (incant-phony-grammar)) "\n")))

(provide 'incant-phony)
;;; incant-phony.el ends here
