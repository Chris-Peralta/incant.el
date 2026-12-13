;;; voxmacs-phony.el --- The voxmacs grammar as phony rules -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; A command set defines its grammar with phony: each slot is a
;; dictionary, each rule and template a procedure rule, in the module
;; `voxmacs-vocabulary-data' names.  Its definitions are written with
;; the macros here, which keep voxmacs's properties of each rule in
;; `voxmacs-compat'.  `voxmacs-phony-vocabulary' builds the vocabulary
;; Emacs sends the helper, and `voxmacs-phony-write' writes it to the
;; file the Go tests, the bake-off and `testaudio' read.
;;
;; A vocabulary part (awake, code-scopes, dictation) is a
;; pseudo-mode, `voxmacs-vocabulary-PART': its templates are
;; interactive under it, and its rules name it among their modes,
;; besides `global', which keeps them always active.  A rule that
;; differs between parts has a version per part, each contributing to
;; an open rule of its name and active under its own name, NAME@PART,
;; which `voxmacs-grammar--modes' turns on for the vocabularies where
;; that part's version wins.
;;
;; The export reads all this from phony: a slot's words from its
;; dictionary, a template's part from its interactive mode, a rule's
;; parts from its modes, and leaves out the templates and versions a
;; disabled module holds, which phony makes neither interactive nor
;; contributing.  A plain rule there is exported still, since phony's
;; grammar may still refer to it.
;; The macros record in `voxmacs-compat' only what phony has no place
;; for: the meanings, which dictionaries are renamable literals,
;; `:copy-of' and `:plain'.  A rule they recorded is the vocabulary's;
;; any other the user's.
;;
;; Each rule and template binds every element of its pattern and
;; evaluates to its bindings, as the target reader reads them, so a
;; user's rule that says a target gets it as voxmacs reads one.  The
;; helper parses what is said; phony parses only a user's rule, from
;; the words the helper gives it.
;;
;; A renamable literal is a dictionary of one entry, which
;; `voxmacs-grammar' fills with the literal as said now.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'phony)
(require 'voxmacs-compat)

(defvar voxmacs-phony--data nil
  "Plist of the vocabulary's settings that are not rules: :version,
:parts, :letters, :ordinals, :numbers, :drop, :sleep (the base's sleep
words), :chain, :mixes, :wake and :text (the meaning of free words).")

(eval-and-compile
  (defvar voxmacs-phony--set nil
    "(PREFIX . MODULE) of the command set whose definitions follow: the
prefix of its phony rules' names, a string, and the phony module they
are in.  `voxmacs-vocabulary-data' sets it.")

  (defun voxmacs-phony--prefix ()
    (or (car voxmacs-phony--set)
        (error "voxmacs: no command set; `voxmacs-vocabulary-data' names one first")))

  (defun voxmacs-phony-module ()
    "The phony module of the command set's definitions."
    (or (cdr voxmacs-phony--set)
        (error "voxmacs: no command set; `voxmacs-vocabulary-data' names one first"))))

(defun voxmacs-phony-modules ()
  "The command set's phony modules: none before one is named."
  (and voxmacs-phony--set (list (voxmacs-phony-module))))

(defmacro voxmacs-vocabulary-data (&rest plist)
  "Set the vocabulary's settings that are not rules to PLIST, and name the
command set the definitions that follow are of: its phony module,
:module, and the prefix of its rules' names, :prefix, a string.  See
`voxmacs-phony--data' for the rest.  The chain's separator and ender
become commands of their own, under `voxmacs-chain', which only the
parse uses: a chain is commands, separators and enders in an order
`voxmacs-grammar' allows."
  (let* ((chain (plist-get plist :chain))
         (module (or (plist-get plist :module) (error "voxmacs-vocabulary-data: no :module")))
         (prefix (or (plist-get plist :prefix) (error "voxmacs-vocabulary-data: no :prefix")))
         (separator (intern (concat prefix "chain/separator")))
         (ender (intern (concat prefix "chain/ender"))))
    `(progn
       (eval-and-compile (setq voxmacs-phony--set '(,prefix . ,module)))
       (phony-define-module ,module)
       (setq voxmacs-phony--data ',plist)
       (voxmacs-compat-define ',separator nil ',module)
       (phony-defun ,separator ,(plist-get chain :separator)
         :module ,module :interactive (voxmacs-chain)
         nil)
       (voxmacs-compat-define ',ender nil ',module)
       (phony-defun ,ender ,(plist-get chain :ender)
         :module ,module :interactive (voxmacs-chain)
         nil))))

(defun voxmacs-phony-data (key)
  "The vocabulary setting KEY, from `voxmacs-vocabulary-data'."
  (plist-get voxmacs-phony--data key))

(eval-and-compile
  (defun voxmacs-phony-symbol (name)
    "The phony rule for the slot or rule NAME, a string or symbol."
    (intern (format "%s%s" (voxmacs-phony--prefix) name)))

  (defun voxmacs-phony-literal-symbol (literal)
    "The phony dictionary for the renamable LITERAL, a string."
    (intern (format "%sliteral/%s" (voxmacs-phony--prefix) (string-replace " " "-" literal))))

  (defun voxmacs-phony--split (args)
    "Split ARGS into (KEYWORDS . REST): its leading keyword pairs and the rest."
    (let (keywords)
      (while (keywordp (car args))
        (push (pop args) keywords)
        (push (pop args) keywords))
      (cons (nreverse keywords) args)))

  (defun voxmacs-phony--bind (pattern plain specs)
    "PATTERN with every element bound to an argument, for `phony-defun'.
Strings in PLAIN, or every string when PLAIN is t, are plain words; other
strings are renamable literals.  SPECS is a cons whose car collects, newest
first, what each argument is: (:ref . NAME), (:literal . STRING), (:word
. STRING), (:text) or (:wake)."
    (cl-flet ((arg (spec form)
                (push spec (car specs))
                (list (intern (format "x%d" (1- (length (car specs))))) form)))
      (pcase pattern
        ('text (arg '(:text) 'phony--builtin-phrase))
        ('wake (arg '(:wake) (voxmacs-phony-symbol "wake")))
        ((pred symbolp) (arg (cons :ref (symbol-name pattern)) (voxmacs-phony-symbol pattern)))
        ((pred stringp)
         (if (or (eq plain t) (member pattern plain))
             (arg (cons :word pattern) pattern)
           (arg (cons :literal pattern) (voxmacs-phony-literal-symbol pattern))))
        ;; (? ...) reads as (32 ...).
        (`(,(or ?\s '\?) . ,rest) `(\? ,@(mapcar (lambda (p) (voxmacs-phony--bind p plain specs)) rest)))
        (`(| . ,rest) `(| ,@(mapcar (lambda (p) (voxmacs-phony--bind p plain specs)) rest)))
        (_ `(seq ,@(mapcar (lambda (p) (voxmacs-phony--bind p plain specs)) pattern))))))

  (defun voxmacs-phony--defun (name pattern plain properties module options &optional value)
    "A `phony-defun' of NAME in MODULE matching PATTERN, a list of
elements, whose value is its bindings, or VALUE, a function, of them.
PLAIN is as for `voxmacs-phony--bind'; PROPERTIES are voxmacs's and
OPTIONS more keyword arguments."
    (let* ((specs (list nil))
           (bound (mapcar (lambda (p) (voxmacs-phony--bind p plain specs)) pattern))
           (args (cl-loop for i below (length (car specs)) collect (intern (format "x%d" i)))))
      `(progn
         ,@(seq-keep (pcase-lambda (`(,kind . ,literal))
                       (when (eq kind :literal)
                         (let ((symbol (voxmacs-phony-literal-symbol literal)))
                           `(unless (voxmacs-compat-rule-property ',symbol :literal)
                              (voxmacs-compat-define ',symbol '(:literal ,literal) ',(voxmacs-phony-module))
                              (phony-define-dictionary ,symbol
                                :module ,(voxmacs-phony-module)
                                (voxmacs-phony--entries '(,literal)))))))
                     (car specs))
         (voxmacs-compat-define ',name ',properties ',module)
         (phony-defun ,name ,bound
           :module ,module
           ,@options
           ,(let ((bindings `(voxmacs-phony--bindings ,(vconcat (reverse (car specs))) (list ,@args))))
              (if value `(funcall #',value ,bindings) bindings)))))))

(defun voxmacs-phony--bindings (specs values)
  "The bindings of a match whose arguments, described by SPECS, have
VALUES, nil for those not matched.  A slot's value is its entry, a
rule's its bindings."
  (cl-loop for spec across specs for value in values
           when value
           append (pcase spec
                    (`(:ref . ,name) (list (cons name value)))
                    (`(:literal . ,literal) (list (cons (concat "{" literal "}") literal)))
                    ('(:text) (list (cons "text" value))))))

(defun voxmacs-phony--entries (entries)
  "A dictionary alist for the slot ENTRIES: each said as itself."
  (mapcar (lambda (entry) (cons entry entry)) entries))

(defmacro voxmacs-slot (name &rest args)
  "Define the slot NAME, a dictionary of words.  ARGS are keywords, then
the words.  Keywords give the slot's meanings (see `voxmacs-rule'):
  :action t        its word names the action
  :command STRING  it names the command: STRING, or its word when \"\"
  :field STRING    its word fills the command's field STRING
  :role STRING     what the command set's reader takes it for
  :copy-of SLOT    it has SLOT's words, and is emptied apart from it"
  (declare (indent 1))
  (pcase-let ((`(,keywords . ,words) (voxmacs-phony--split args)))
    `(progn
       (voxmacs-compat-define ',(voxmacs-phony-symbol name) ',keywords ',(voxmacs-phony-module))
       (phony-define-dictionary ,(voxmacs-phony-symbol name)
         :module ,(voxmacs-phony-module)
         ,(if-let* ((original (plist-get keywords :copy-of)))
              `(phony-dictionary-alist ',(voxmacs-phony-symbol original))
            `(voxmacs-phony--entries ',words))))))

(defmacro voxmacs-rule (name parts &rest args)
  "Define rule NAME of the vocabulary PARTS, a list of symbols.  ARGS are
keywords, then the rule's alternatives, each a pattern element or a list
of them in sequence.  An element is a slot or rule name, `text' for free
words, a string of plain words, (? ELEMENTS...) for optional ones or (|
ALTERNATIVES...).  Keywords give its meanings:
  :target STRING   it is a target, which takes the words of slot STRING,
                   or none when \"\"
  :command STRING  it names the command, as for `voxmacs-slot'
  :field STRING    it fills the command's field STRING
  :role STRING     as for `voxmacs-slot'
  :versioned t     each part has its own version of NAME, the first part
                   of a vocabulary winning
  :interface t     NAME is a phony interface, which a user's provider
                   replaces; the alternatives are its default provider,
                   NAME/default, and are what the vocabulary says
  :value FUNCTION  the rule's value is FUNCTION of its bindings
  :module MODULE   the phony module it is in, by default the command set's.
                   While MODULE is disabled a versioned rule's version is
                   left out of the export; any other rule is not"
  (declare (indent 2))
  (pcase-let* ((`(,keywords . ,alternatives) (voxmacs-phony--split args))
               (versioned (plist-get keywords :versioned))
               (interface (plist-get keywords :interface))
               (module (or (plist-get keywords :module) (voxmacs-phony-module)))
               (symbol (voxmacs-phony-symbol name))
               (version (if versioned (intern (format "%s@%s" symbol (car parts))) symbol))
               (properties (cl-loop for (k v) on keywords by #'cddr
                                    unless (memq k '(:versioned :module :interface :value)) append (list k v)))
               (pattern (if (cdr alternatives)
                            (list (cons '| (mapcar (lambda (a) (if (consp a) a (list a))) alternatives)))
                          (if (consp (car alternatives)) (car alternatives) alternatives)))
               (modes `(global ,@(mapcar #'voxmacs-phony-part-mode parts))))
    (when (and versioned interface)
      (error "voxmacs: rule %s cannot be both versioned and an interface" name))
    (if interface
        (let ((provider (intern (format "%s/default" symbol))))
          `(progn
             ,(voxmacs-phony--defun provider pattern t `(:provider-of ,symbol) module
                                    `(:interactive nil :mode ,modes) (plist-get keywords :value))
             (voxmacs-compat-define ',symbol '(:provider ,provider ,@properties) ',module)
             (phony-define-interface ,symbol :module ,module :default ,provider :mode ,modes)))
    `(progn
       ,@(when versioned
           `((unless (voxmacs-compat-defined-p ',symbol)
               (voxmacs-compat-define ',symbol nil ',(voxmacs-phony-module))
               (phony-define-open-rule ,symbol :module ,(voxmacs-phony-module)))))
       ,(voxmacs-phony--defun
         version
         pattern
         t
         properties
         module
         `(:interactive nil
           ,@(if versioned
                 `(:contributes-to ,symbol :mode (,version))
               ;; Always active, as phony's own rules: the parts are only read.
               `(:mode ,modes)))
         (plist-get keywords :value))))))

(eval-and-compile
  (defun voxmacs-phony-part-mode (part)
    "The pseudo-mode of the vocabulary PART, a symbol."
    (intern (format "voxmacs-vocabulary-%s" part)))

  (defun voxmacs-phony--slug (pattern)
    "PATTERN's words and names, joined by dashes."
    (mapconcat (lambda (p)
                 (pcase p
                   ((pred stringp) (string-replace " " "-" p))
                   ((pred symbolp) (symbol-name p))
                   (`(,(or ?\s '\? '|) . ,rest) (voxmacs-phony--slug rest))
                   (_ (voxmacs-phony--slug p))))
               pattern "-")))

(defmacro voxmacs-template (part pattern &rest keywords)
  "Define a template of the vocabulary PART: a command matching PATTERN,
a list of elements as for `voxmacs-rule'.  Its strings are renamable
literals, which name the command when nothing before them does, except
the plain words listed in the keyword :plain.  The keyword :module names
its phony module, by default the command set's.  The rule is named
PART/WORDS after the command set's prefix, WORDS its pattern's words and
names."
  (declare (indent 1))
  (voxmacs-phony--defun (intern (format "%s%s/%s" (voxmacs-phony--prefix) part (voxmacs-phony--slug pattern)))
                        pattern (plist-get keywords :plain)
                        (when-let* ((plain (plist-get keywords :plain))) `(:plain ,plain))
                        (or (plist-get keywords :module) (voxmacs-phony-module))
                        `(:interactive (,(voxmacs-phony-part-mode part)))))

;;;; Export

(defun voxmacs-phony--name (symbol)
  "The vocabulary's name for its phony rule SYMBOL: a version's is its
rule's."
  (if (eq symbol 'phony--builtin-phrase)
      "text"
    (replace-regexp-in-string "@.*\\'" "" (string-remove-prefix (voxmacs-phony--prefix) (symbol-name symbol)))))

(defun voxmacs-phony--literal (symbol grammar)
  "The renamable literal whose dictionary is SYMBOL in GRAMMAR, or nil."
  (and (not (eq symbol 'phony--builtin-phrase))
       (plist-get (voxmacs-compat-rule-properties symbol grammar) :literal)))

(defun voxmacs-phony--text (pattern word reference rule)
  "PATTERN, from `voxmacs-compat-rule-pattern', as vocabulary text: a sequence's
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
                  (_ (error "voxmacs: cannot export pattern %S" p))))
              (repeat (once)
                (cond ((equal once "<text>") once)
                      ((string-match-p "\\`\\(<[^<> ]+>\\|[^][{}<> ]+\\)\\'" once) (concat once "+"))
                      (t (concat (funcall rule (list once)) "+")))))
    (text pattern)))

(defun voxmacs-phony--rule-name (prefix alternatives)
  "The name, starting with PREFIX, of a rule made for ALTERNATIVES."
  (concat prefix (substring (secure-hash 'sha1 (string-join alternatives "|")) 0 16)))

(defun voxmacs-phony--made-rules (made)
  "MADE, rules as (NAME . ALTERNATIVES) newest first, oldest first and
once each.  Two alternative groups named alike are an error."
  (let ((rules (reverse (delete-dups made))))
    (when-let* ((clash (seq-find (lambda (r) (assoc (car r) (cdr (member r rules)))) rules)))
      (error "voxmacs: two alternative groups share the rule name %s" (car clash)))
    rules))

(defun voxmacs-phony--top (pattern)
  "PATTERN's alternatives when it is one (| ...), else PATTERN alone."
  (pcase pattern
    ((or `(seq (| . ,alternatives)) `(seq (,(pred symbolp) (| . ,alternatives)))) alternatives)
    (_ (list pattern))))

(defun voxmacs-phony--reference (symbol grammar)
  "How the vocabulary refers to the voxmacs rule SYMBOL of GRAMMAR."
  (if-let* ((literal (voxmacs-phony--literal symbol grammar)))
      (format "{%s}" literal)
    (format "<%s>" (voxmacs-phony--name symbol))))

(defun voxmacs-phony--render (pattern grammar plain &optional made)
  "PATTERN, from `voxmacs-compat-rule-pattern', as template text.  Strings are
plain words when PLAIN is t or they are in PLAIN, {literals} otherwise.
The rules it makes are pushed onto the car of MADE, as (NAME
. ALTERNATIVES)."
  (voxmacs-phony--text pattern
                       (lambda (s) (if (or (eq plain t) (member s plain)) s (format "{%s}" s)))
                       (lambda (symbol) (voxmacs-phony--reference symbol grammar))
                       (lambda (alternatives)
                         (let ((name (voxmacs-phony--rule-name "alt-" alternatives)))
                           (when made (push (cons name alternatives) (car made)))
                           (format "<%s>" name)))))

(defun voxmacs-phony--alternatives (name grammar &optional made)
  "Rule NAME's alternatives in GRAMMAR, an interface's those of its
default provider, as template text, MADE as for `voxmacs-phony--render'."
  (let ((rule (or (plist-get (voxmacs-compat-rule-properties name grammar) :provider) name)))
    (mapcar (lambda (a) (voxmacs-phony--render a grammar t made))
            (voxmacs-phony--top (voxmacs-compat-rule-pattern rule grammar)))))

(defun voxmacs-phony--parts (modes)
  "The vocabulary parts, as symbols, of the pseudo-modes in MODES."
  (seq-keep (lambda (mode)
              (let ((name (symbol-name mode)))
                (and (string-prefix-p "voxmacs-vocabulary-" name)
                     (intern (string-remove-prefix "voxmacs-vocabulary-" name)))))
            modes))

(defun voxmacs-phony--walk (grammar)
  "The rules of GRAMMAR that are exported, in definition order, each as
(NAME KIND . PARTS).  KIND is `slot' for a slot of the vocabulary,
`rule' for its rule, a version of one or an interface, said by its
default provider, `template' for its template,
and `user' for a user's interactive procedure rule; PARTS are the
vocabulary parts a rule or template is of.  A template, a version or a
user's rule in a disabled module is left out."
  (let ((versions (make-hash-table :test #'eq))
        (names (voxmacs-compat-rule-names grammar)))
    (dolist (name names)
      (when (and (voxmacs-compat-defined-p name grammar) (eq (voxmacs-compat-rule-type name grammar) 'open))
        (dolist (version (voxmacs-compat-rule-alternatives name grammar))
          (puthash version t versions))))
    (seq-keep
     (lambda (name)
       (let ((type (voxmacs-compat-rule-type name grammar))
             (props (voxmacs-compat-rule-properties name grammar)))
         (cond
          ((not (voxmacs-compat-defined-p name grammar))
           (and (eq type 'procedure) (voxmacs-compat-rule-interactive-modes name grammar)
                (list name 'user)))
          ((eq type 'dictionary)
           (unless (or (plist-get props :literal) (eq name (voxmacs-phony-symbol "wake")))
             (list name 'slot)))
          ((eq type 'interface)
           (when-let* ((parts (voxmacs-phony--parts (voxmacs-compat-rule-modes name grammar))))
             (cons name (cons 'rule parts))))
          ((not (eq type 'procedure)) nil)
          ((plist-get props :provider-of) nil)
          ((voxmacs-compat-rule-wrapped-p name grammar)
           (when-let* ((parts (voxmacs-phony--parts (voxmacs-compat-rule-interactive-modes name grammar))))
             (cons name (cons 'template parts))))
          ((gethash name versions)
           (let ((mode (symbol-name (car (voxmacs-compat-rule-modes name grammar)))))
             (list name 'rule (intern (substring mode (1+ (string-search "@" mode)))))))
          (t (when-let* ((parts (voxmacs-phony--parts (voxmacs-compat-rule-modes name grammar))))
               (cons name (cons 'rule parts)))))))
     names)))

(defun voxmacs-phony--part (part walked grammar)
  "The vocabulary PART of GRAMMAR, whose rules WALKED are from
`voxmacs-phony--walk', as (PART RULES TEMPLATES): an alist of its rules'
names and alternatives, with the rules export made, and a list of its
templates."
  (let* ((made (list nil))
         (of (lambda (kind)
               (seq-keep (pcase-lambda (`(,name ,k . ,parts)) (and (eq k kind) (memq part parts) name))
                         walked)))
         (own (mapcar (lambda (name)
                        (cons (voxmacs-phony--name name)
                              (vconcat (voxmacs-phony--alternatives name grammar made))))
                      (funcall of 'rule)))
         (templates (mapcar (lambda (name)
                              (voxmacs-phony--render (voxmacs-compat-rule-pattern name grammar) grammar
                                                     (plist-get (voxmacs-compat-rule-properties name grammar) :plain)
                                                     made))
                            (funcall of 'template))))
    (list part
          (append own (mapcar (pcase-lambda (`(,name . ,alternatives)) (cons name (vconcat alternatives)))
                              (voxmacs-phony--made-rules (car made))))
          templates)))

(defun voxmacs-phony-vocabulary (grammar)
  "The vocabulary file's contents for the finalized phony GRAMMAR, as an
alist in the order the file has its keys.  A key whose members' order
means nothing has them sorted, so the file changes only when what it
says does."
  (let* ((walked (voxmacs-phony--walk grammar))
         (meant (seq-keep (pcase-lambda (`(,name ,kind . ,_))
                            (when (memq kind '(slot rule))
                              (cons name (voxmacs-compat-rule-properties name grammar))))
                          walked))
         (named (lambda (key)
                  (seq-keep (pcase-lambda (`(,name . ,props))
                              (and (plist-member props key)
                                   (cons (voxmacs-phony--name name) (plist-get props key))))
                            meant)))
         (text (voxmacs-phony-data :text))
         (rendered (mapcar (lambda (part) (voxmacs-phony--part part walked grammar))
                           (voxmacs-phony-data :parts))))
    `((version . ,(voxmacs-phony-data :version))
      (slots . ,(voxmacs-phony--sorted (seq-keep (pcase-lambda (`(,name ,kind . ,_))
                            (when (and (eq kind 'slot)
                                       (not (plist-get (voxmacs-compat-rule-properties name grammar) :copy-of)))
                              (cons (voxmacs-phony--name name)
                                    (vconcat (voxmacs-compat-dictionary-words name grammar)))))
                          walked)))
      (copies . ,(voxmacs-phony--sorted (funcall named :copy-of)))
      (letters . ,(voxmacs-phony-data :letters))
      (ordinals . ,(voxmacs-phony-data :ordinals))
      (numbers . ,(voxmacs-phony-data :numbers))
      (drop . ,(voxmacs-phony-data :drop))
      (sleep . ,(voxmacs-phony-data :sleep))
      (chain . ,(let ((chain (voxmacs-phony-data :chain)))
                  `((separator . ,(plist-get chain :separator))
                    (ender . ,(plist-get chain :ender))
                    (vocabularies . ,(vconcat (mapcar #'symbol-name (plist-get chain :vocabularies))))
                    (ends . ,(vconcat (plist-get chain :ends))))))
      (mixes . ,(mapcar (lambda (mix) (cons (car mix) (vconcat (mapcar #'symbol-name (cdr mix)))))
                        (voxmacs-phony-data :mixes)))
      (meanings
       (targets . ,(voxmacs-phony--sorted (funcall named :target)))
       (actions . ,(vconcat (mapcar #'car (seq-filter #'cdr (funcall named :action)))))
       (commands . ,(voxmacs-phony--sorted (append (funcall named :command) (list (cons "text" (plist-get text :command))))))
       (fields . ,(voxmacs-phony--sorted (append (funcall named :field) (list (cons "text" (plist-get text :field))))))
       (roles . ,(let ((roles (seq-uniq (funcall named :role))))
                   (when-let* ((twice (seq-find (lambda (r) (cdr (assoc (car r) (cdr (member r roles))))) roles)))
                     (error "%s has two roles" (car twice)))
                   (voxmacs-phony--sorted roles))))
      (wake . ,(let ((wake (voxmacs-phony-data :wake)))
                 `((phrase . ,(plist-get wake :phrase))
                   (candidates . ,(vconcat (plist-get wake :candidates))))))
      (rules . ,(voxmacs-phony--sorted
                 (seq-keep (pcase-lambda (`(,part ,rules ,_)) (and rules (cons part (voxmacs-phony--sorted rules))))
                           rendered)))
      (templates . ,(voxmacs-phony--sorted
                     (seq-keep (pcase-lambda (`(,part ,_ ,templates)) (and templates (cons part (vconcat templates))))
                               rendered))))))

(defun voxmacs-phony--sorted (alist)
  "ALIST sorted by its keys' names, a key given twice kept in its order."
  (sort alist :key (lambda (entry) (format "%s" (car entry)))))

(defun voxmacs-phony--json (value indent)
  "VALUE as JSON, indented by INDENT spaces, each array item and object
member on its own line.  An alist is an object, a vector an array."
  (let ((inner (make-string (+ indent 2) ?\s)))
    (cond
     ((stringp value) (json-serialize value))
     ((and value (symbolp value)) (json-serialize (symbol-name value)))
     ((numberp value) (number-to-string value))
     ((vectorp value)
      (if (zerop (length value)) "[]"
        (concat "[\n" (mapconcat (lambda (v) (concat inner (voxmacs-phony--json v (+ indent 2)))) value ",\n")
                "\n" (make-string indent ?\s) "]")))
     ((null value) "{}")
     (t (concat "{\n"
                (mapconcat (pcase-lambda (`(,k . ,v))
                             (concat inner (json-serialize (format "%s" k)) ": " (voxmacs-phony--json v (+ indent 2))))
                           value ",\n")
                "\n" (make-string indent ?\s) "}")))))

;;;; User rules

(defun voxmacs-phony-user-slot (dictionary)
  "The slot a user's DICTIONARY, a symbol, is said through."
  (format "user-%s" dictionary))

(defun voxmacs-phony--user-text (pattern grammar exported needs)
  "PATTERN, of a user's rule in GRAMMAR, as vocabulary text.  What it
needs is added to NEEDS, a cons (RULES . DICTIONARIES): RULES an alist
of rule names and alternatives, DICTIONARIES symbols.  EXPORTED, a hash
table, keeps each rule referred to as (TEXT . NEEDS), or the reason it
cannot be said.  Throw `unsayable' with the reason when the vocabulary
cannot say it."
  (voxmacs-phony--text
   pattern
   (lambda (s) (string-join (split-string (downcase s)) " "))
   (lambda (symbol) (voxmacs-phony--user-reference symbol grammar exported needs))
   (lambda (alternatives)
     (let ((name (voxmacs-phony--rule-name "user-alt/" alternatives)))
       (push (cons name alternatives) (car needs))
       (format "<%s>" name)))))

(defun voxmacs-phony--vocabulary-p (symbol grammar)
  "Whether the rule SYMBOL of GRAMMAR is a slot, rule or literal of the
vocabulary, rather than a template, an interface's default provider, which
a user's provider replaces, or a user's."
  (and (voxmacs-compat-defined-p symbol grammar)
       (not (voxmacs-compat-rule-wrapped-p symbol grammar))
       (not (plist-get (voxmacs-compat-rule-properties symbol grammar) :provider-of))))

(defun voxmacs-phony--user-reference (symbol grammar exported needs)
  "The text of a reference to the rule SYMBOL from a user's rule, as
`voxmacs-phony--user-text' has it.  A voxmacs rule is said by its words,
an interface by its provider, a dictionary by its `user-' slot, a
procedure rule with one alternative in place and other rules as rules of
their own."
  (pcase symbol
    ('phony--builtin-phrase "<text>")
    ('phony--builtin-word "<word>")
    ((guard (not (voxmacs-compat-rule-defined-p symbol grammar)))
     (throw 'unsayable (format "`%s' is not defined" symbol)))
    ((guard (voxmacs-phony--vocabulary-p symbol grammar)) (voxmacs-phony--reference symbol grammar))
    (_
     (pcase (voxmacs-compat-rule-type symbol grammar)
       ('dictionary (push symbol (cdr needs)) (format "<%s>" (voxmacs-phony-user-slot symbol)))
       ('interface
        (voxmacs-phony--user-reference (or (voxmacs-compat-interface-provider symbol grammar)
                                           (throw 'unsayable (format "`%s' has no provider" symbol)))
                                       grammar exported needs))
       (_
        (pcase-let ((`(,text . ,more) (voxmacs-phony--user-rule symbol grammar exported)))
          (voxmacs-phony--add-needs needs more)
          text))))))

(defun voxmacs-phony--add-needs (needs more)
  "Add the rules and dictionaries of MORE to NEEDS, both as for
`voxmacs-phony--user-text'."
  (setcar needs (append (car more) (car needs)))
  (setcdr needs (append (cdr more) (cdr needs))))

(defun voxmacs-phony--user-rule (symbol grammar exported)
  "The procedure or open rule SYMBOL of GRAMMAR as (TEXT . NEEDS), as
`voxmacs-phony--user-text' has them, from EXPORTED when it is there."
  (pcase (gethash symbol exported)
    ('visiting (throw 'unsayable (format "`%s' refers to itself" symbol)))
    ((and (pred stringp) reason) (throw 'unsayable reason))
    ((and (pred consp) done) done)
    (_
     (puthash symbol 'visiting exported)
     (let ((done
            (catch 'unsayable
              (let* ((needs (list nil))
                     (procedure (eq (voxmacs-compat-rule-type symbol grammar) 'procedure))
                     (alternatives
                      (if procedure
                          (mapcar (lambda (p) (voxmacs-phony--user-text p grammar exported needs))
                                  (voxmacs-phony--top (voxmacs-compat-rule-pattern symbol grammar)))
                        (voxmacs-phony--user-open symbol grammar exported needs)))
                     (name (format "user-rule/%s" symbol)))
                (cond
                 ((and procedure (null (cdr alternatives))) (cons (car alternatives) needs))
                 (t (cons (format "<%s>" name) (cons (cons (cons name alternatives) (car needs)) (cdr needs)))))))))
       (puthash symbol done exported)
       (if (stringp done) (throw 'unsayable done) done)))))

(defun voxmacs-phony--user-open (symbol grammar exported needs)
  "The alternatives of the open rule SYMBOL of GRAMMAR that can be said,
as `voxmacs-phony--user-text' has them, or throw why none can."
  (let (reason)
    (or (seq-keep (lambda (alternative)
                    (let* ((more (list nil))
                           (text (catch 'unsayable
                                   (list (voxmacs-phony--user-reference alternative grammar exported more)))))
                      (if (stringp text)
                          (ignore (setq reason (or reason text)))
                        (voxmacs-phony--add-needs needs more)
                        (car text))))
                  (voxmacs-compat-rule-alternatives symbol grammar))
        (throw 'unsayable (or reason (format "`%s' has no alternatives" symbol))))))

(defun voxmacs-phony--user-command (name grammar exported)
  "The user's rule NAME of GRAMMAR as (:templates TEMPLATES :rules RULES
:dictionaries DICTIONARIES :anchors ANCHORS), or (:unsayable REASON).
ANCHORS are as `voxmacs-compat-rule-anchors' gives them.  EXPORTED is as
for `voxmacs-phony--user-text'."
  (let* ((needs (list nil))
         (templates (catch 'unsayable
                      (mapcar (lambda (p) (voxmacs-phony--user-text p grammar exported needs))
                              (voxmacs-phony--top (voxmacs-compat-rule-pattern name grammar))))))
    (cond
     ((stringp templates) (list :unsayable templates))
     (t (list :templates (delete-dups templates)
              :rules (voxmacs-phony--made-rules (car needs))
              :dictionaries (reverse (delete-dups (cdr needs)))
              :anchors (voxmacs-compat-rule-anchors name grammar))))))

(defun voxmacs-phony-user-rules (grammar)
  "The user's interactive procedure rules of GRAMMAR, as an alist of (NAME
. EXPORT), EXPORT from `voxmacs-phony--user-command'."
  (let ((exported (make-hash-table :test #'eq)))
    (seq-keep (pcase-lambda (`(,name ,kind . ,_))
                (when (eq kind 'user)
                  (cons name (voxmacs-phony--user-command name grammar exported))))
              (voxmacs-phony--walk grammar))))

(defun voxmacs-phony-user-providers (grammar)
  "The user's providers of the vocabulary's interfaces in GRAMMAR, which
replace their default ones, as an alist of (INTERFACE . EXPORT): EXPORT
is (:provider RULE :alternatives ALTERNATIVES :rules RULES :dictionaries
DICTIONARIES), as for `voxmacs-phony--user-command', or (:provider RULE
:unsayable REASON)."
  (let ((exported (make-hash-table :test #'eq)))
    (seq-keep
     (pcase-lambda (`(,name ,kind . ,_))
       (when-let* (((eq kind 'rule))
                   ((eq (voxmacs-compat-rule-type name grammar) 'interface))
                   (provider (voxmacs-compat-interface-provider name grammar))
                   ((not (voxmacs-compat-defined-p provider grammar))))
         (let* ((needs (list nil))
                (alternatives
                 (catch 'unsayable
                   (unless (eq (voxmacs-compat-rule-type provider grammar) 'procedure)
                     (throw 'unsayable (format "`%s' provides `%s' but is no `phony-defun'" provider name)))
                   (mapcar (lambda (p) (voxmacs-phony--user-text p grammar exported needs))
                           (voxmacs-phony--top (voxmacs-compat-rule-pattern provider grammar))))))
           (cons name
                 (if (stringp alternatives)
                     (list :provider provider :unsayable alternatives)
                   (list :provider provider
                         :alternatives (delete-dups alternatives)
                         :rules (voxmacs-phony--made-rules (car needs))
                         :dictionaries (reverse (delete-dups (cdr needs)))))))))
     (voxmacs-phony--walk grammar))))

(defun voxmacs-phony-template-p (name grammar)
  "Whether the rule NAME of GRAMMAR is a template of the vocabulary."
  (and (voxmacs-compat-defined-p name grammar)
       (voxmacs-phony--parts (voxmacs-compat-rule-wrapper-modes name grammar))
       t))

(defun voxmacs-phony-grammar ()
  "The finalized grammar of the current definitions with the vocabulary's
module enabled, which its export reads."
  (voxmacs-compat-grammar (voxmacs-phony-modules)))

(defun voxmacs-phony-left-out (grammar &optional commands)
  "Warnings of the user's rules of GRAMMAR that voxmacs cannot say.
COMMANDS, if given, are what `voxmacs-phony-user-rules' gives for it."
  (seq-keep (pcase-lambda (`(,name . ,export))
              (when-let* ((reason (plist-get export :unsayable)))
                (format "voxmacs leaves out `%s': %s" name reason)))
            (or commands (voxmacs-phony-user-rules grammar))))

(defun voxmacs-phony-vocabulary-json (grammar)
  "The vocabulary of GRAMMAR as JSON text, as the vocabulary file has it."
  (voxmacs-phony--json (voxmacs-phony-vocabulary grammar) 0))

(defun voxmacs-phony-write (path)
  "Write the vocabulary file of the current definitions to PATH."
  (with-temp-file path
    (insert (voxmacs-phony-vocabulary-json (voxmacs-phony-grammar)) "\n")))

(provide 'voxmacs-phony)
;;; voxmacs-phony.el ends here
