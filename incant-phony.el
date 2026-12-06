;;; voxmacs-phony.el --- The voxmacs grammar as phony rules -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; voxmacs defines its grammar with phony: each slot is a dictionary,
;; each rule and template a procedure rule, in the `voxmacs' module.
;; `voxmacs-vocabulary.el' holds the definitions, written with the
;; macros here.  This file also makes voxmacs a phony recognition
;; engine, `voxmacs', whose export writes the vocabulary file the Go
;; helper, the bake-off and `testaudio' read.
;;
;; A vocabulary part (awake, code-scopes, dictation, asleep) is a
;; pseudo-mode, `voxmacs-vocabulary-PART': its templates are
;; interactive under it.  A rule that differs between parts has a
;; version per part, each contributing to an open rule of its name and
;; active under its own name, which `voxmacs-phony-modes' turns on for
;; the vocabularies where that part's version wins.
;;
;; Each rule and template binds every element of its pattern and
;; evaluates to (BINDINGS . WORDS): the bindings the grammar's meanings
;; read, as `voxmacs-grammar-parse' has them, and the words said.
;;
;; A renamable literal is a dictionary of one entry, which
;; `voxmacs-grammar' fills with the literal as said now.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'phony)
(require 'phony-engine)

(phony-define-module voxmacs)

(defvar voxmacs-phony--data nil
  "Plist of the vocabulary's settings that are not rules: :version,
:parts, :letters, :ordinals, :numbers, :drop, :chain, :mixes, :wake and
:text (the meaning of free words).")

(defmacro voxmacs-vocabulary-data (&rest plist)
  "Set the vocabulary's settings that are not rules to PLIST.
See `voxmacs-phony--data'.  The chain's separator and ender become
commands of their own, under `voxmacs-chain', which only the parse
uses: a chain is commands, separators and enders in an order
`voxmacs-grammar' allows."
  (let ((chain (plist-get plist :chain)))
    `(progn
       (setq voxmacs-phony--data ',plist)
       (phony-defun voxmacs-chain/separator ,(plist-get chain :separator)
         :module voxmacs :interactive (voxmacs-chain) :properties (:chain separator)
         nil)
       (phony-defun voxmacs-chain/ender ,(plist-get chain :ender)
         :module voxmacs :interactive (voxmacs-chain) :properties (:chain ender)
         nil))))

(defun voxmacs-phony-data (key)
  "The vocabulary setting KEY, from `voxmacs-vocabulary-data'."
  (plist-get voxmacs-phony--data key))

(eval-and-compile
  (defun voxmacs-phony-symbol (name)
    "The phony rule for the slot or rule NAME, a string or symbol."
    (intern (format "voxmacs-%s" name)))

  (defun voxmacs-phony-literal-symbol (literal)
    "The phony dictionary for the renamable LITERAL, a string."
    (intern (format "voxmacs-literal/%s" (string-replace " " "-" literal))))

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

  (defun voxmacs-phony--defun (name pattern plain options)
    "A `phony-defun' of NAME matching PATTERN, a list of elements, whose
value is (BINDINGS . WORDS).  PLAIN is as for `voxmacs-phony--bind';
OPTIONS are more keyword arguments."
    (let* ((specs (list nil))
           (bound (mapcar (lambda (p) (voxmacs-phony--bind p plain specs)) pattern))
           (args (cl-loop for i below (length (car specs)) collect (intern (format "x%d" i)))))
      `(progn
         ,@(seq-keep (pcase-lambda (`(,kind . ,literal))
                       (when (eq kind :literal)
                         `(unless (phony-rule-property ',(voxmacs-phony-literal-symbol literal) :literal)
                            (phony-define-dictionary ,(voxmacs-phony-literal-symbol literal)
                              :module voxmacs :properties (:literal ,literal)
                              (voxmacs-phony--entries '(,literal))))))
                     (car specs))
         (phony-defun ,name ,bound
           :module voxmacs
           ,@options
           (voxmacs-phony--result ,(vconcat (reverse (car specs))) (list ,@args)))))))

(defun voxmacs-phony--result (specs values)
  "(BINDINGS . WORDS) of a match whose arguments, described by SPECS, have
VALUES, nil for those not matched."
  (let (bindings words)
    (cl-loop
     for spec across specs for value in values when value
     do (pcase spec
          (`(:ref . ,name)
           (if (stringp (car value))
               ;; A slot's value is (ENTRY . SPOKEN).
               (progn (push (cons name (car value)) bindings)
                      (push (cdr value) words))
             (push (cons name (car value)) bindings)
             (push (string-join (cdr value) " ") words)))
          (`(:literal . ,literal)
           (push (cons (concat "{" literal "}") literal) bindings)
           (push (cdr value) words))
          (`(:word . ,word) (push word words))
          ('(:wake) (push (cdr value) words))
          ('(:text) (push (cons "text" value) bindings)
                    (push value words))))
    (cons (nreverse bindings) (split-string (string-join (nreverse words) " ")))))

(defun voxmacs-phony--entries (entries)
  "A dictionary alist for the slot ENTRIES: each said as itself."
  (mapcar (lambda (entry) (cons entry (cons entry entry))) entries))

(defmacro voxmacs-slot (name &rest args)
  "Define the slot NAME, a dictionary of words.  ARGS are keywords, then
the words.  Keywords give the slot's meanings (see `voxmacs-rule'):
  :action t        its word names the action
  :command STRING  it names the command: STRING, or its word when \"\"
  :field STRING    its word fills the command's field STRING
  :copy-of SLOT    it has SLOT's words, and is emptied apart from it"
  (declare (indent 1))
  (pcase-let ((`(,keywords . ,words) (voxmacs-phony--split args)))
    `(phony-define-dictionary ,(voxmacs-phony-symbol name)
       :module voxmacs
       :properties (:voxmacs-name ,(symbol-name name) :words ,words ,@keywords)
       ,(if-let* ((original (plist-get keywords :copy-of)))
            `(phony-dictionary-alist ',(voxmacs-phony-symbol original))
          `(voxmacs-phony--entries ',words)))))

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
  :versioned t     each part has its own version of NAME, the first part
                   of a vocabulary winning"
  (declare (indent 2))
  (pcase-let* ((`(,keywords . ,alternatives) (voxmacs-phony--split args))
               (versioned (plist-get keywords :versioned))
               (symbol (voxmacs-phony-symbol name))
               (version (if versioned (intern (format "%s@%s" symbol (car parts))) symbol))
               (properties `(:voxmacs-name ,(symbol-name name) :parts ,parts
                                           ,@(cl-loop for (k v) on keywords by #'cddr
                                                      unless (eq k :versioned) append (list k v)))))
    `(progn
       ,@(when versioned
           `((unless (phony-rule-property ',symbol :voxmacs-name)
               (phony-define-open-rule ,symbol
                 :module voxmacs
                 :properties (:voxmacs-name ,(symbol-name name) :dispatch t)))))
       ,(voxmacs-phony--defun
         version
         (if (cdr alternatives)
             (list (cons '| (mapcar (lambda (a) (if (consp a) a (list a))) alternatives)))
           (if (consp (car alternatives)) (car alternatives) alternatives))
         t
         `(:interactive nil
           ,@(when versioned `(:contributes-to ,symbol :mode (,version)))
           :properties ,properties)))))

(eval-and-compile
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
the plain words listed in the keyword :plain.  The rule is named
voxmacs-PART/WORDS, WORDS its pattern's words and names."
  (declare (indent 1))
  (voxmacs-phony--defun (intern (format "voxmacs-%s/%s" part (voxmacs-phony--slug pattern)))
                        pattern (plist-get keywords :plain)
                        `(:interactive (,(intern (format "voxmacs-vocabulary-%s" part)))
                          :properties (:part ,part :plain ,(plist-get keywords :plain)))))

;;;; Export

(defun voxmacs-phony--name (symbol grammar)
  "The vocabulary's name for the phony rule SYMBOL in GRAMMAR."
  (pcase symbol
    ('phony--builtin-phrase "text")
    ((guard (eq symbol (voxmacs-phony-symbol "wake"))) "wake")
    (_ (or (plist-get (phony-rule-properties symbol grammar) :voxmacs-name)
           (symbol-name symbol)))))

(defun voxmacs-phony--literal (symbol grammar)
  "The renamable literal whose dictionary is SYMBOL in GRAMMAR, or nil."
  (and (not (eq symbol 'phony--builtin-phrase))
       (plist-get (phony-rule-properties symbol grammar) :literal)))

(defun voxmacs-phony--render (pattern grammar plain)
  "PATTERN, from `phony-rule-pattern', as template text.  Strings are
plain words when PLAIN is t or they are in PLAIN, {literals} otherwise."
  (pcase pattern
    ((pred stringp) (if (or (eq plain t) (member pattern plain)) pattern (format "{%s}" pattern)))
    ((pred symbolp) (if-let* ((literal (voxmacs-phony--literal pattern grammar)))
                        (format "{%s}" literal)
                      (format "<%s>" (voxmacs-phony--name pattern grammar))))
    (`(seq . ,items) (mapconcat (lambda (p) (voxmacs-phony--render p grammar plain)) items " "))
    (`(\? ,item) (format "[%s]" (voxmacs-phony--render item grammar plain)))
    (`(,(pred symbolp) ,inner) (voxmacs-phony--render inner grammar plain))
    (_ (error "voxmacs: cannot export pattern %S" pattern))))

(defun voxmacs-phony--alternatives (name grammar)
  "Rule NAME's alternatives in GRAMMAR, as template text."
  (let ((pattern (phony-rule-pattern name grammar)))
    (pcase pattern
      (`(seq (| . ,alternatives)) (mapcar (lambda (a) (voxmacs-phony--render a grammar t)) alternatives))
      (_ (list (voxmacs-phony--render pattern grammar t))))))

(defun voxmacs-phony--vocabulary-rules (grammar)
  "The voxmacs rules of GRAMMAR, in definition order, and their properties."
  (seq-keep (lambda (name)
              (let ((props (phony-rule-properties name grammar)))
                (when (or (plist-get props :voxmacs-name) (plist-get props :part))
                  (cons name props))))
            (phony-grammar-rule-names grammar)))

(defun voxmacs-phony-vocabulary (grammar)
  "The vocabulary file's contents for the finalized phony GRAMMAR, as an
alist in the order the file has its keys."
  (let* ((rules (voxmacs-phony--vocabulary-rules grammar))
         (slots (seq-filter (lambda (r) (eq (phony-rule-type (car r) grammar) 'dictionary)) rules))
         (named (lambda (key)
                  (seq-keep (pcase-lambda (`(,name . ,props))
                              (and (plist-member props key) (not (eq name (voxmacs-phony-symbol "wake")))
                                   (cons (plist-get props :voxmacs-name) (plist-get props key))))
                            rules)))
         (text (voxmacs-phony-data :text))
         (parts (voxmacs-phony-data :parts)))
    `((version . ,(voxmacs-phony-data :version))
      (slots . ,(seq-keep (pcase-lambda (`(,name . ,props))
                            (unless (or (plist-get props :copy-of) (eq name (voxmacs-phony-symbol "wake")))
                              (cons (plist-get props :voxmacs-name) (vconcat (plist-get props :words)))))
                          slots))
      (copies . ,(funcall named :copy-of))
      (letters . ,(voxmacs-phony-data :letters))
      (ordinals . ,(voxmacs-phony-data :ordinals))
      (numbers . ,(voxmacs-phony-data :numbers))
      (drop . ,(voxmacs-phony-data :drop))
      (chain . ,(let ((chain (voxmacs-phony-data :chain)))
                  `((separator . ,(plist-get chain :separator))
                    (ender . ,(plist-get chain :ender))
                    (vocabularies . ,(vconcat (mapcar #'symbol-name (plist-get chain :vocabularies))))
                    (ends . ,(vconcat (plist-get chain :ends))))))
      (mixes . ,(mapcar (lambda (mix) (cons (car mix) (vconcat (mapcar #'symbol-name (cdr mix)))))
                        (voxmacs-phony-data :mixes)))
      (meanings
       (targets . ,(funcall named :target))
       (actions . ,(vconcat (mapcar #'car (seq-filter #'cdr (funcall named :action)))))
       (commands . ,(append (funcall named :command) (list (cons "text" (plist-get text :command)))))
       (fields . ,(append (funcall named :field) (list (cons "text" (plist-get text :field))))))
      (wake . ,(let ((wake (voxmacs-phony-data :wake)))
                 `((phrase . ,(plist-get wake :phrase))
                   (candidates . ,(vconcat (plist-get wake :candidates))))))
      (rules . ,(seq-keep
                 (lambda (part)
                   (when-let* ((of-part (seq-filter (pcase-lambda (`(,name . ,props))
                                                      (and (memq part (plist-get props :parts))
                                                           (eq (phony-rule-type name grammar) 'procedure)))
                                                    rules)))
                     (cons part (mapcar (pcase-lambda (`(,name . ,props))
                                          (cons (plist-get props :voxmacs-name)
                                                (vconcat (voxmacs-phony--alternatives name grammar))))
                                        of-part))))
                 parts))
      (templates . ,(seq-keep
                     (lambda (part)
                       (when-let* ((of-part (seq-filter (lambda (r) (eq (plist-get (cdr r) :part) part)) rules)))
                         (cons part (vconcat
                                     (mapcar (pcase-lambda (`(,name . ,props))
                                               (voxmacs-phony--render (phony-rule-pattern name grammar)
                                                                      grammar (plist-get props :plain)))
                                             of-part)))))
                     parts)))))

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

(defconst voxmacs-phony--most-templates 64
  "The most templates one user rule may become.")

(defun voxmacs-phony-user-slot (dictionary)
  "The slot a user's DICTIONARY, a symbol, is said through."
  (format "user-%s" dictionary))

(defun voxmacs-phony--expand (pattern grammar)
  "PATTERN, from `phony-rule-pattern', as a list of templates, each a
list of words, [optional] parts and <slots>.  Throw `unsayable' with the
reason when the vocabulary cannot say it."
  (cl-flet ((expand (p) (voxmacs-phony--expand p grammar)))
    (pcase pattern
      ((pred stringp) (list (split-string (downcase pattern))))
      ('phony--builtin-phrase (list (list "<text>")))
      ('phony--builtin-word (throw 'unsayable "it takes one free word"))
      ((pred symbolp)
       (if (eq (phony-rule-type pattern grammar) 'dictionary)
           (list (list (format "<%s>" (voxmacs-phony-user-slot pattern))))
         (throw 'unsayable (format "it uses `%s', which is not a dictionary" pattern))))
      (`(seq . ,items)
       (seq-reduce (lambda (acc item)
                     (let ((tails (expand item)))
                       (mapcan (lambda (head) (mapcar (lambda (tail) (append head tail)) tails)) acc)))
                   items '(nil)))
      (`(| . ,alternatives) (mapcan #'expand alternatives))
      (`(\? ,item)
       (mapcar (lambda (words) (list (format "[%s]" (string-join words " ")))) (expand item)))
      (`(,(and (pred symbolp) (pred (lambda (s) (not (memq s '(+ *)))))) ,inner) (expand inner))
      (_ (throw 'unsayable "it repeats")))))

(defun voxmacs-phony--user-templates (name grammar)
  "The templates the user rule NAME in GRAMMAR is said by, or a string
saying why it cannot be."
  (catch 'unsayable
    (let ((templates (delete-dups (mapcar (lambda (words) (string-join words " "))
                                          (voxmacs-phony--expand (phony-rule-pattern name grammar) grammar)))))
      (cond
       ((length> templates voxmacs-phony--most-templates)
        (format "it has more than %d alternatives" voxmacs-phony--most-templates))
       ((seq-some (lambda (tm) (string-search "<text>" (string-remove-suffix "<text>" tm))) templates)
        "free words do not end it")
       (t templates)))))

(defun voxmacs-phony-user-rules (grammar)
  "The interactive procedure rules of GRAMMAR outside voxmacs, as an alist
of (NAME . TEMPLATES), TEMPLATES a string when it cannot be said."
  (seq-keep (lambda (name)
              (and (eq (phony-rule-type name grammar) 'procedure)
                   (not (eq (phony-rule-module name grammar) 'voxmacs))
                   (phony-rule-interactive-modes name grammar)
                   (cons name (voxmacs-phony--user-templates name grammar))))
            (phony-grammar-rule-names grammar)))

(phony-register-engine 'voxmacs 'voxmacs-phony)

(cl-defmethod phony-engine-diagnostics ((_engine (eql voxmacs)) grammar)
  "Warn of the user rules of GRAMMAR voxmacs cannot say."
  (seq-keep (pcase-lambda (`(,name . ,templates))
              (when (stringp templates)
                (phony-make-diagnostic (format "voxmacs leaves out `%s': %s" name templates) 'warning)))
            (voxmacs-phony-user-rules grammar)))

(cl-defmethod phony-engine-write ((_engine (eql voxmacs)) grammar path)
  "Write GRAMMAR's vocabulary file to PATH."
  (with-temp-file path
    (insert (voxmacs-phony--json (voxmacs-phony-vocabulary grammar) 0) "\n")))

(provide 'voxmacs-phony)
;;; voxmacs-phony.el ends here
