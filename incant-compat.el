;;; incant-compat.el --- The other packages' internals incant.el uses -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Every use of a private function or variable of phony goes through
;; here, so a phony update that changes one touches only this file.
;; A command set keeps the editing packages' internals in a file of its
;; own the same way.

;;; Code:

(require 'phony)

;;;; phony

;; incant.el runs on upstream phony, whose engine hooks are the
;; `phony--backend-sync-*' generics.  The rest is read here from its
;; structures: the model, incant.el's own properties and definition
;; order, finalized grammars, evaluation and a parser of commands with
;; each one's words and cost, chained as incant.el allows.

(require 'phony-serialize-syntax)

(unless (fboundp 'phony--backend-sync-grammar)
  (error "incant.el needs phony 4.2.0 or later"))

(defun incant-compat-provider-module (module)
  "The module the interfaces of MODULE find providers in, or nil."
  (gethash module (phony--grammar-module-provision phony--default-grammar)))

(defun incant-compat-set-provider-module (module provider)
  "Have the interfaces of MODULE find providers in the module PROVIDER, or
with nil in none, as `phony-provide-from' does."
  (if provider
      (puthash module provider (phony--grammar-module-provision phony--default-grammar))
    (remhash module (phony--grammar-module-provision phony--default-grammar))))

(defun incant-compat-enabled-modules ()
  "The names of the enabled phony modules, sorted."
  (let (enabled)
    (maphash (lambda (name module) (when (phony--module-enabled-p module) (push name enabled)))
             (phony--grammar-modules phony--default-grammar))
    (sort enabled #'string<)))

(defun incant-compat-module-enabled-p (module)
  "Whether the phony MODULE is enabled."
  (and-let* ((found (phony--get-module module phony--default-grammar)))
    (phony--module-enabled-p found)))

;;;;; Properties and order

(defvar incant-compat--properties (make-hash-table :test #'eq)
  "Table from the names of incant.el's rules to (MODULE . PROPERTIES): the
module each is defined in and its property plist.")

(defvar incant-compat--order (make-hash-table :test #'eq)
  "Table from rule names to their place, in the order first defined.
phony's table of rules reuses a removed rule's place.")

(defvar incant-compat--defined 0
  "How many rules `incant-compat--order' has placed.")

(defun incant-compat--place-name (name)
  (with-memoization (gethash name incant-compat--order)
    (cl-incf incant-compat--defined)))

(defvar incant-compat-definitions-tick 0
  "Incremented whenever incant.el defines a rule, and whenever phony gives
the incant.el engine a changed grammar, which may redefine one.")

(defun incant-compat-define (name properties module)
  "Record that incant.el defines the rule NAME with PROPERTIES, a plist, in
MODULE."
  (incant-compat--place-name name)
  (cl-incf incant-compat-definitions-tick)
  (puthash name (cons module properties) incant-compat--properties))

(defun incant-compat-forget ()
  "Forget every rule incant.el defined."
  (clrhash incant-compat--properties)
  (cl-incf incant-compat-definitions-tick))

(defvar incant-compat-define-functions nil
  "Functions called with the name of each rule phony defines while
`incant-compat-note-definitions' is on.")

(defun incant-compat--added (rule grammar)
  (when (eq grammar phony--default-grammar)
    (run-hook-with-args 'incant-compat-define-functions (phony--rule-name rule))))

(defun incant-compat-note-definitions (on)
  "Run `incant-compat-define-functions' for each rule phony defines while ON."
  (if on
      (advice-add 'phony--add-rule :after #'incant-compat--added)
    (advice-remove 'phony--add-rule #'incant-compat--added)))

(defun incant-compat--place (rule grammar)
  "Place RULE, added to GRAMMAR, after the rules defined before it."
  (when (eq grammar phony--default-grammar)
    (incant-compat--place-name (phony--rule-name rule))))

(defun incant-compat--unplace (name)
  "Forget the place of the removed rule NAME: defined again, it goes last."
  (remhash name incant-compat--order))

(defun incant-compat-track-order (on)
  "Note the order every phony rule is defined in while ON, as incant.el's
own are always, and return whether it was noted before.  Rules defined
while it is off keep phony's order, which gives a removed rule's place
to the next one defined."
  (prog1 (advice-member-p #'incant-compat--place 'phony--add-rule)
    (if on
        (progn
          (maphash (lambda (_ rule) (incant-compat--place rule phony--default-grammar))
                   (phony--grammar-rules phony--default-grammar))
          (advice-add 'phony--add-rule :after #'incant-compat--place)
          (advice-add 'phony-remove-rule :after #'incant-compat--unplace))
      (advice-remove 'phony--add-rule #'incant-compat--place)
      (advice-remove 'phony-remove-rule #'incant-compat--unplace))))

(defun incant-compat--defined (name grammar)
  "(MODULE . PROPERTIES) of the rule NAME, if incant.el defined the rule
GRAMMAR, or the current definitions, have of that name."
  (let ((rule (phony--get-rule name (or grammar phony--default-grammar)))
        (defined (gethash name incant-compat--properties)))
    (and rule defined (eq (phony--rule-module rule) (car defined)) defined)))

(defun incant-compat-defined-p (name &optional grammar)
  "Whether incant.el defined the rule NAME of GRAMMAR, or the current
definitions."
  (and (incant-compat--defined name grammar) t))

(defvar incant-compat--dictionaries nil
  "Cons of `incant-compat-definitions-tick' and the names of incant.el's
dictionaries then.")

(defun incant-compat-dictionaries-state ()
  "A value that is `equal' while incant.el's dictionaries of the current
definitions are the same and hold the same entries."
  (unless (eql (car incant-compat--dictionaries) incant-compat-definitions-tick)
    (let (names)
      (maphash (lambda (name rule)
                 (when (and (phony--dictionary-p rule) (incant-compat--defined name nil))
                   (push name names)))
               (phony--grammar-rules phony--default-grammar))
      (setq incant-compat--dictionaries (cons incant-compat-definitions-tick names))))
  (mapcar (lambda (name)
            (let ((rule (phony--get-rule name phony--default-grammar)))
              ;; A dictionary defined again starts counting again.
              (and rule (cons (sxhash-eq rule) (phony--dictionary-generation rule)))))
          (cdr incant-compat--dictionaries)))

(defun incant-compat-rule-properties (name &optional grammar)
  "The properties incant.el gave the rule NAME, if GRAMMAR, or the current
definitions, have it."
  (cdr (incant-compat--defined name grammar)))

(defun incant-compat-rule-property (name property)
  "PROPERTY of the rule NAME, as `incant-compat-rule-properties'."
  (plist-get (incant-compat-rule-properties name) property))

;;;;; Model

(defun incant-compat--rule (name grammar)
  (or (phony--get-rule name grammar) (error "No rule named `%s'" name)))

(defvar incant-compat--names (make-hash-table :test #'eq :weakness 'key)
  "Table from grammars to (NAMES . PLACES): their rule names in order, and
a table from each to its place.")

(defun incant-compat--names (grammar)
  (with-memoization (gethash grammar incant-compat--names)
    (let ((places (make-hash-table :test #'eq)) (i 0) names)
      (maphash (lambda (name rule) (unless (phony--rule-generated-p rule) (push name names)))
               (phony--grammar-rules grammar))
      (setq names (seq-sort-by (lambda (name) (gethash name incant-compat--order most-positive-fixnum))
                               #'< (nreverse names)))
      (dolist (name names) (puthash name (cl-incf i) places))
      (cons names places))))

(defun incant-compat-rule-names (grammar)
  "The names of the rules of GRAMMAR in definition order, leaving out
those phony makes."
  (car (incant-compat--names grammar)))

(defun incant-compat-rule-type (name grammar)
  "`procedure', `dictionary', `open' or `interface': the type of rule NAME."
  (cl-etypecase (incant-compat--rule name grammar)
    (phony--procedure-rule 'procedure)
    (phony--dictionary 'dictionary)
    (phony--open-rule 'open)
    (phony--interface-rule 'interface)))

(defun incant-compat-rule-defined-p (name grammar)
  (and (phony--get-rule name grammar) t))

(defun incant-compat-rule-module (name grammar)
  (phony--rule-module (incant-compat--rule name grammar)))

(defun incant-compat-rule-pattern (name grammar)
  "The pattern of procedure rule NAME, in `phony-defun' syntax as (seq
...), each binding explicit and free words as `phony--builtin-word' and
`phony--builtin-phrase'."
  (phony--unparse (phony--procedure-rule-pattern (incant-compat--rule name grammar))))

(defun incant-compat-rule-modes (name grammar)
  "The modes under which rule NAME is active, nil for always."
  (remq 'global (phony--rule-modes (incant-compat--rule name grammar))))

(defun incant-compat-modes (grammar)
  "Every mode a rule of GRAMMAR is active under."
  (remq 'global (delete-dups (mapcan (lambda (rule) (copy-sequence (phony--rule-modes rule)))
                                     (phony--get-rules grammar)))))

(defun incant-compat-rule-active-p (name grammar)
  "Whether rule NAME can be matched now, by its own modes."
  (and (phony--rule-active-p (incant-compat--rule name grammar)) t))

(defun incant-compat-dictionary-words (name grammar)
  "The words of the entries of dictionary NAME, in order."
  (mapcar #'car (phony--dictionary-mapping (incant-compat--rule name grammar))))

(defun incant-compat-set-dictionary (name alist grammar)
  "Give dictionary NAME of the finalized GRAMMAR the entries ALIST, there
alone: the dictionary of the current definitions keeps its own."
  (let* ((rule (incant-compat--rule name grammar))
         (storage (phony--dictionary-storage rule)))
    (setf (phony--dictionary-storage rule)
          ;; A later generation, so phony's parser of it is made again.
          (phony--make-dictionary-storage
           :mapping alist :generation (1+ (phony--dictionary-storage-generation storage))))))

(defun incant-compat-rule-alternatives (name grammar)
  "The names of the alternatives of open rule NAME, by name."
  (mapcar #'phony--name
          (phony--open-rule-effective-alternatives-references (incant-compat--rule name grammar))))

(defun incant-compat-interface-provider (name grammar)
  "The name of the rule providing interface NAME, or nil."
  (and-let* ((provider (phony--interface-resolved-provider (incant-compat--rule name grammar))))
    (phony--rule-name provider)))

(defun incant-compat--wrapped (wrapper)
  "The name of the rule the generated interactive WRAPPER forwards to."
  (phony-pattern--rule-name
   (car (phony-pattern--collect #'phony-pattern--rule-p (phony--procedure-rule-pattern wrapper)))))

(defvar incant-compat--wrappers (make-hash-table :test #'eq :weakness 'key)
  "Table from grammars to tables from rule names to their interactive
wrappers.")

(defun incant-compat--wrapper (name grammar)
  "The interactive rule of GRAMMAR forwarding to rule NAME, or nil."
  (gethash name
           (with-memoization (gethash grammar incant-compat--wrappers)
             (let ((table (make-hash-table :test #'eq)))
               (dolist (rule (phony--get-rules grammar) table)
                 (when (and (phony--rule-generated-p rule) (phony--procedure-rule-p rule))
                   (puthash (incant-compat--wrapped rule) rule table)))))))

(defun incant-compat-rule-wrapped-p (name grammar)
  "Whether rule NAME was defined interactive, in a module enabled or not."
  (and (incant-compat--wrapper name grammar) t))

(defun incant-compat-rule-wrapper-modes (name grammar)
  "The modes rule NAME was defined interactive under, in a module enabled
or not, or nil."
  (and-let* ((wrapper (incant-compat--wrapper name grammar)))
    (phony--rule-modes wrapper)))

(defun incant-compat-rule-interactive-modes (name grammar)
  "The modes under which rule NAME can be said alone, or nil when never."
  (and-let* ((wrapper (incant-compat--wrapper name grammar))
             ((phony--interactive-p wrapper)))
    (phony--rule-modes wrapper)))

(defun incant-compat-rule-interactive-p (name grammar)
  "Whether rule NAME can be said alone now: its wrapper and the rule
itself are active."
  (and-let* ((wrapper (incant-compat--wrapper name grammar))
             ((phony--interactive-p wrapper))
             ((phony--rule-active-p wrapper)))
    (and (phony--rule-active-p (incant-compat--rule name grammar)) t)))

(defun incant-compat-dictionary-generation (name)
  "How many times the dictionary NAME has changed, or nil without it."
  (and-let* ((rule (phony--get-rule name phony--default-grammar))
             ((phony--dictionary-p rule)))
    (phony--dictionary-generation rule)))

;;;;; Grammars and evaluation

(defvar incant-compat--grammars nil
  "Alist from (MODULES . DEFINITIONS) to the grammars made of them, newest
first.")

(defun incant-compat--definitions ()
  "The objects the current definitions are made of, to compare with `eq'."
  (let ((grammar phony--default-grammar) parts)
    (maphash (lambda (_ rule) (push rule parts)) (phony--grammar-rules grammar))
    (maphash (lambda (_ module) (push module parts) (push (phony--module-enabled-p module) parts))
             (phony--grammar-modules grammar))
    (maphash (lambda (from to) (push from parts) (push to parts)) (phony--grammar-module-provision grammar))
    parts))

(defun incant-compat-grammar (&optional modules own)
  "The finalized grammar of the current definitions, with the modules in
the list MODULES enabled.  It shares their dictionaries; do not change
it.  With OWN, a grammar apart from the one without, whose dictionaries
`incant-compat-set-dictionary' may change there alone."
  (let* ((definitions (incant-compat--definitions))
         (modules (if own (cons t modules) modules))
         (same (lambda (key) (and (equal (car key) modules)
                                  (length= (cdr key) (length definitions))
                                  (cl-every #'eq (cdr key) definitions)))))
    (or (cdr (seq-find (lambda (entry) (funcall same (car entry))) incant-compat--grammars))
        (let ((grammar (let ((phony--default-grammar (phony--copy-grammar phony--default-grammar)))
                         (dolist (name (remq t modules))
                           (setf (phony--module-enabled-p (phony--get-module name phony--default-grammar)) t))
                         (phony--finalize-grammar))))
          (push (cons (cons (copy-sequence modules) definitions) grammar) incant-compat--grammars)
          (setq incant-compat--grammars (seq-take incant-compat--grammars 4))
          grammar))))

(defun incant-compat-exported-grammar ()
  "The grammar phony last exported, which its own parse reads."
  phony--exported-grammar)

(defun incant-compat-evaluate-ast (ast &optional grammar)
  "The value of AST, a command of a parse, its rules in GRAMMAR or the
exported grammar."
  (let ((phony--exported-grammar (or grammar phony--exported-grammar)))
    (phony--evaluate-ast ast)))

(defun incant-compat--as-said (ast grammar)
  "AST, a rule's of GRAMMAR, in its interactive wrapper, as phony parses
it.  The wrapper is the exported grammar's, which each export names
anew, so AST can still be evaluated later; GRAMMAR learns that name."
  (if-let* ((own (incant-compat--wrapper (car ast) grammar)))
      (let ((name (phony--rule-name (or (and phony--exported-grammar
                                             (incant-compat--wrapper (car ast) phony--exported-grammar))
                                        own))))
        (unless (phony--get-rule name grammar)
          (puthash name own (phony--grammar-rules grammar)))
        (list name ast))
    ast))

(defun incant-compat-evaluate-as-event (words ast grammar)
  "Run AST, WORDS as already parsed in GRAMMAR, through
`phony-evaluate-as-event', and return once it ran, signaling its error.
phony's own parse could take another rule, and lacks a command set's.
The commands phony queues run here instead, but after phony returns,
since phony then selects the window it was called in."
  (let ((parse (symbol-function 'phony-parser--parse-utterance))
        (generate (symbol-function 'simulacrum-generate-event))
        (ast (incant-compat--as-said ast grammar))
        (phony--exported-grammar grammar)
        (queued nil))
    (cl-letf (((symbol-function 'phony-parser--parse-utterance)
               (lambda (utterance &rest args)
                 (if (equal utterance words) (list (list ast))
                   (apply parse utterance args))))
              ((symbol-function 'simulacrum-generate-event)
               (lambda (type &rest data)
                 (if (eq type 'phony-command) (push (car data) queued)
                   (apply generate type data)))))
      (phony-evaluate-as-event words))
    (dolist (command (nreverse queued))
      (with-current-buffer (window-buffer (selected-window))
        (incant-compat-evaluate-ast command grammar)))))

(defun incant-compat-ast-rule (ast &optional grammar)
  "The name of the rule AST is a match of, or nil.  A match of a
generated wrapper names the rule it forwards to."
  (and-let* (((consp ast))
             ((symbolp (car ast)))
             (rule (phony--get-rule (car ast) (or grammar phony--exported-grammar))))
    (if (phony--rule-generated-p rule) (incant-compat--wrapped rule) (phony--rule-name rule))))

;;;;; Parsing

(defun incant-compat--counted (parser &optional count)
  "PARSER, each result (RESULT COUNT COST): COUNT the items stepped over,
from COUNT or 0, and COST the cost PARSER gave it."
  (if (phony-parser--empty-p parser)
      (phony-parser--empty)
    (let ((count (or count 0)))
      (phony-parser--make
       :parses-function
       (lambda ()
         (mapcar (pcase-lambda (`(,result . ,cost)) (cons (list result count cost) cost))
                 (phony-parser--parses parser)))
       :step-function
       (lambda (item) (incant-compat--counted (phony-parser--step parser item) (1+ count)))
       :wants-function
       (lambda () (phony-parser--wants parser))))))

(defun incant-compat--command (wrapper)
  "The parser of the interactive WRAPPER: the AST of the rule it forwards
to, counted."
  (incant-compat--counted (phony-parser--map #'cadr (phony-parser--parser wrapper))))

(defvar incant-compat--watched (make-hash-table :test #'eq :weakness 'key)
  "Table from grammars to (DICTIONARIES . RULES): their reachable
dictionaries, and the reachable rules that are not always active.")

(defvar incant-compat--normalizers nil
  "The normalizers incant.el has parsed with, newest first.")

(defun incant-compat--normalizer-generation (normalize)
  "A normalizer generation of phony's for NORMALIZE that phony's own never
reaches, so dictionary parsers built for one are not used for the other."
  (unless (memq normalize incant-compat--normalizers)
    (push normalize incant-compat--normalizers))
  (* -1000000000 (length (memq normalize incant-compat--normalizers))))

(defvar incant-compat--environment nil
  "What the parses and wants phony cached depended on at the last parse.")

(defun incant-compat--environment (grammar)
  "What parsing GRAMMAR depends on besides the words."
  (pcase-let ((`(,dictionaries . ,rules)
               (with-memoization (gethash grammar incant-compat--watched)
                 (let ((reachable (seq-filter #'phony--rule-reachable-p (phony--get-rules grammar))))
                   (cons (seq-filter #'phony--dictionary-p reachable)
                         (seq-remove #'phony--rule-always-active-p reachable))))))
    (list grammar
          phony-parser--literal-normalizer
          phony-parser--current-generation
          (mapcar #'phony--dictionary-generation dictionaries)
          (mapcar (lambda (rule) (and (phony--rule-active-p rule) t)) rules))))

(defun incant-compat-parse-rule (words rule grammar &optional normalize)
  "The AST of the cheapest parse of WORDS, a list, as a command of the
RULE of GRAMMAR alone, interactive or not, or nil.  NORMALIZE, by
default `identity', normalizes words before comparing."
  (when-let* ((parser (if-let* ((wrapper (incant-compat--wrapper rule grammar)))
                          (incant-compat--command wrapper)
                        (and-let* ((found (phony--get-rule rule grammar))
                                   ((phony--procedure-rule-p found)))
                          (incant-compat--counted (phony-parser--parser found))))))
    (let* ((normalize (or normalize #'identity))
           (phony-parser--literal-normalizer normalize)
           (phony-parser--literal-normalizer-generation (incant-compat--normalizer-generation normalize)))
      ;; phony's parses and wants caches, the rule-active guards among
      ;; them, last a generation; phony's own parse starts a new one.
      (let ((environment (incant-compat--environment grammar)))
        (unless (and (eq (car environment) (car incant-compat--environment))
                     (equal (cdr environment) (cdr incant-compat--environment)))
          (cl-incf phony-parser--current-generation)
          (setf (nth 2 environment) phony-parser--current-generation)
          (setq incant-compat--environment environment)))
      (let (best)
        (pcase-dolist (`((,ast ,_ ,_) . ,cost) (phony-parser--parse parser words))
          (when (or (null best) (< cost (cdr best)))
            (setq best (cons ast cost))))
        (car best)))))

(defun incant-compat-rule-anchors (name grammar)
  "Where rule NAME may be said in a chain: (BEGINNING . END), each
non-nil when it is anchored there."
  (let ((rule (incant-compat--rule name grammar)))
    (and (phony--procedure-rule-p rule)
         (cons (phony--procedure-rule-anchor-beginning-p rule)
               (phony--procedure-rule-anchor-end-p rule)))))

;;;;; The incant.el engine

(declare-function incant-grammar-sync-user "incant-grammar")
(declare-function incant-grammar-sync-user-dictionaries "incant-grammar")

(defvar incant-compat--engine-grammar nil
  "The grammar phony last gave the incant.el engine.")

(defvar incant-compat--active nil
  "What `incant-compat--active' gave when last synced.")

(defun incant-compat--active (grammar)
  "The user's rules of GRAMMAR active now: the name of each that can be
said alone, by its wrapper, and (NAME) for each rule with modes of its
own, which others may refer to or the command set's through an interface."
  (seq-keep (lambda (rule)
              (if (phony--rule-generated-p rule)
                  (and-let* (((phony--procedure-rule-p rule))
                             (name (incant-compat--wrapped rule))
                             ((not (incant-compat-defined-p name grammar)))
                             (wrapped (phony--get-rule name grammar))
                             ((phony--rule-active-p wrapped)))
                    name)
                (and-let* (((not (phony--rule-always-active-p rule)))
                           (name (phony--rule-name rule))
                           ((not (incant-compat-defined-p name grammar))))
                  (list name))))
            (seq-filter #'phony--rule-active-p (phony--get-rules grammar))))

(cl-defmethod phony--backend-sync-grammar ((_engine (eql 'incant)) grammar)
  "Say the user's rules of GRAMMAR and warn of those incant.el cannot."
  (cl-incf incant-compat-definitions-tick)
  (setq incant-compat--engine-grammar grammar
        incant-compat--active (incant-compat--active grammar))
  (incant-grammar-sync-user grammar t))

(cl-defmethod phony--backend-sync-dictionaries ((_engine (eql 'incant)) _dictionaries)
  "Say the user's rules with their dictionaries' words now.  phony sends
these before it has the grammar it last gave the engine."
  (when incant-compat--engine-grammar
    (incant-grammar-sync-user-dictionaries incant-compat--engine-grammar)))

(cl-defmethod phony--backend-sync-active-rules ((_engine (eql 'incant)) _rules)
  "Say the user's rules that are active now, when that changed:
phony calls this whenever Emacs is idle, with only the rules its own
grammar reaches."
  (when-let* ((grammar incant-compat--engine-grammar))
    (let ((active (incant-compat--active grammar)))
      (unless (equal active incant-compat--active)
        (setq incant-compat--active active)
        (incant-grammar-sync-user grammar)
        ;; The same rules are sent, with others switched off.
        (run-hooks 'incant-grammar-change-hook)))))

(provide 'incant-compat)
;;; incant-compat.el ends here
