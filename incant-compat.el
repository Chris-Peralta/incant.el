;;; voxmacs-compat.el --- The other packages' internals voxmacs uses -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Every use of a private function or variable of hatty, cursorfree,
;; multiple-cursors or phony goes through here, so a dependency update that
;; changes one touches only this file.

;;; Code:

(require 'hatty)
(require 'cursorfree-core)
(require 'multiple-cursors)
(require 'phony)

;;;; hatty

(defun voxmacs-compat-hats (&optional buffer)
  "The hats in BUFFER, or the current buffer."
  (copy-sequence (buffer-local-value 'hatty--hats (or buffer (current-buffer)))))

(defalias 'voxmacs-compat-hat-marker #'hatty--hat-marker)
(defalias 'voxmacs-compat-hat-color #'hatty--hat-color)
(defalias 'voxmacs-compat-hat-shape #'hatty--hat-shape)
(defalias 'voxmacs-compat-hat-character #'hatty--hat-character)
(defalias 'voxmacs-compat-hat-token-region #'hatty--hat-token-region)

;;;; cursorfree

(defun voxmacs-compat-parallel-targets (target)
  "The targets of TARGET when it is parallel, else nil."
  (and (cursorfree--parallel-p target) (cursorfree--parallel-targets target)))

(defun voxmacs-compat-parallel (targets)
  (make-cursorfree--parallel :targets targets))

;;;; multiple-cursors

(defun voxmacs-compat-fake-cursors ()
  "Each fake cursor as (POINT MARK MARK-ACTIVE)."
  (mapcar (lambda (c)
            (list (marker-position (overlay-get c 'point)) (marker-position (overlay-get c 'mark))
                  (overlay-get c 'mark-active)))
          (mc/all-fake-cursors)))

(defun voxmacs-compat-remove-fake-cursors (beg end)
  "Remove the fake cursors from BEG to END."
  (dolist (c (mc/all-fake-cursors))
    (when (<= beg (overlay-get c 'point) end)
      (mc/remove-fake-cursor c))))

(defun voxmacs-compat-run-once (commands on)
  "Have multiple-cursors run COMMANDS once rather than at each cursor,
or with ON nil no longer."
  (dolist (command commands)
    (if on
        (add-to-list 'mc--default-cmds-to-run-once command)
      (setq mc--default-cmds-to-run-once (delq command mc--default-cmds-to-run-once)))))

;;;; phony

;; voxmacs runs on upstream phony, whose engine hooks are the
;; `phony--backend-sync-*' generics.  The rest is read here from its
;; structures: the model, voxmacs's own properties and definition
;; order, finalized grammars, evaluation and a parser of commands with
;; each one's words and cost, chained as voxmacs allows.

(require 'phony-serialize-syntax)

(unless (fboundp 'phony--backend-sync-grammar)
  (error "voxmacs needs phony 4.2.0 or later"))

(defun voxmacs-compat-provider-module (module)
  "The module the interfaces of MODULE find providers in, or nil."
  (gethash module (phony--grammar-module-provision phony--default-grammar)))

(defun voxmacs-compat-set-provider-module (module provider)
  "Have the interfaces of MODULE find providers in the module PROVIDER, or
with nil in none, as `phony-provide-from' does."
  (if provider
      (puthash module provider (phony--grammar-module-provision phony--default-grammar))
    (remhash module (phony--grammar-module-provision phony--default-grammar))))

(defun voxmacs-compat-enabled-modules ()
  "The names of the enabled phony modules, sorted."
  (let (enabled)
    (maphash (lambda (name module) (when (phony--module-enabled-p module) (push name enabled)))
             (phony--grammar-modules phony--default-grammar))
    (sort enabled #'string<)))

(defun voxmacs-compat-module-enabled-p (module)
  "Whether the phony MODULE is enabled."
  (and-let* ((found (phony--get-module module phony--default-grammar)))
    (phony--module-enabled-p found)))

;;;;; Properties and order

(defvar voxmacs-compat--properties (make-hash-table :test #'eq)
  "Table from the names of voxmacs's rules to (MODULE . PROPERTIES): the
module each is defined in and its property plist.")

(defvar voxmacs-compat--order (make-hash-table :test #'eq)
  "Table from rule names to their place, in the order first defined.
phony's table of rules reuses a removed rule's place.")

(defvar voxmacs-compat--defined 0
  "How many rules `voxmacs-compat--order' has placed.")

(defun voxmacs-compat--place-name (name)
  (with-memoization (gethash name voxmacs-compat--order)
    (cl-incf voxmacs-compat--defined)))

(defvar voxmacs-compat-definitions-tick 0
  "Incremented whenever voxmacs defines a rule, and whenever phony gives
the voxmacs engine a changed grammar, which may redefine one.")

(defun voxmacs-compat-define (name properties &optional module)
  "Record that voxmacs defines the rule NAME with PROPERTIES, a plist, in
MODULE, by default `voxmacs'."
  (voxmacs-compat--place-name name)
  (cl-incf voxmacs-compat-definitions-tick)
  (puthash name (cons (or module 'voxmacs) properties) voxmacs-compat--properties))

(defun voxmacs-compat--place (rule grammar)
  "Place RULE, added to GRAMMAR, after the rules defined before it."
  (when (eq grammar phony--default-grammar)
    (voxmacs-compat--place-name (phony--rule-name rule))))

(defun voxmacs-compat--unplace (name)
  "Forget the place of the removed rule NAME: defined again, it goes last."
  (remhash name voxmacs-compat--order))

(defun voxmacs-compat-track-order (on)
  "Note the order every phony rule is defined in while ON, as voxmacs's
own are always, and return whether it was noted before.  Rules defined
while it is off keep phony's order, which gives a removed rule's place
to the next one defined."
  (prog1 (advice-member-p #'voxmacs-compat--place 'phony--add-rule)
    (if on
        (progn
          (maphash (lambda (_ rule) (voxmacs-compat--place rule phony--default-grammar))
                   (phony--grammar-rules phony--default-grammar))
          (advice-add 'phony--add-rule :after #'voxmacs-compat--place)
          (advice-add 'phony-remove-rule :after #'voxmacs-compat--unplace))
      (advice-remove 'phony--add-rule #'voxmacs-compat--place)
      (advice-remove 'phony-remove-rule #'voxmacs-compat--unplace))))

(defun voxmacs-compat--defined (name grammar)
  "(MODULE . PROPERTIES) of the rule NAME, if voxmacs defined the rule
GRAMMAR, or the current definitions, have of that name."
  (let ((rule (phony--get-rule name (or grammar phony--default-grammar)))
        (defined (gethash name voxmacs-compat--properties)))
    (and rule defined (eq (phony--rule-module rule) (car defined)) defined)))

(defun voxmacs-compat-defined-p (name &optional grammar)
  "Whether voxmacs defined the rule NAME of GRAMMAR, or the current
definitions."
  (and (voxmacs-compat--defined name grammar) t))

(defvar voxmacs-compat--dictionaries nil
  "Cons of `voxmacs-compat-definitions-tick' and the names of voxmacs's
dictionaries then.")

(defun voxmacs-compat-dictionaries-state ()
  "A value that is `equal' while voxmacs's dictionaries of the current
definitions are the same and hold the same entries."
  (unless (eql (car voxmacs-compat--dictionaries) voxmacs-compat-definitions-tick)
    (let (names)
      (maphash (lambda (name rule)
                 (when (and (phony--dictionary-p rule) (voxmacs-compat--defined name nil))
                   (push name names)))
               (phony--grammar-rules phony--default-grammar))
      (setq voxmacs-compat--dictionaries (cons voxmacs-compat-definitions-tick names))))
  (mapcar (lambda (name)
            (let ((rule (phony--get-rule name phony--default-grammar)))
              ;; A dictionary defined again starts counting again.
              (and rule (cons (sxhash-eq rule) (phony--dictionary-generation rule)))))
          (cdr voxmacs-compat--dictionaries)))

(defun voxmacs-compat-rule-properties (name &optional grammar)
  "The properties voxmacs gave the rule NAME, if GRAMMAR, or the current
definitions, have it."
  (cdr (voxmacs-compat--defined name grammar)))

(defun voxmacs-compat-rule-property (name property)
  "PROPERTY of the rule NAME, as `voxmacs-compat-rule-properties'."
  (plist-get (voxmacs-compat-rule-properties name) property))

;;;;; Model

(defun voxmacs-compat--rule (name grammar)
  (or (phony--get-rule name grammar) (error "No rule named `%s'" name)))

(defvar voxmacs-compat--names (make-hash-table :test #'eq :weakness 'key)
  "Table from grammars to (NAMES . PLACES): their rule names in order, and
a table from each to its place.")

(defun voxmacs-compat--names (grammar)
  (with-memoization (gethash grammar voxmacs-compat--names)
    (let ((places (make-hash-table :test #'eq)) (i 0) names)
      (maphash (lambda (name rule) (unless (phony--rule-generated-p rule) (push name names)))
               (phony--grammar-rules grammar))
      (setq names (seq-sort-by (lambda (name) (gethash name voxmacs-compat--order most-positive-fixnum))
                               #'< (nreverse names)))
      (dolist (name names) (puthash name (cl-incf i) places))
      (cons names places))))

(defun voxmacs-compat-rule-names (grammar)
  "The names of the rules of GRAMMAR in definition order, leaving out
those phony makes."
  (car (voxmacs-compat--names grammar)))

(defun voxmacs-compat-rule-type (name grammar)
  "`procedure', `dictionary', `open' or `interface': the type of rule NAME."
  (cl-etypecase (voxmacs-compat--rule name grammar)
    (phony--procedure-rule 'procedure)
    (phony--dictionary 'dictionary)
    (phony--open-rule 'open)
    (phony--interface-rule 'interface)))

(defun voxmacs-compat-rule-defined-p (name grammar)
  (and (phony--get-rule name grammar) t))

(defun voxmacs-compat-rule-module (name grammar)
  (phony--rule-module (voxmacs-compat--rule name grammar)))

(defun voxmacs-compat-rule-pattern (name grammar)
  "The pattern of procedure rule NAME, in `phony-defun' syntax as (seq
...), each binding explicit and free words as `phony--builtin-word' and
`phony--builtin-phrase'."
  (phony--unparse (phony--procedure-rule-pattern (voxmacs-compat--rule name grammar))))

(defun voxmacs-compat-rule-modes (name grammar)
  "The modes under which rule NAME is active, nil for always."
  (remq 'global (phony--rule-modes (voxmacs-compat--rule name grammar))))

(defun voxmacs-compat-dictionary-words (name grammar)
  "The words of the entries of dictionary NAME, in order."
  (mapcar #'car (phony--dictionary-mapping (voxmacs-compat--rule name grammar))))

(defun voxmacs-compat-set-dictionary (name alist grammar)
  "Give dictionary NAME of the finalized GRAMMAR the entries ALIST, there
alone: the dictionary of the current definitions keeps its own."
  (let* ((rule (voxmacs-compat--rule name grammar))
         (storage (phony--dictionary-storage rule)))
    (setf (phony--dictionary-storage rule)
          ;; A later generation, so phony's parser of it is made again.
          (phony--make-dictionary-storage
           :mapping alist :generation (1+ (phony--dictionary-storage-generation storage))))))

(defun voxmacs-compat-rule-alternatives (name grammar)
  "The names of the alternatives of open rule NAME, by name."
  (mapcar #'phony--name
          (phony--open-rule-effective-alternatives-references (voxmacs-compat--rule name grammar))))

(defun voxmacs-compat-interface-provider (name grammar)
  "The name of the rule providing interface NAME, or nil."
  (and-let* ((provider (phony--interface-resolved-provider (voxmacs-compat--rule name grammar))))
    (phony--rule-name provider)))

(defun voxmacs-compat--wrapped (wrapper)
  "The name of the rule the generated interactive WRAPPER forwards to."
  (phony-pattern--rule-name
   (car (phony-pattern--collect #'phony-pattern--rule-p (phony--procedure-rule-pattern wrapper)))))

(defvar voxmacs-compat--wrappers (make-hash-table :test #'eq :weakness 'key)
  "Table from grammars to tables from rule names to their interactive
wrappers.")

(defun voxmacs-compat--wrapper (name grammar)
  "The interactive rule of GRAMMAR forwarding to rule NAME, or nil."
  (gethash name
           (with-memoization (gethash grammar voxmacs-compat--wrappers)
             (let ((table (make-hash-table :test #'eq)))
               (dolist (rule (phony--get-rules grammar) table)
                 (when (and (phony--rule-generated-p rule) (phony--procedure-rule-p rule))
                   (puthash (voxmacs-compat--wrapped rule) rule table)))))))

(defun voxmacs-compat-rule-wrapped-p (name grammar)
  "Whether rule NAME was defined interactive, in a module enabled or not."
  (and (voxmacs-compat--wrapper name grammar) t))

(defun voxmacs-compat-rule-wrapper-modes (name grammar)
  "The modes rule NAME was defined interactive under, in a module enabled
or not, or nil."
  (and-let* ((wrapper (voxmacs-compat--wrapper name grammar)))
    (phony--rule-modes wrapper)))

(defun voxmacs-compat-rule-interactive-modes (name grammar)
  "The modes under which rule NAME can be said alone, or nil when never."
  (and-let* ((wrapper (voxmacs-compat--wrapper name grammar))
             ((phony--interactive-p wrapper)))
    (phony--rule-modes wrapper)))

(defun voxmacs-compat-rule-interactive-p (name grammar)
  "Whether rule NAME can be said alone now."
  (and-let* ((wrapper (voxmacs-compat--wrapper name grammar))
             ((phony--interactive-p wrapper)))
    (phony--rule-active-p wrapper)))

(defun voxmacs-compat-dictionary-generation (name)
  "How many times the dictionary NAME has changed, or nil without it."
  (and-let* ((rule (phony--get-rule name phony--default-grammar))
             ((phony--dictionary-p rule)))
    (phony--dictionary-generation rule)))

;;;;; Grammars and evaluation

(defvar voxmacs-compat--grammars nil
  "Alist from (MODULES . DEFINITIONS) to the grammars made of them, newest
first.")

(defun voxmacs-compat--definitions ()
  "The objects the current definitions are made of, to compare with `eq'."
  (let ((grammar phony--default-grammar) parts)
    (maphash (lambda (_ rule) (push rule parts)) (phony--grammar-rules grammar))
    (maphash (lambda (_ module) (push module parts) (push (phony--module-enabled-p module) parts))
             (phony--grammar-modules grammar))
    (maphash (lambda (from to) (push from parts) (push to parts)) (phony--grammar-module-provision grammar))
    parts))

(defun voxmacs-compat-grammar (&optional modules own)
  "The finalized grammar of the current definitions, with the modules in
the list MODULES enabled.  It shares their dictionaries; do not change
it.  With OWN, a grammar apart from the one without, whose dictionaries
`voxmacs-compat-set-dictionary' may change there alone."
  (let* ((definitions (voxmacs-compat--definitions))
         (modules (if own (cons t modules) modules))
         (same (lambda (key) (and (equal (car key) modules)
                                  (length= (cdr key) (length definitions))
                                  (cl-every #'eq (cdr key) definitions)))))
    (or (cdr (seq-find (lambda (entry) (funcall same (car entry))) voxmacs-compat--grammars))
        (let ((grammar (let ((phony--default-grammar (phony--copy-grammar phony--default-grammar)))
                         (dolist (name (remq t modules))
                           (setf (phony--module-enabled-p (phony--get-module name phony--default-grammar)) t))
                         (phony--finalize-grammar))))
          (push (cons (cons (copy-sequence modules) definitions) grammar) voxmacs-compat--grammars)
          (setq voxmacs-compat--grammars (seq-take voxmacs-compat--grammars 4))
          grammar))))

(defun voxmacs-compat-exported-grammar ()
  "The grammar phony last exported, which its own parse reads."
  phony--exported-grammar)

(defun voxmacs-compat-evaluate-ast (ast &optional grammar)
  "The value of AST, a command of a parse, its rules in GRAMMAR or the
exported grammar."
  (let ((phony--exported-grammar (or grammar phony--exported-grammar)))
    (phony--evaluate-ast ast)))

(defun voxmacs-compat-ast-rule (ast &optional grammar)
  "The name of the rule AST is a match of, or nil.  A match of a
generated wrapper names the rule it forwards to."
  (and-let* (((consp ast))
             ((symbolp (car ast)))
             (rule (phony--get-rule (car ast) (or grammar phony--exported-grammar))))
    (if (phony--rule-generated-p rule) (voxmacs-compat--wrapped rule) (phony--rule-name rule))))

;;;;; Parsing

(defun voxmacs-compat--counted (parser &optional count)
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
       (lambda (item) (voxmacs-compat--counted (phony-parser--step parser item) (1+ count)))
       :wants-function
       (lambda () (phony-parser--wants parser))))))

(defun voxmacs-compat--command (wrapper)
  "The parser of the interactive WRAPPER: the AST of the rule it forwards
to, counted."
  (voxmacs-compat--counted (phony-parser--map #'cadr (phony-parser--parser wrapper))))

(defvar voxmacs-compat--watched (make-hash-table :test #'eq :weakness 'key)
  "Table from grammars to (DICTIONARIES . RULES): their reachable
dictionaries, and the reachable rules that are not always active.")

(defvar voxmacs-compat--normalizers nil
  "The normalizers voxmacs has parsed with, newest first.")

(defun voxmacs-compat--normalizer-generation (normalize)
  "A normalizer generation of phony's for NORMALIZE that phony's own never
reaches, so dictionary parsers built for one are not used for the other."
  (unless (memq normalize voxmacs-compat--normalizers)
    (push normalize voxmacs-compat--normalizers))
  (* -1000000000 (length (memq normalize voxmacs-compat--normalizers))))

(defvar voxmacs-compat--environment nil
  "What the parses and wants phony cached depended on at the last parse.")

(defun voxmacs-compat--environment (grammar)
  "What parsing GRAMMAR depends on besides the words."
  (pcase-let ((`(,dictionaries . ,rules)
               (with-memoization (gethash grammar voxmacs-compat--watched)
                 (let ((reachable (seq-filter #'phony--rule-reachable-p (phony--get-rules grammar))))
                   (cons (seq-filter #'phony--dictionary-p reachable)
                         (seq-remove #'phony--rule-always-active-p reachable))))))
    (list grammar
          phony-parser--literal-normalizer
          phony-parser--current-generation
          (mapcar #'phony--dictionary-generation dictionaries)
          (mapcar (lambda (rule) (and (phony--rule-active-p rule) t)) rules))))

(defun voxmacs-compat-parse-rule (words rule grammar &optional normalize)
  "The AST of the cheapest parse of WORDS, a list, as a command of the
interactive RULE of GRAMMAR alone, or nil.  NORMALIZE, by default
`identity', normalizes words before comparing."
  (when-let* ((wrapper (voxmacs-compat--wrapper rule grammar)))
    (let* ((normalize (or normalize #'identity))
           (phony-parser--literal-normalizer normalize)
           (phony-parser--literal-normalizer-generation (voxmacs-compat--normalizer-generation normalize)))
      ;; phony's parses and wants caches, the rule-active guards among
      ;; them, last a generation; phony's own parse starts a new one.
      (let ((environment (voxmacs-compat--environment grammar)))
        (unless (and (eq (car environment) (car voxmacs-compat--environment))
                     (equal (cdr environment) (cdr voxmacs-compat--environment)))
          (cl-incf phony-parser--current-generation)
          (setf (nth 2 environment) phony-parser--current-generation)
          (setq voxmacs-compat--environment environment)))
      (let (best)
        (pcase-dolist (`((,ast ,_ ,_) . ,cost) (phony-parser--parse (voxmacs-compat--command wrapper) words))
          (when (or (null best) (< cost (cdr best)))
            (setq best (cons ast cost))))
        (car best)))))

(defun voxmacs-compat-rule-anchors (name grammar)
  "Where rule NAME may be said in a chain: (BEGINNING . END), each
non-nil when it is anchored there."
  (let ((rule (voxmacs-compat--rule name grammar)))
    (and (phony--procedure-rule-p rule)
         (cons (phony--procedure-rule-anchor-beginning-p rule)
               (phony--procedure-rule-anchor-end-p rule)))))

;;;;; The voxmacs engine

(declare-function voxmacs-grammar-sync-user "voxmacs-grammar")
(declare-function voxmacs-grammar-sync-user-dictionaries "voxmacs-grammar")

(defvar voxmacs-compat--engine-grammar nil
  "The grammar phony last gave the voxmacs engine.")

(defvar voxmacs-compat--active nil
  "The user's rules that could be said alone when last synced.")

(defun voxmacs-compat--active (rules)
  "The names of the user's rules among the interactive wrappers RULES."
  (seq-keep (lambda (rule)
              (and (phony--rule-generated-p rule) (phony--procedure-rule-p rule)
                   (not (eq (phony--rule-module rule) 'voxmacs))
                   (voxmacs-compat--wrapped rule)))
            rules))

(cl-defmethod phony--backend-sync-grammar ((_engine (eql 'voxmacs)) grammar)
  "Say the user's rules of GRAMMAR and warn of those voxmacs cannot."
  (cl-incf voxmacs-compat-definitions-tick)
  (setq voxmacs-compat--engine-grammar grammar
        voxmacs-compat--active (voxmacs-compat--active
                                (seq-filter (lambda (rule) (and (phony--rule-active-p rule)
                                                                (phony--rule-reachable-p rule)))
                                            (phony--get-rules grammar))))
  (voxmacs-grammar-sync-user grammar t))

(cl-defmethod phony--backend-sync-dictionaries ((_engine (eql 'voxmacs)) _dictionaries)
  "Say the user's rules with their dictionaries' words now.  phony sends
these before it has the grammar it last gave the engine."
  (when voxmacs-compat--engine-grammar
    (voxmacs-grammar-sync-user-dictionaries voxmacs-compat--engine-grammar)))

(cl-defmethod phony--backend-sync-active-rules ((_engine (eql 'voxmacs)) rules)
  "Say the user's rules that are interactive now, when that changed:
phony calls this whenever Emacs is idle."
  (let ((active (voxmacs-compat--active rules)))
    (when (and voxmacs-compat--engine-grammar (not (equal active voxmacs-compat--active)))
      (setq voxmacs-compat--active active)
      (voxmacs-grammar-sync-user voxmacs-compat--engine-grammar))))

(provide 'voxmacs-compat)
;;; voxmacs-compat.el ends here
