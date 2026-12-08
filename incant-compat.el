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
  (error "voxmacs needs phony's develop branch at 5e47b93 or later"))

(defun voxmacs-compat-provider-module (module)
  "The module the interfaces of MODULE find providers in, or nil."
  (gethash module (phony--grammar-module-provision phony--default-grammar)))

(defun voxmacs-compat-set-provider-module (module provider)
  "Have the interfaces of MODULE find providers in the module PROVIDER, or
with nil in none, as `phony-provide-from' does."
  (if provider
      (puthash module provider (phony--grammar-module-provision phony--default-grammar))
    (remhash module (phony--grammar-module-provision phony--default-grammar))))

(defun voxmacs-compat-module-enabled-p (module)
  "Whether the phony MODULE is enabled."
  (and-let* ((found (phony--get-module module phony--default-grammar)))
    (phony--module-enabled-p found)))

;;;;; Properties and order

(defvar voxmacs-compat--properties (make-hash-table :test #'eq)
  "Table from the names of voxmacs's rules to their property plists.")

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

(defun voxmacs-compat-define (name properties)
  "Record that voxmacs defines the rule NAME with PROPERTIES, a plist."
  (voxmacs-compat--place-name name)
  (cl-incf voxmacs-compat-definitions-tick)
  (puthash name properties voxmacs-compat--properties))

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

(defun voxmacs-compat-rule-properties (name &optional grammar)
  "The properties voxmacs gave the rule NAME, if GRAMMAR, or the current
definitions, have it."
  (let ((rule (phony--get-rule name (or grammar phony--default-grammar))))
    (and rule (eq (phony--rule-module rule) 'voxmacs)
         (gethash name voxmacs-compat--properties))))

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

(defun voxmacs-compat-grammar (&optional modules)
  "The finalized grammar of the current definitions, with the modules in
the list MODULES enabled.  It shares their dictionaries; do not change
it."
  (let* ((definitions (voxmacs-compat--definitions))
         (same (lambda (key) (and (equal (car key) modules)
                                  (length= (cdr key) (length definitions))
                                  (cl-every #'eq (cdr key) definitions)))))
    (or (cdr (seq-find (lambda (entry) (funcall same (car entry))) voxmacs-compat--grammars))
        (let ((grammar (let ((phony--default-grammar (phony--copy-grammar phony--default-grammar)))
                         (dolist (name modules)
                           (setf (phony--module-enabled-p (phony--get-module name phony--default-grammar)) t))
                         (phony--finalize-grammar))))
          (push (cons (cons (copy-sequence modules) definitions) grammar) voxmacs-compat--grammars)
          (setq voxmacs-compat--grammars (seq-take voxmacs-compat--grammars 4))
          grammar))))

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

(defun voxmacs-compat--alternative (parsers)
  "`phony-parser--alternative' of PARSERS, stepping only those that may
take the token."
  (let ((parsers (seq-remove #'phony-parser--empty-p parsers)))
    (if (cdr parsers)
        (phony-parser--make
         :parses-function (lambda () (seq-mapcat #'phony-parser--parses parsers))
         :step-function
         (lambda (item)
           (let ((token (funcall phony-parser--literal-normalizer item)))
             (voxmacs-compat--alternative
              (seq-keep (lambda (parser)
                          (let ((wants (phony-parser--wants parser)))
                            (when (or (memq phony-parser--wants-any-token wants) (member token wants))
                              (phony-parser--step parser item))))
                        parsers))))
         :wants-function (lambda () (seq-mapcat #'phony-parser--wants parsers)))
      (or (car parsers) (phony-parser--empty)))))

(defun voxmacs-compat--chain (wrappers follows beginners enders)
  "A parser of commands of WRAPPERS in the order FOLLOWS allows.  One of
BEGINNERS may come first and one of ENDERS last, where FOLLOWS allows."
  (let* ((entries (lambda (ws) (mapcar (lambda (w) (cons (voxmacs-compat--wrapped w) (voxmacs-compat--command w))) ws)))
         (parsers (funcall entries wrappers))
         (enders (funcall entries enders))
         (after (make-hash-table :test #'eq))
         (allowed (lambda (previous entries)
                    (seq-filter (lambda (entry) (funcall follows previous (car entry))) entries)))
         (then (lambda (entries continue)
                 (mapcar (pcase-lambda (`(,name . ,parser))
                           (phony-parser--bind
                            parser
                            (lambda (ast) (phony-parser--map (lambda (tail) (cons ast tail)) (funcall continue name)))))
                         entries))))
    (cl-labels ((commands-after (previous)
                  (with-memoization (gethash previous after)
                    (voxmacs-compat--alternative
                     (append
                      (and (or (null previous) (funcall follows previous nil))
                           (list (phony-parser--return nil)))
                      (funcall then (funcall allowed previous enders) (lambda (_) (phony-parser--return nil)))
                      (funcall then (funcall allowed previous parsers) #'commands-after))))))
      (voxmacs-compat--alternative
       (cons (commands-after nil)
             (funcall then (funcall allowed nil (funcall entries beginners)) #'commands-after))))))

(defun voxmacs-compat--broken-p (rule)
  "Whether RULE names a rule that is not defined, or is an interface
without a provider."
  (cl-typecase rule
    (phony--procedure-rule (not (seq-every-p #'phony--resolved (phony--product-references rule))))
    (phony--interface-rule (not (phony--interface-resolved-provider rule)))))

(defun voxmacs-compat--unparsable (grammar)
  "A table of the rules of GRAMMAR that are `unparsable': they may match
themselves, are broken (`voxmacs-compat--broken-p'), or may match a rule
that is.  phony refuses to export them, and no parser can be built for
them."
  (let ((state (make-hash-table :test #'eq)))
    (named-let visit ((rule nil) (products (phony--get-rules grammar)))
      (let ((unparsable nil))
        (dolist (product products)
          (when (pcase (gethash product state)
                  ((or 'visiting 'unparsable) t)
                  ('nil (puthash product 'visiting state)
                        (eq 'unparsable
                            (puthash product
                                     (if (or (voxmacs-compat--broken-p product)
                                             (visit product (phony--products product)))
                                         'unparsable 'done)
                                     state))))
            (setq unparsable t)))
        (and rule unparsable)))
    state))

(defun voxmacs-compat--utterance (grammar follows)
  "A parser of an utterance of GRAMMAR's commands chained as FOLLOWS
allows, with phony's anchors.  Unparsable rules are left out."
  (let* ((unparsable (voxmacs-compat--unparsable grammar))
         (groups (seq-group-by (lambda (rule)
                                 (cons (phony--procedure-rule-anchor-beginning-p rule)
                                       (phony--procedure-rule-anchor-end-p rule)))
                               (seq-filter (lambda (rule) (and (phony--procedure-rule-p rule) (phony--interactive-p rule)
                                                               (not (eq (gethash rule unparsable) 'unparsable))))
                                           (phony--get-rules grammar))))
         (group (lambda (anchors) (alist-get anchors groups nil nil #'equal))))
    (phony-parser--alternative
     (list (phony-parser--map
            #'list (voxmacs-compat--alternative (mapcar #'voxmacs-compat--command (funcall group '(t . t)))))
           (voxmacs-compat--chain (funcall group '(nil . nil)) follows
                                  (funcall group '(t . nil)) (funcall group '(nil . t)))))))

(defvar voxmacs-compat--parsers (make-hash-table :test #'eq :weakness 'key)
  "Table from grammars to alists from follows functions to parsers,
newest first.")

(defun voxmacs-compat--any (_previous _next) t)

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

(defun voxmacs-compat--rank< (a b)
  "Whether the list of numbers A comes before B, a prefix first."
  (while (and a b (= (car a) (car b)))
    (setq a (cdr a) b (cdr b)))
  (if (and a b) (< (car a) (car b)) (and b t)))

(defun voxmacs-compat-parse (text grammar &optional follows normalize)
  "Every parse of TEXT in GRAMMAR, lowest cost first, then commands of
rules defined first.  FOLLOWS, called with the names of two rules,
PREVIOUS (nil at the start) and NEXT (nil at the end), says whether a
command of NEXT may follow one of PREVIOUS; it is kept with the parser,
so its answers must not change.  NORMALIZE, by default `identity',
normalizes words before comparing.  A parse is (COMMANDS . COST), the
cost the words taken as free text, each command (AST WORDS COST): its
AST, the words of TEXT it took and its share of the cost."
  (let ((follows (or follows #'voxmacs-compat--any))
        (normalize (or normalize #'identity))
        (words (string-split text)))
    (let ((phony-parser--literal-normalizer normalize)
          (phony-parser--literal-normalizer-generation (voxmacs-compat--normalizer-generation normalize)))
      ;; phony's parses and wants caches, the rule-active guards among
      ;; them, last a generation; phony's own parse starts a new one.
      (let ((environment (voxmacs-compat--environment grammar)))
        (unless (and (eq (car environment) (car voxmacs-compat--environment))
                     (equal (cdr environment) (cdr voxmacs-compat--environment)))
          (cl-incf phony-parser--current-generation)
          (setf (nth 2 environment) phony-parser--current-generation)
          (setq voxmacs-compat--environment environment)))
      (voxmacs-compat--parse words grammar follows))))

(defun voxmacs-compat--parse (words grammar follows)
  "The parses of WORDS for `voxmacs-compat-parse'."
  (let* ((cached (gethash grammar voxmacs-compat--parsers))
         (parser (or (alist-get follows cached)
                     (let ((parser (voxmacs-compat--utterance grammar follows)))
                       (puthash grammar (cons (cons follows parser) (seq-take cached 3))
                                voxmacs-compat--parsers)
                       parser)))
         (order (cdr (voxmacs-compat--names grammar)))
         (parses (mapcar (pcase-lambda (`(,commands . ,cost))
                           (let ((rest words))
                             (cons (mapcar (pcase-lambda (`(,ast ,count ,command-cost))
                                             (prog1 (list ast (take count rest) command-cost)
                                               (setq rest (nthcdr count rest))))
                                           commands)
                                   cost)))
                         (phony-parser--parse parser words)))
         (rank (lambda (parse)
                 (cons (cdr parse) (mapcar (lambda (command) (gethash (car-safe (car command)) order 0))
                                           (car parse))))))
    (sort parses (lambda (a b) (voxmacs-compat--rank< (funcall rank a) (funcall rank b))))))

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
