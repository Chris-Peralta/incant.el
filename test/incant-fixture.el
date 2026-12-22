;;; incant-fixture.el --- A command set for incant.el's tests -*- lexical-binding: t -*-

;; The smallest command set, as doc/command-set.md describes one: a few
;; commands, one taking a word and one a basket, an interface a user may
;; provide, a slot filled at runtime, dictation and a vocabulary of its
;; own for Lisp buffers, beside the base's words.  Its rules are plain
;; phony; its vocabulary gives their meanings.

(require 'phony)

(phony-define-module incant-fixture)

;; The chain's words, said only where the vocabulary chains.
(phony-defun incant-fixture-chain/separator "then" :module incant-fixture :interactive (incant-fixture-chain) nil)
(phony-defun incant-fixture-chain/ender "over" :module incant-fixture :interactive (incant-fixture-chain) nil)

(phony-define-dictionary incant-fixture-fruit :module incant-fixture
  '(("apple" . "apple") ("pear" . "pear")))

;; Filled at runtime, from `incant-fixture-tools'.
(phony-define-dictionary incant-fixture-tool :module incant-fixture nil)

(phony-defun incant-fixture-basket/default ((fruit incant-fixture-fruit))
  :module incant-fixture :interactive nil
  :mode (global incant-fixture-vocabulary-awake incant-fixture-vocabulary-lispwords)
  fruit)

(phony-define-interface incant-fixture-basket
  :module incant-fixture :default incant-fixture-basket/default
  :mode (global incant-fixture-vocabulary-awake incant-fixture-vocabulary-lispwords))

;; Renamable literals: a dictionary of one entry each.
(dolist (literal '("say hello" "plant" "pick" "use" "dictation mode" "command mode" "eval now" "lisp mode" "quote"))
  (eval `(phony-define-dictionary ,(intern (concat "incant-fixture-literal/" (string-replace " " "-" literal)))
           :module incant-fixture '((,literal . ,literal)))
        t))

(defmacro incant-fixture--template (part name &rest pattern)
  "A template of PART named NAME matching PATTERN, (BINDING RULE) pairs,
whose value is its bindings."
  `(phony-defun ,(intern (format "incant-fixture-%s/%s" part name)) ,pattern
     :module incant-fixture :interactive (,(intern (format "incant-fixture-vocabulary-%s" part)))
     (list ,@(mapcar (lambda (p) `(cons ,(symbol-name (car p)) ,(car p))) pattern))))

(incant-fixture--template awake say-hello (said incant-fixture-literal/say-hello))
(incant-fixture--template awake plant-fruit (said incant-fixture-literal/plant) (fruit incant-fixture-fruit))
(incant-fixture--template awake pick-basket (said incant-fixture-literal/pick) (basket incant-fixture-basket))
(incant-fixture--template awake use-tool (said incant-fixture-literal/use) (tool incant-fixture-tool))
(incant-fixture--template awake dictation-mode (said incant-fixture-literal/dictation-mode))
(incant-fixture--template awake lisp-mode (said incant-fixture-literal/lisp-mode))
(incant-fixture--template dictation command-mode (said incant-fixture-literal/command-mode))
(incant-fixture--template dictation text (text phony--builtin-phrase))
(incant-fixture--template lispwords eval-now (said incant-fixture-literal/eval-now))
(incant-fixture--template lispwords quote-basket (said incant-fixture-literal/quote) (basket incant-fixture-basket))

(defvar incant-fixture-tools '("saw")
  "The words of the tool slot.")

(defvar incant-fixture-fruits '("apple" "pear")
  "The words of the fruit slot.")

(define-minor-mode incant-fixture-shed-mode
  "While on, the tool slot holds a hammer too."
  :global t)

(defun incant-fixture--tools ()
  (if incant-fixture-shed-mode (cons "hammer" incant-fixture-tools) incant-fixture-tools))

(defvar incant-fixture--services nil
  "What incant.el gave `incant-fixture-start'.")

(defun incant-fixture-start (services)
  (setq incant-fixture--services services))

(defun incant-fixture-stop ()
  (setq incant-fixture--services nil))

(defun incant-fixture-run (command done)
  "Run COMMAND, then call DONE."
  (let ((basket (plist-get command :basket)))
    (pcase (plist-get command :command)
      ("say hello" (insert "hello"))
      ("plant" (insert (plist-get command :fruit)))
      ;; A user's provider gives (:provided . VALUE); the default its bindings.
      ("pick" (insert (if (eq (car-safe basket) :provided) (cdr basket) (cdr (assoc "fruit" basket)))))
      ("use" (insert (plist-get command :tool)))
      ("dictation mode" (funcall (plist-get incant-fixture--services :set-speech-mode) 'dictation))
      ("command mode" (funcall (plist-get incant-fixture--services :set-speech-mode) 'command))
      ("prose" (insert (plist-get command :text)))
      ("eval now" (insert "evaluated"))
      ("lisp mode" (emacs-lisp-mode))
      (name (user-error "no command %s" name))))
  (funcall done nil)
  #'incant-fixture-run)

(defvar incant-fixture-command-set
  (list :contract 1
        :vocabulary
        '(:module incant-fixture
          :prefix "incant-fixture-"
          :rules ((incant-fixture-chain/separator)
                  (incant-fixture-chain/ender)
                  (incant-fixture-fruit :field "fruit")
                  (incant-fixture-tool :field "tool")
                  (incant-fixture-basket/default :provider-of incant-fixture-basket)
                  (incant-fixture-basket :provider incant-fixture-basket/default :field "basket")
                  (incant-fixture-literal/say-hello :literal "say hello")
                  (incant-fixture-literal/plant :literal "plant")
                  (incant-fixture-literal/pick :literal "pick")
                  (incant-fixture-literal/use :literal "use")
                  (incant-fixture-literal/dictation-mode :literal "dictation mode")
                  (incant-fixture-literal/command-mode :literal "command mode")
                  (incant-fixture-literal/eval-now :literal "eval now")
                  (incant-fixture-literal/lisp-mode :literal "lisp mode")
                  (incant-fixture-literal/quote :literal "quote")
                  (incant-fixture-awake/say-hello)
                  (incant-fixture-awake/plant-fruit)
                  (incant-fixture-awake/pick-basket)
                  (incant-fixture-awake/use-tool)
                  (incant-fixture-awake/dictation-mode)
                  (incant-fixture-awake/lisp-mode)
                  (incant-fixture-dictation/command-mode)
                  (incant-fixture-dictation/text)
                  (incant-fixture-lispwords/eval-now)
                  (incant-fixture-lispwords/quote-basket))
          :version 1
          :parts (awake dictation lispwords)
          :mixes ((lisp lispwords awake))
          :text (:command "prose" :field "text")
          :drop "cancel cancel"
          :sleep "sleep now"
          :chain (:separator "then" :ender "over" :vocabularies (awake lisp)
                  :ends ("{dictation mode}" "{command mode}"))
          :wake (:phrase "wake up" :candidates ("wake up")))
        :run #'incant-fixture-run
        :start #'incant-fixture-start
        :stop #'incant-fixture-stop
        :slots '(("tool" . incant-fixture--tools) ("fruit" . (lambda () incant-fixture-fruits)))
        :slot-candidates (lambda () (unless incant-fixture-shed-mode
                                      (list (list (cons "tool" (cons "hammer" incant-fixture-tools))))))
        :vocabulary-function (lambda () (and (derived-mode-p 'emacs-lisp-mode) 'lisp))
        :provider-check '((incant-fixture-basket . stringp))
        :record (lambda (dir) (let ((text (buffer-string))) (with-temp-file (expand-file-name "fixture.txt" dir) (insert text))))))

(provide 'incant-fixture)
;;; incant-fixture.el ends here
