;;; incant-fixture.el --- A command set for incant.el's tests -*- lexical-binding: t -*-

;; The smallest command set: three commands, one taking a word and one a
;; basket, an interface a user may provide, built with the macros a
;; command set uses, beside the base's words.

(require 'incant-phony)
(require 'incant-actions)
(require 'incant-parse)

(incant-vocabulary-data
 :module incant-fixture
 :prefix "incant-fixture-"
 :version 1
 :parts (awake)
 :text (:command "prose" :field "text")
 :drop "cancel cancel"
 :sleep "sleep now"
 :chain (:separator "then" :ender "over" :vocabularies (awake))
 :wake (:phrase "wake up" :candidates ("wake up")))

(incant-slot fruit :field "fruit"
  "apple" "pear")

(incant-rule basket (awake) :interface t :value incant-fixture--basket :field "basket"
  fruit)

(defun incant-fixture--basket (bindings)
  "The fruit of a basket's BINDINGS."
  (cdr (assoc "fruit" bindings)))

(setf (alist-get 'incant-fixture-basket incant-provider-checks) #'stringp)

(incant-template awake ("say hello"))
(incant-template awake ("plant" fruit))
(incant-template awake ("pick" basket))

(incant-define-command "say hello" ()
  "Type hello."
  (insert "hello"))

(incant-define-command "plant" (&key fruit)
  "Type FRUIT."
  (insert fruit))

(incant-define-command "pick" (&key basket)
  "Type the fruit of BASKET, the basket's bindings or what a user's
provider gave."
  (insert (or (incant-parse-provided basket) (incant-fixture--basket basket))))

(provide 'incant-fixture)
;;; incant-fixture.el ends here
