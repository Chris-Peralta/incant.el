;;; init.el --- An example incant.el config -*- lexical-binding: t -*-

;; Copy into your init file.  `:demand t' is needed because `:bind'
;; otherwise defers loading until a key is pressed, and the phony
;; commands would not be defined.

;; incant.el's dependencies are on no package archive: install them first.
(use-package simulacrum
  :vc (:url "https://github.com/ErikPrantare/simulacrum.el"))
(use-package phony
  :vc (:url "https://github.com/ErikPrantare/phony.el"))

(use-package incant
  :vc (:url "https://github.com/Chris-Peralta/incant.el" :rev :newest)
  :demand t
  :bind (("C-c v o" . incant-on)
         ("C-c v x" . incant-off)
         ("C-c v m" . incant-toggle-mute)
         ("C-c v t" . incant-run-command)
         ("C-c v h" . incant-heard))
  :config
  (phony-define-dictionary my-places
    '(("notes" . "~/notes.org")
      ("init" . "~/.emacs.d/init.el")))
  (phony-defun my-visit ("visit" my-places) :interactive t
    (find-file my-places))
  (phony-defun my-save "save file" :interactive t
    (save-buffer))
  (incant-mode 1))

;;; init.el ends here
