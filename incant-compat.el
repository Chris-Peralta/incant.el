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

(defun voxmacs-compat-provider-module (module)
  "The module the interfaces of MODULE find providers in, or nil."
  (gethash module (phony--grammar-module-provision phony--default-grammar)))

(defun voxmacs-compat-set-provider-module (module provider)
  "Have the interfaces of MODULE find providers in the module PROVIDER, or
with nil in none, as `phony-provide-from' does."
  (cl-incf phony--definitions-tick)
  (if provider
      (puthash module provider (phony--grammar-module-provision phony--default-grammar))
    (remhash module (phony--grammar-module-provision phony--default-grammar))))

(provide 'voxmacs-compat)
;;; voxmacs-compat.el ends here
