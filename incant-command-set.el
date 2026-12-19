;;; incant-command-set.el --- The command set incant.el hears -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; `incant-command-set' names the feature of a command set, such as
;; `my-commands'.  When `incant-mode' turns on, incant.el requires it and reads
;; FEATURE-command-set, a plist doc/command-set.md describes: its
;; vocabulary, the function that runs its commands and its hooks.
;; incant.el hands it the engine's public functions as it starts.

;;; Code:

(require 'cl-lib)
(defvar incant-stdlib-module)
(defvar incant-run-command-table)
(defvar incant-command-set)
(require 'incant-grammar)
(require 'incant-phony)
(require 'incant-parse)
(require 'incant-actions)
(require 'incant-record)

(defconst incant-command-set-contract 1
  "The shape of a command set's plist this incant.el reads: its :contract.")

(defvar incant-mode)
(declare-function incant-run-command "incant-mode")
(declare-function incant-provide-stdlib "incant-mode")
(declare-function incant-unprovide-stdlib "incant-mode")
(declare-function incant-heard "incant-heard")

(defun incant-command-set--stop ()
  "Stop hearing the command set that runs, putting back what it set."
  (when-let* ((set incant-command-set--running))
    (setq incant-command-set--running nil)
    (when-let* ((stop (plist-get set :stop)))
      (condition-case err (funcall stop)
        (error (display-warning 'incant (format "stopping the command set: %s" (error-message-string err))))))
    (when (fboundp 'incant-unprovide-stdlib) (incant-unprovide-stdlib))
    (setq incant-provider-checks nil
          incant-stdlib-module nil
          incant-run-command-table #'ignore)
    (remove-hook 'incant-record-functions (plist-get set :record))
    (dolist (slot (plist-get set :slots))
      (setq incant--slot-providers (assoc-delete-all (car slot) incant--slot-providers)))
    (incant-phony-use nil)
    (incant-grammar-unset-runtime-slots (mapcar #'car (plist-get set :slots)))))

(defun incant-command-set--read (feature)
  "The plist of the command set FEATURE, once required, or a `user-error'."
  (require feature)
  (let* ((name (intern (format "%s-command-set" feature)))
         (set (and (boundp name) (symbol-value name))))
    (unless (plistp set)
      (user-error "incant: `%s' gives no command set `%s'" feature name))
    (unless (eql (plist-get set :contract) incant-command-set-contract)
      (user-error "incant: `%s' is a command set of contract %S, which this incant.el does not know (it reads %s)"
                  name (plist-get set :contract) incant-command-set-contract))
    (dolist (key '(:vocabulary :run))
      (unless (plist-get set key)
        (user-error "incant: `%s' has no %s" name key)))
    set))

(defun incant-command-set--start ()
  "Hear the command set `incant-command-set' names, if any."
  (incant-command-set--stop)
  (when incant-command-set
    (let ((set (incant-command-set--read incant-command-set)))
      (setq incant-command-set--running set)
      (incant-phony-use (plist-get set :vocabulary))
      (setq incant-provider-checks (plist-get set :provider-check)
            incant-stdlib-module (plist-get set :stdlib-module)
            incant-run-command-table (or (plist-get set :completion-table) #'ignore))
      (when-let* ((record (plist-get set :record)))
        (add-hook 'incant-record-functions record))
      (pcase-dolist (`(,slot . ,words) (plist-get set :slots))
        (setf (alist-get slot incant--slot-providers nil nil #'equal) words))
      (when-let* ((start (plist-get set :start)))
        (funcall start (incant-command-set-services)))
      (incant--update-slots)
      (when incant-mode (incant-provide-stdlib)))))

(defun incant-command-set--set (symbol value)
  "Set SYMBOL, `incant-command-set', to VALUE, hearing the new command set
at once while `incant-mode' is on."
  (set-default symbol value)
  (when (bound-and-true-p incant-mode)
    (incant-command-set-start-or-warn)))

(defun incant-command-set-start-or-warn ()
  "Hear the command set `incant-command-set' names, or warn why not and
hear none."
  (condition-case err (incant-command-set--start)
    (error (incant-command-set--stop)
           (display-warning 'incant (format "no command set: %s" (error-message-string err))))))

(defcustom incant-command-set nil
  "The feature of the command set incant.el hears, such as `my-commands', or nil
for the user's own phony rules alone.  `incant-mode' requires it when it
turns on, so setting this loads nothing.  Set while `incant-mode' is on,
it stops the old command set and starts the new one."
  :type '(choice (const :tag "None" nil) (symbol :tag "Feature"))
  :initialize #'custom-initialize-default
  :set #'incant-command-set--set
  :group 'incant)

;;;; Services

(defun incant-command-set--base ()
  "The base values a command set's words stand for, as an alist from
`letters', `numbers' and `ordinals' to (WORD . VALUE) entries."
  (mapcar (lambda (table) (cons table (mapcar (pcase-lambda (`(,word . ,value)) (cons (symbol-name word) value))
                                              (incant-grammar--get table))))
          '(letters numbers ordinals)))

(defun incant-command-set--words-changed ()
  "Fill the command set's slots again and send what changed."
  (incant--update-slots)
  (run-hooks 'incant-grammar-change-hook))

(defun incant-command-set-services ()
  "The plist of incant.el's functions `:start' is called with."
  (list :set-state #'incant-set-state
        :set-speech-mode #'incant-set-speech-mode
        :state (lambda () incant-state)
        :speech-mode (lambda () incant-speech-mode)
        :dictation-available (lambda () incant-dictation-available)
        :say #'incant-run-command
        :sayings #'incant-grammar-sayings
        :spoken #'incant-grammar--spoken
        :base #'incant-command-set--base
        :words-changed #'incant-command-set--words-changed
        :show-history #'incant-heard
        :speech-mode-change 'incant-speech-mode-change-hook))

;;;; Running

(defun incant-command-set-run (command)
  "Run COMMAND, as `incant-parse-command' reads it, with the command set's
`:run' and `incant-run-function'.  Return the function that ran, if it
gave one, once it called back with no error; signal the error it
called back with; or return `pending' when it calls back later, with
the answer to the helper waiting."
  (let ((run (or (plist-get incant-command-set--running :run) (user-error "no command set runs commands"))))
    (incant--run-with-done (lambda (done) (funcall run command done)))))

(provide 'incant-command-set)

;;; incant-command-set.el ends here
