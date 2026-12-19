;;; incant.el --- Hear phony commands through Incant -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later
;; Version: 0.0.3
;; Package-Requires: ((emacs "30.1") (phony "4.2.0") (simulacrum "2.0.0"))
;; URL: https://github.com/Chris-Peralta/incant.el

;;; Commentary:

;; `incant-mode' listens through Incant, the speech engine, and runs
;; the phony commands it hears: a user's own `phony-defun' rules and a
;; command set's.  See README.md.

;;; Code:

(require 'incant-mode)

;;;###autoload (autoload 'incant-on "incant" nil t)
;;;###autoload (autoload 'incant-mode "incant" nil t)
;;;###autoload (autoload 'incant-run-command "incant" nil t)
;;;###autoload (autoload 'incant-record-session "incant" nil t)

(provide 'incant)
;;; incant.el ends here
