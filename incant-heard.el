;;; voxmacs-heard.el --- The voice commands heard -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; `voxmacs-heard' shows each phrase heard and how it went, newest last.
;; A command's phrase is a button describing the function that ran it.

;;; Code:

(require 'voxmacs-actions)

(defcustom voxmacs-heard-lines 1000
  "Lines the log keeps."
  :type 'natnum
  :group 'voxmacs)

(defconst voxmacs-heard--buffer "*voxmacs heard*")

(define-derived-mode voxmacs-heard-mode special-mode "Voxmacs-Heard"
  "The voice commands heard, newest last.")

(defun voxmacs-heard--buffer ()
  (or (get-buffer voxmacs-heard--buffer)
      (with-current-buffer (get-buffer-create voxmacs-heard--buffer)
        (voxmacs-heard-mode)
        (current-buffer))))

(defun voxmacs-heard--record (text result)
  "Add TEXT and RESULT to the log."
  (let ((fn voxmacs-running-function))
    (with-current-buffer (voxmacs-heard--buffer)
      (let ((inhibit-read-only t)
            (follow (mapcar (lambda (w) (cons w (= (window-point w) (point-max))))
                            (get-buffer-window-list nil nil t))))
        (save-excursion
          (goto-char (point-max))
          (insert (format-time-string "%T ") (format "%-9s" result))
          (if (and fn (symbolp fn))
              (insert-text-button text 'action (lambda (_) (describe-function fn))
                                  'help-echo (format "Show `%s'" fn))
            (insert text))
          (insert "\n")
          (goto-char (point-min))
          (forward-line (- (count-lines (point-min) (point-max)) voxmacs-heard-lines))
          (delete-region (point-min) (point)))
        (pcase-dolist (`(,w . ,at-end) follow)
          (when at-end (set-window-point w (point-max))))))))

(add-hook 'voxmacs-command-functions #'voxmacs-heard--record)

;;;###autoload
(defun voxmacs-heard ()
  "Show the voice commands heard, newest last."
  (interactive)
  (pop-to-buffer (voxmacs-heard--buffer))
  (goto-char (point-max)))

(provide 'voxmacs-heard)
;;; voxmacs-heard.el ends here
