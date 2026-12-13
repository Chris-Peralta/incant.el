;;; incant-heard.el --- The voice commands heard -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; `incant-heard' shows each phrase heard and how it went, newest last.
;; A command's phrase is a button describing the function that ran it.
;; The mode line shows the last phrase for `incant-heard-seconds'.

;;; Code:

(require 'incant-actions)

(defcustom incant-heard-lines 1000
  "Lines the log keeps."
  :type 'natnum
  :group 'incant)

(defcustom incant-heard-seconds 4
  "Seconds the mode line shows the last phrase heard while awake; 0
never shows it."
  :type 'number
  :group 'incant)

(defface incant-heard-failed '((t :inherit error))
  "The last phrase heard in the mode line, when it was refused.")

(defface incant-heard-rejected '((t :inherit shadow))
  "The last phrase heard in the mode line, when it was not a command.")

(defvar incant-heard--last nil
  "(TEXT RESULT TIME) of the last phrase heard.")

(defun incant-heard-mode-line ()
  "The last phrase heard, for the mode line, while it is recent."
  (pcase incant-heard--last
    (`(,text ,result ,time)
     (when (< (- (float-time) time) incant-heard-seconds)
       (concat " " (propertize (concat "\"" (string-replace "%" "%%" (truncate-string-to-width text 40 nil nil "...")) "\"")
                               'face (pcase result
                                       ('failed 'incant-heard-failed)
                                       ('rejected 'incant-heard-rejected))))))))

(defun incant-heard--show (text result)
  "Show TEXT in the mode line, unless RESULT says it was ignored."
  (when (and (not (eq result 'ignored)) (> incant-heard-seconds 0))
    (setq incant-heard--last (list text result (float-time)))
    (force-mode-line-update t)
    (run-with-timer incant-heard-seconds nil #'force-mode-line-update t)))

(add-hook 'incant-command-functions #'incant-heard--show)

(defconst incant-heard--buffer "*incant heard*")

(define-derived-mode incant-heard-mode special-mode "Incant-Heard"
  "The voice commands heard, newest last.")

(defun incant-heard--buffer ()
  (or (get-buffer incant-heard--buffer)
      (with-current-buffer (get-buffer-create incant-heard--buffer)
        (incant-heard-mode)
        (current-buffer))))

(defun incant-heard--record (text result)
  "Add TEXT and RESULT to the log."
  (let ((fn incant-running-function))
    (with-current-buffer (incant-heard--buffer)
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
          (forward-line (- (count-lines (point-min) (point-max)) incant-heard-lines))
          (delete-region (point-min) (point)))
        (pcase-dolist (`(,w . ,at-end) follow)
          (when at-end (set-window-point w (point-max))))))))

(add-hook 'incant-command-functions #'incant-heard--record)

;;;###autoload
(defun incant-heard ()
  "Show the voice commands heard, newest last."
  (interactive)
  (pop-to-buffer (incant-heard--buffer))
  (goto-char (point-max)))

(provide 'incant-heard)
;;; incant-heard.el ends here
