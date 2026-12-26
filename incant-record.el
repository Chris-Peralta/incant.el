;;; incant-record.el --- Record sessions as reproducible test clips -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; `incant-record-session' has the helper also write what it hears to a
;; WAV file, and saves alongside it the helper's events, the buffer
;; before and after, and what the command set saves of the screen at
;; the start.  A failure the
;; author reports this way can be replayed with `incant stdio -input'.
;; While a password is read, Incant records silence and the events say
;; so, without the words heard.

;;; Code:

(require 'incant-process)

(defcustom incant-record-directory (locate-user-emacs-file "incant-recordings/")
  "Where `incant-record-session' saves recordings."
  :type 'directory
  :group 'incant)

(defvar incant--recording nil "Plist of the recording in progress.")
(defvar incant-mode)

(defvar incant-record-functions nil
  "Functions called with the directory of a recording as it starts, in its
buffer, to save there what they need to replay it.")

(defun incant--record-event (msg)
  (when (and incant--recording
             (not (and incant--sensitive
                       (member (alist-get 'method msg) '("phrase" "partial" "rejected")))))
    (with-temp-buffer
      (insert (json-serialize `((t_ms . ,(round (* 1000 (- (float-time) (plist-get incant--recording :start)))))
                                (event . ,msg)))
              "\n")
      (append-to-file (point-min) (point-max) (expand-file-name "events.jsonl" (plist-get incant--recording :dir))))))

(defun incant-record-write (dir name content)
  "Write CONTENT to the file NAME in DIR."
  (with-temp-file (expand-file-name name dir) (insert content)))

(defun incant-record-session ()
  "Start recording the voice session in this buffer, or stop the recording."
  (interactive)
  (if incant--recording
      (let ((dir (plist-get incant--recording :dir)))
        (with-current-buffer (plist-get incant--recording :buffer)
          (incant-record-write dir "after.txt" (buffer-string)))
        (incant--request "record" '((path . "")))
        (remove-hook 'incant-event-functions #'incant--record-event)
        (setq incant--recording nil)
        (when (and incant--restart-pending (incant-running-p)) (incant--restart))
        (message "incant: recording saved in %s" dir))
    (let ((dir (file-name-as-directory
                (expand-file-name (format-time-string "%Y%m%d-%H%M%S") incant-record-directory))))
      ;; The user's only: a recording may hold anything said.
      (with-file-modes #o700 (make-directory dir t))
      (incant-record-write dir "before.txt" (buffer-string))
      (run-hook-with-args 'incant-record-functions dir)
      (incant-record-write dir "point.txt" (number-to-string (point)))
      (unless incant-mode (incant-mode 1))
      (unless (incant-running-p) (incant--start))
      (setq incant--recording (list :dir dir :buffer (current-buffer) :start (float-time)))
      (incant--request "record" `((path . ,(expand-file-name "audio.wav" dir))))
      (add-hook 'incant-event-functions #'incant--record-event)
      (message "incant: recording to %s; run this command again to stop" dir))))

(provide 'incant-record)
;;; incant-record.el ends here
