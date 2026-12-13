;;; incant-install.el --- Download the helper and its models -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; `incant-install-helper' fetches this platform's release archive
;; (incant and its libraries), checks it against the release's
;; SHA256SUMS and unpacks it into `user-emacs-directory'.  Uses curl, tar
;; and sha256sum or shasum, which Linux and macOS have.  Then
;; `incant-setup-models' has incant download its models, each checked
;; against a SHA-256 pinned in incant, and approve this Emacs.

;;; Code:

(require 'incant-process)

(defconst incant-version "0.0.3"
  "The package version, as in incant.el's header.  A release tagged
v<version> holds the matching helper.")

(defcustom incant-release-url
  (format "https://github.com/voxmacs/voxmacs/releases/download/v%s/" incant-version)
  "Where `incant-install-helper' downloads from, ending in a slash."
  :type 'string
  :group 'incant)

(defconst incant--released-platforms '("linux-x86_64" "darwin-arm64" "darwin-x86_64"))

(defun incant--platform ()
  (let ((os (pcase system-type ('gnu/linux "linux") ('darwin "darwin")))
        (arch (car (split-string system-configuration "-"))))
    (let ((platform (format "%s-%s" os (if (equal arch "aarch64") "arm64" arch))))
      (unless (and os (member platform incant--released-platforms))
        (user-error "incant: no helper is released for %s; build one with tools/build-dist.sh"
                    system-configuration))
      platform)))

(defun incant--install-call (command then fail)
  "Run COMMAND, then call THEN with its output, or FAIL with an error string."
  (let ((buf (generate-new-buffer " *incant-install*")))
    (make-process
     :name "incant-install" :buffer buf :command command :noquery t :connection-type 'pipe
     :sentinel (lambda (proc _)
                 (unless (process-live-p proc)
                   (let ((out (with-current-buffer buf (buffer-string))))
                     (kill-buffer buf)
                     (if (eql (process-exit-status proc) 0)
                         ;; Errors in a sentinel are only logged by Emacs.
                         (condition-case err (funcall then out)
                           (error (funcall fail (error-message-string err))))
                       (funcall fail (format "%s failed: %s" (car command) (string-trim out))))))))))

(defun incant--sha256-command (file)
  (if (executable-find "sha256sum")
      (list "sha256sum" file)
    (list "shasum" "-a" "256" file)))

(defun incant--install (archives dir callback)
  "Download ARCHIVES, check them and unpack them into DIR.
CALLBACK gets nil on success or an error string.  Nothing is unpacked
unless every archive matches SHA256SUMS."
  (let* ((tmp (make-temp-file "incant-install" t))
         (sums (expand-file-name "SHA256SUMS" tmp))
         (finish (lambda (err) (delete-directory tmp t) (funcall callback err)))
         (fetch (lambda (name then)
                  (message "incant: downloading %s" name)
                  (incant--install-call
                   (list "curl" "-sSfL" "-o" (expand-file-name name tmp) (concat incant-release-url name))
                   (lambda (_) (funcall then)) finish)))
         (want (lambda (name)
                 (with-temp-buffer
                   (insert-file-contents sums)
                   (when (re-search-forward (concat "^\\([0-9a-f]+\\)  " (regexp-quote name) "$") nil t)
                     (match-string 1)))))
         check unpack)
    (setq check
          (lambda (todo)
            (if (null todo)
                (funcall unpack archives)
              (let ((name (car todo)))
                (funcall fetch name
                         (lambda ()
                           (incant--install-call
                            (incant--sha256-command (expand-file-name name tmp))
                            (lambda (out)
                              (if (equal (car (split-string out)) (funcall want name))
                                  (funcall check (cdr todo))
                                (funcall finish (format "%s does not match SHA256SUMS" name))))
                            finish)))))))
    (setq unpack
          (lambda (todo)
            (if (null todo)
                (funcall finish nil)
              (make-directory dir t)
              (incant--install-call
               (list "tar" "xzf" (expand-file-name (car todo) tmp) "-C" dir)
               (lambda (_) (funcall unpack (cdr todo))) finish))))
    (funcall fetch "SHA256SUMS" (lambda () (funcall check archives)))))

;;;###autoload
(defun incant-install-helper (dictation)
  "Download incant for this platform, then its models.
With DICTATION, also the optional dictation model: 470 MB to download
and 1 GB of memory while listening."
  (interactive (progn (incant--platform)
                      (list (y-or-n-p "Also download the dictation model (470 MB, uses 1 GB of memory)? "))))
  (let ((installed (locate-user-emacs-file (concat "incant/" incant--helper-file))))
    (incant--install
     (list (format "incant-%s.tar.gz" (incant--platform))) user-emacs-directory
     (lambda (err)
       (if err
           (message "incant: install failed: %s" err)
         (unless (file-executable-p incant-program)
           (setq incant-program installed))
         (incant-setup-models dictation))))))

(defun incant--emacs-executable ()
  "The executable this Emacs runs, which Incant approves: on Linux the
one the OS names, as Incant reads it, not a wrapper script that ran it."
  (let ((exe (format "/proc/%d/exe" (emacs-pid))))
    (if (file-symlink-p exe)
        (string-remove-suffix " (deleted)" (file-symlink-p exe))
      (file-truename (expand-file-name invocation-name invocation-directory)))))

;;;###autoload
(defun incant-setup-models (&optional dictation callback)
  "Have incant download the models it needs and approve this Emacs.
With DICTATION, also the dictation model.  Progress shows in the echo
area.  CALLBACK, if given, gets nil once done, or an error string."
  (interactive (list (y-or-n-p "Also download the dictation model (470 MB, uses 1 GB of memory)? ")))
  (unless (file-executable-p incant-program)
    (user-error "incant: incant is not at %s; M-x incant-install-helper downloads it" incant-program))
  (let ((buf (generate-new-buffer " *incant-setup*")))
    (make-process
     :name "incant-setup" :buffer buf :noquery t :connection-type 'pipe
     :command `(,incant-program "setup" "-allow" ,(incant--emacs-executable)
                                        ,@(when dictation '("-dictation")))
     :filter (lambda (proc chunk)
               (incant--lines proc chunk
                               (lambda (line)
                                 (with-current-buffer buf (insert line "\n"))
                                 (message "incant: incant setup: %s" line))))
     :sentinel (lambda (proc _)
                 (unless (process-live-p proc)
                   (let ((ok (eql (process-exit-status proc) 0))
                         (out (with-current-buffer buf (string-trim (buffer-string)))))
                     (kill-buffer buf)
                     (if ok
                         (message "incant: Incant is set up; M-x incant-on to start")
                       (message "incant: incant setup failed: %s" out))
                     (when callback (funcall callback (unless ok out)))))))))

(provide 'incant-install)
;;; incant-install.el ends here
