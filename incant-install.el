;;; voxmacs-install.el --- Download the helper and its models -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; `voxmacs-install-helper' fetches this platform's release archive (the
;; helper, its libraries and models), checks it against the release's
;; SHA256SUMS and unpacks it into `user-emacs-directory'.  Uses curl, tar
;; and sha256sum or shasum, which Linux and macOS have.

;;; Code:

(require 'voxmacs-process)

(defconst voxmacs-version "0.0.3"
  "The package version, as in voxmacs.el's header.  A release tagged
v<version> holds the matching helper.")

(defcustom voxmacs-release-url
  (format "https://github.com/voxmacs/voxmacs/releases/download/v%s/" voxmacs-version)
  "Where `voxmacs-install-helper' downloads from, ending in a slash."
  :type 'string
  :group 'voxmacs)

(defconst voxmacs--dictation-archive "voxmacs-dictation-model.tar.gz")

(defconst voxmacs--released-platforms '("linux-x86_64" "darwin-arm64" "darwin-x86_64"))

(defun voxmacs--platform ()
  (let ((os (pcase system-type ('gnu/linux "linux") ('darwin "darwin")))
        (arch (car (split-string system-configuration "-"))))
    (let ((platform (format "%s-%s" os (if (equal arch "aarch64") "arm64" arch))))
      (unless (and os (member platform voxmacs--released-platforms))
        (user-error "voxmacs: no helper is released for %s; build one with tools/build-dist.sh"
                    system-configuration))
      platform)))

(defun voxmacs--install-call (command then fail)
  "Run COMMAND, then call THEN with its output, or FAIL with an error string."
  (let ((buf (generate-new-buffer " *voxmacs-install*")))
    (make-process
     :name "voxmacs-install" :buffer buf :command command :noquery t :connection-type 'pipe
     :sentinel (lambda (proc _)
                 (unless (process-live-p proc)
                   (let ((out (with-current-buffer buf (buffer-string))))
                     (kill-buffer buf)
                     (if (eql (process-exit-status proc) 0)
                         ;; Errors in a sentinel are only logged by Emacs.
                         (condition-case err (funcall then out)
                           (error (funcall fail (error-message-string err))))
                       (funcall fail (format "%s failed: %s" (car command) (string-trim out))))))))))

(defun voxmacs--sha256-command (file)
  (if (executable-find "sha256sum")
      (list "sha256sum" file)
    (list "shasum" "-a" "256" file)))

(defun voxmacs--install (archives dir callback)
  "Download ARCHIVES, check them and unpack them into DIR.
CALLBACK gets nil on success or an error string.  Nothing is unpacked
unless every archive matches SHA256SUMS."
  (let* ((tmp (make-temp-file "voxmacs-install" t))
         (sums (expand-file-name "SHA256SUMS" tmp))
         (finish (lambda (err) (delete-directory tmp t) (funcall callback err)))
         (fetch (lambda (name then)
                  (message "voxmacs: downloading %s" name)
                  (voxmacs--install-call
                   (list "curl" "-sSfL" "-o" (expand-file-name name tmp) (concat voxmacs-release-url name))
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
                           (voxmacs--install-call
                            (voxmacs--sha256-command (expand-file-name name tmp))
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
              (voxmacs--install-call
               (list "tar" "xzf" (expand-file-name (car todo) tmp) "-C" dir)
               (lambda (_) (funcall unpack (cdr todo))) finish))))
    (funcall fetch "SHA256SUMS" (lambda () (funcall check archives)))))

;;;###autoload
(defun voxmacs-install-helper (dictation)
  "Download the helper and its models for this platform.
With DICTATION, also the optional dictation model: 470 MB to download
and 1 GB of memory while listening."
  (interactive (progn (voxmacs--platform)
                      (list (y-or-n-p "Also download the dictation model (470 MB, uses 1 GB of memory)? "))))
  (let ((archives (cons (format "voxmacs-helper-%s.tar.gz" (voxmacs--platform))
                        (when dictation (list voxmacs--dictation-archive))))
        (installed (locate-user-emacs-file "voxmacs-helper/voiced")))
    (voxmacs--install
     archives user-emacs-directory
     (lambda (err)
       (if err
           (message "voxmacs: install failed: %s" err)
         (unless (file-executable-p voxmacs-helper-program)
           (setq voxmacs-helper-program installed))
         (message "voxmacs: helper installed in %s; M-x voxmacs-on to start"
                  (file-name-directory installed)))))))

(provide 'voxmacs-install)
;;; voxmacs-install.el ends here
