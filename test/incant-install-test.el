;;; voxmacs-install-test.el --- Installing the helper from a release -*- lexical-binding: t -*-

(require 'voxmacs-test-helpers)
(require 'voxmacs-install)

(defmacro voxmacs-test-with-release (sums-fn &rest body)
  "Run BODY with `voxmacs-release-url' at a local release holding a helper
archive and SUMS-FN's SHA256SUMS (called with the real file).  BODY sees
`dir', an empty install directory, and `install', which installs and
returns the callback's argument."
  (declare (indent 1))
  `(let* ((root (make-temp-file "voxmacs-release" t))
          (release (expand-file-name "release/" root))
          (dir (expand-file-name "emacs.d/" root))
          (voxmacs-release-url (concat "file://" release))
          (install (lambda ()
                     (let ((result 'pending))
                       (voxmacs--install '("voxmacs-helper-test.tar.gz") dir (lambda (e) (setq result e)))
                       (with-timeout (10 (error "install did not finish"))
                         (while (eq result 'pending) (accept-process-output nil 0.02)))
                       result))))
     (unwind-protect
         (let ((stage (expand-file-name "stage/voxmacs-helper/" root)))
           (make-directory stage t)
           (make-directory release t)
           (with-temp-file (expand-file-name "voiced" stage) (insert "#!/bin/sh\n"))
           (call-process "tar" nil nil nil "czf" (expand-file-name "voxmacs-helper-test.tar.gz" release)
                         "-C" (expand-file-name "stage" root) "voxmacs-helper")
           (let ((real (with-temp-buffer
                         (call-process "sh" nil t nil "-c" (format "cd %s && (sha256sum * 2>/dev/null || shasum -a 256 *)"
                                                                   (shell-quote-argument release)))
                         (buffer-string))))
             (with-temp-file (expand-file-name "SHA256SUMS" release) (insert (funcall ,sums-fn real))))
           ,@body)
       (delete-directory root t))))

(ert-deftest voxmacs-install-unpacks-a-matching-archive ()
  (voxmacs-test-with-release #'identity
    (should (null (funcall install)))
    (should (file-exists-p (expand-file-name "voxmacs-helper/voiced" dir)))))

(ert-deftest voxmacs-install-refuses-an-archive-that-does-not-match ()
  (voxmacs-test-with-release (lambda (sums) (replace-regexp-in-string "^[0-9a-f]\\{8\\}" "00000000" sums))
    (should (string-match-p "does not match" (funcall install)))
    (should-not (file-exists-p (expand-file-name "voxmacs-helper" dir)))))

(ert-deftest voxmacs-install-reports-a-missing-archive ()
  (voxmacs-test-with-release #'identity
    (delete-file (expand-file-name "voxmacs-helper-test.tar.gz" release))
    (should (string-match-p "curl failed" (funcall install)))))

(ert-deftest voxmacs-install-reports-an-unpack-failure ()
  (voxmacs-test-with-release #'identity
    (with-temp-file (directory-file-name dir) (insert "a file where the directory should be"))
    (should (stringp (funcall install)))))

(ert-deftest voxmacs-install-refuses-unreleased-platforms-before-asking ()
  (let ((system-type 'gnu/linux)
        (system-configuration "aarch64-unknown-linux-gnu"))
    (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) (error "asked"))))
      (should (string-match-p "no helper is released"
                              (cadr (should-error (call-interactively #'voxmacs-install-helper)
                                                  :type 'user-error)))))))

(ert-deftest voxmacs-install-version-matches-the-package-header ()
  (require 'lisp-mnt)
  (should (equal voxmacs-version
                 (lm-version (expand-file-name "voxmacs.el" (file-name-directory (locate-library "voxmacs-install")))))))
