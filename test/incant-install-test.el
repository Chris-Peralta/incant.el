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
           (with-temp-file (expand-file-name "incant" stage) (insert "#!/bin/sh\n"))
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
    (should (file-exists-p (expand-file-name "voxmacs-helper/incant" dir)))))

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

(ert-deftest voxmacs-setup-models-approves-this-emacs-and-shows-progress ()
  (let* ((dir (make-temp-file "voxmacs-setup" t))
         (voxmacs-helper-program (expand-file-name "incant" dir))
         (args (expand-file-name "args" dir))
         (messages nil)
         (result 'pending))
    (unwind-protect
        (progn
          (with-temp-file voxmacs-helper-program
            (insert "#!/bin/sh\necho \"$@\" > " (shell-quote-argument args)
                    "\necho downloading model.tar.bz2: 10 MB of 20 MB\n"))
          (set-file-modes voxmacs-helper-program #o755)
          (cl-letf (((symbol-function 'message)
                     (lambda (fmt &rest a) (push (apply #'format fmt a) messages))))
            (voxmacs-setup-models t (lambda (err) (setq result err)))
            (with-timeout (10 (error "setup did not finish"))
              (while (eq result 'pending) (accept-process-output nil 0.02))))
          (should (null result))
          (should (equal (with-temp-buffer (insert-file-contents args) (string-trim (buffer-string)))
                         (format "setup -allow %s -dictation" (voxmacs--emacs-executable))))
          (should (seq-find (lambda (m) (string-match-p "10 MB of 20 MB" m)) messages)))
      (delete-directory dir t))))

(ert-deftest voxmacs-install-version-matches-the-package-header ()
  (require 'lisp-mnt)
  (should (equal voxmacs-version
                 (lm-version (expand-file-name "voxmacs.el" (file-name-directory (locate-library "voxmacs-install")))))))

(ert-deftest voxmacs-install-approves-the-executable-incant-sees ()
  "Not a wrapper script that ran Emacs, as Nix's are."
  (skip-unless (eq system-type 'gnu/linux))
  (let* ((dir (make-temp-file "voxmacs-wrapper" t))
         (invocation-directory (file-name-as-directory dir))
         (invocation-name "emacs"))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "emacs" dir) (insert "#!/bin/sh\nexec emacs-real \"$@\"\n"))
          (should (equal (voxmacs--emacs-executable)
                         (file-truename (format "/proc/%d/exe" (emacs-pid))))))
      (delete-directory dir t))))
