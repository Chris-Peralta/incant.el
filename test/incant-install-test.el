;;; incant-install-test.el --- Installing the helper from a release -*- lexical-binding: t -*-

(require 'ert)
(require 'incant-install)

(defun incant-test-sign (sums key)
  "Sign the file SUMS with KEY, an ssh private key file, as a release does."
  (delete-file (concat sums ".sig"))
  (unless (zerop (call-process "ssh-keygen" nil nil nil "-Y" "sign" "-q" "-f" key
                               "-n" "incant-release" sums))
    (error "ssh-keygen could not sign")))

(defun incant-test-key (file)
  "Make an ssh key pair FILE and FILE.pub, returning the public key."
  (call-process "ssh-keygen" nil nil nil "-q" "-t" "ed25519" "-N" "" "-C" "test" "-f" file)
  (with-temp-buffer (insert-file-contents (concat file ".pub")) (string-trim (buffer-string))))

(defmacro incant-test-with-release (sums-fn &rest body)
  "Run BODY with `incant-release-url' at a local release of version 9.9.9
holding a helper archive and SUMS-FN's SHA256SUMS (called with the real
file, its version line first), signed with the key incant.el carries.
BODY sees `dir', an empty install directory, `release', `root', and
`install', which installs and returns the callback's argument."
  (declare (indent 1))
  `(let* ((root (make-temp-file "incant-release" t))
          (release (expand-file-name "release/" root))
          (dir (expand-file-name "emacs.d/" root))
          (incant-release-url (concat "file://" release))
          (incant-helper-version "9.9.9")
          (incant-release-key (incant-test-key (expand-file-name "key" root)))
          (install (lambda ()
                     (let ((result 'pending))
                       (incant--install '("incant-test.tar.gz") dir (lambda (e) (setq result e)))
                       (with-timeout (10 (error "install did not finish"))
                         (while (eq result 'pending) (accept-process-output nil 0.02)))
                       result))))
     (unwind-protect
         (let ((stage (expand-file-name "stage/incant/" root))
               (sums (expand-file-name "SHA256SUMS" release)))
           (make-directory stage t)
           (make-directory release t)
           (with-temp-file (expand-file-name "incant" stage) (insert "#!/bin/sh\n"))
           (call-process "tar" nil nil nil "czf" (expand-file-name "incant-test.tar.gz" release)
                         "-C" (expand-file-name "stage" root) "incant")
           (let ((real (with-temp-buffer
                         (call-process "sh" nil t nil "-c" (format "cd %s && (sha256sum * 2>/dev/null || shasum -a 256 *)"
                                                                   (shell-quote-argument release)))
                         (buffer-string))))
             (with-temp-file sums (insert (funcall ,sums-fn (concat "version v9.9.9\n" real)))))
           (incant-test-sign sums (expand-file-name "key" root))
           ,@body)
       (delete-directory root t))))

(ert-deftest incant-install-unpacks-a-matching-archive ()
  (incant-test-with-release #'identity
    (should (null (funcall install)))
    (should (file-exists-p (expand-file-name "incant/incant" dir)))))

(ert-deftest incant-install-refuses-an-archive-that-does-not-match ()
  (incant-test-with-release (lambda (sums) (replace-regexp-in-string "^[0-9a-f]\\{8\\}" "00000000" sums))
    (should (string-match-p "does not match" (funcall install)))
    (should-not (file-exists-p (expand-file-name "incant" dir)))))

(ert-deftest incant-install-refuses-sums-not-signed-with-incants-key ()
  (incant-test-with-release #'identity
    (incant-test-key (expand-file-name "other" root))
    (incant-test-sign (expand-file-name "SHA256SUMS" release) (expand-file-name "other" root))
    (should (string-match-p "not signed with Incant's key" (funcall install)))
    (should-not (file-exists-p (expand-file-name "incant" dir)))))

(ert-deftest incant-install-refuses-unsigned-sums ()
  (incant-test-with-release #'identity
    (delete-file (expand-file-name "SHA256SUMS.sig" release))
    (should (string-match-p "curl failed" (funcall install)))
    (should-not (file-exists-p (expand-file-name "incant" dir)))))

(ert-deftest incant-install-refuses-sums-of-another-release ()
  "An older signed release served under the pinned tag is refused."
  (incant-test-with-release (lambda (sums) (replace-regexp-in-string "v9.9.9" "v9.9.8" sums))
    (should (string-match-p "SHA256SUMS is for v9.9.8, not version v9.9.9" (funcall install)))
    (should-not (file-exists-p (expand-file-name "incant" dir)))))

(ert-deftest incant-install-reports-a-missing-archive ()
  (incant-test-with-release #'identity
    (delete-file (expand-file-name "incant-test.tar.gz" release))
    (should (string-match-p "curl failed" (funcall install)))))

(ert-deftest incant-install-reports-an-unpack-failure ()
  (incant-test-with-release #'identity
    (with-temp-file (directory-file-name dir) (insert "a file where the directory should be"))
    (should (stringp (funcall install)))))

(ert-deftest incant-install-refuses-unreleased-platforms-before-asking ()
  (let ((system-type 'gnu/linux)
        (system-configuration "aarch64-unknown-linux-gnu"))
    (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) (error "asked"))))
      (should (string-match-p "no helper is released"
                              (cadr (should-error (call-interactively #'incant-install-helper)
                                                  :type 'user-error)))))))

(ert-deftest incant-setup-models-approves-this-emacs-and-shows-progress ()
  (let* ((dir (make-temp-file "incant-setup" t))
         (incant-program (expand-file-name "incant" dir))
         (args (expand-file-name "args" dir))
         (messages nil)
         (result 'pending))
    (unwind-protect
        (progn
          (with-temp-file incant-program
            (insert "#!/bin/sh\necho \"$@\" > " (shell-quote-argument args)
                    "\necho downloading model.tar.bz2: 10 MB of 20 MB\n"))
          (set-file-modes incant-program #o755)
          (cl-letf (((symbol-function 'message)
                     (lambda (fmt &rest a) (push (apply #'format fmt a) messages))))
            (incant-setup-models t (lambda (err) (setq result err)))
            (with-timeout (10 (error "setup did not finish"))
              (while (eq result 'pending) (accept-process-output nil 0.02))))
          (should (null result))
          (should (equal (with-temp-buffer (insert-file-contents args) (string-trim (buffer-string)))
                         (format "setup -allow %s -dictation" (incant--emacs-executable))))
          (should (seq-find (lambda (m) (string-match-p "10 MB of 20 MB" m)) messages)))
      (delete-directory dir t))))

(ert-deftest incant-install-approves-the-executable-incant-sees ()
  "Not a wrapper script that ran Emacs, as Nix's are."
  (skip-unless (eq system-type 'gnu/linux))
  (let* ((dir (make-temp-file "incant-wrapper" t))
         (invocation-directory (file-name-as-directory dir))
         (invocation-name "emacs"))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "emacs" dir) (insert "#!/bin/sh\nexec emacs-real \"$@\"\n"))
          (should (equal (incant--emacs-executable)
                         (file-truename (format "/proc/%d/exe" (emacs-pid))))))
      (delete-directory dir t))))
