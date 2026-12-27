;;; incant-install-test.el --- Installing the helper from a release -*- lexical-binding: t -*-

(require 'ert)
(require 'incant-install)
(require 'lisp-mnt)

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

(ert-deftest incant-install-unpacks-into-a-directory-under-home ()
  "As `user-emacs-directory' names it, ~/.emacs.d/."
  (incant-test-with-release #'identity
    (let ((process-environment (cons (concat "HOME=" root) process-environment))
          (default-directory root)
          (result 'pending))
      (incant--install '("incant-test.tar.gz") "~/emacs.d/" (lambda (e) (setq result e)))
      (with-timeout (10 (error "install did not finish"))
        (while (eq result 'pending) (accept-process-output nil 0.02)))
      (should (null result))
      (should (file-exists-p (expand-file-name "incant/incant" dir))))))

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
      (should (string-match-p "no released helper"
                              (cadr (should-error (call-interactively #'incant-install-helper)
                                                  :type 'user-error)))))))

;; Guix and NixOS: exec of the released incant fails with "Doing vfork".
(ert-deftest incant-install-refuses-a-linux-without-the-release-loader-before-asking ()
  (let ((system-type 'gnu/linux)
        (system-configuration "x86_64-unknown-linux-gnu")
        (incant--release-loader "/nonexistent/ld-linux-x86-64.so.2"))
    (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) (error "asked"))))
      (should (string-match-p "missing.*Build Incant from source"
                              (cadr (should-error (call-interactively #'incant-install-helper)
                                                  :type 'user-error)))))))

(ert-deftest incant-install-calls-back-once-when-the-callback-fails ()
  (incant-test-with-release #'identity
    (let ((calls nil))
      (incant--install '("incant-test.tar.gz") dir
                       (lambda (e) (push e calls) (error "setup failed")))
      (with-timeout (10 (error "install did not finish"))
        (while (null calls) (accept-process-output nil 0.02)))
      (accept-process-output nil 0.2)
      (should (equal calls '(nil))))))

;; The release workflow reads the header, and the models' URL the constant.
(ert-deftest incant-version-is-the-headers ()
  (should (equal incant-version (lm-version (locate-library "incant.el")))))

(defmacro incant-test-with-fake-incant (&rest body)
  "Run BODY with `incant-program' a script that records each run's
arguments, a line each, in the file `args' names, and prints progress."
  (declare (indent 0))
  `(let* ((dir (make-temp-file "incant-setup" t))
          (incant-program (expand-file-name "incant" dir))
          (args (expand-file-name "args" dir))
          (messages nil))
     (unwind-protect
         (progn
           (with-temp-file incant-program
             (insert "#!/bin/sh\necho \"$@\" >> " (shell-quote-argument args)
                     "\necho downloading model.tar.bz2: 10 MB of 20 MB\n"))
           (set-file-modes incant-program #o755)
           (cl-letf (((symbol-function 'message)
                      (lambda (fmt &rest a) (push (apply #'format fmt a) messages))))
             ,@body))
       (delete-directory dir t))))

(defun incant-test-setup (dictation answer)
  "Run `incant-setup-models' with DICTATION, answering ANSWER when asked,
and return its result and the question."
  (let ((result 'pending) question)
    (cl-letf (((symbol-function 'y-or-n-p) (lambda (q) (setq question q) answer)))
      (incant-setup-models dictation (lambda (err) (setq result err)))
      (with-timeout (10 (error "setup did not finish"))
        (while (eq result 'pending) (accept-process-output nil 0.02))))
    (list result question)))

(ert-deftest incant-setup-models-asks-with-each-url-then-adds-and-approves ()
  (incant-test-with-fake-incant
    (pcase-let ((`(,result ,question) (incant-test-setup t t)))
      (should (null result))
      (dolist (file (list (concat incant--command-model ".tar.bz2") (concat incant--dictation-model ".tar.bz2")
                          (concat incant--wake-model ".tar.bz2") "silero_vad.onnx"))
        (should (string-search (concat incant--models-url file) question)))
      (should (equal (with-temp-buffer (insert-file-contents args) (split-string (buffer-string) "\n" t))
                     (list (concat "allow " (incant--emacs-executable))
                           (concat "model add -yes -mirror " incant--models-url " " incant--command-model)
                           (concat "model add -yes -mirror " incant--models-url " " incant--dictation-model)
                           (concat "model add -yes -mirror " incant--models-url " " incant--wake-model))))
      (should (seq-find (lambda (m) (string-match-p "10 MB of 20 MB" m)) messages)))))

(ert-deftest incant-setup-models-goes-on-past-a-download-that-fails ()
  (incant-test-with-fake-incant
    (with-temp-file incant-program
      (insert "#!/bin/sh\necho \"$@\" >> " (shell-quote-argument args)
              "\ncase \"$*\" in *" incant--dictation-model "*) echo cut off; exit 1;; esac\n"))
    (should (string-search (concat incant--dictation-model ": cut off") (car (incant-test-setup t t))))
    (let ((ran (with-temp-buffer (insert-file-contents args) (split-string (buffer-string) "\n" t))))
      (should (member (concat "allow " (incant--emacs-executable)) ran))
      (should (member (concat "model add -yes -mirror " incant--models-url " " incant--wake-model) ran)))))

(ert-deftest incant-setup-models-declined-runs-nothing ()
  (incant-test-with-fake-incant
    (should (car (incant-test-setup nil nil)))
    (should-not (file-exists-p args))))

(ert-deftest incant-a-swapped-model-changes-whether-dictation-can-be-chosen ()
  (let ((incant-dictation-available nil)
        (incant-speech-mode 'command)
        (incant-state 'awake)
        (incant--muted nil) (incant--held nil) (incant--approved nil) (incant--engine-asleep nil)
        (state (lambda (dictation)
                 (incant--notification nil "state" `((asleep . :json-false) (changed . ["capabilities"])
                                                     (capabilities (mode . "ctc") (dictation . ,dictation)))))))
    (cl-letf (((symbol-function 'incant-set-state) #'ignore))
      (funcall state t)
      (incant-set-speech-mode 'dictation)
      (should (eq incant-speech-mode 'dictation))
      (incant-set-speech-mode 'command)
      (funcall state :json-false)
      (should-error (incant-set-speech-mode 'mixed) :type 'user-error))))

(ert-deftest incant-a-missing-model-says-how-to-add-it-from-emacs ()
  (let (messages)
    (cl-letf (((symbol-function 'message)
               (lambda (fmt &rest a) (push (apply #'format fmt a) messages))))
      (incant--notification nil "log" '((level . "error") (code . "model_unavailable")
                                        (message . "the command model m is not installed: run incant model add m"))))
    (should (string-match-p "incant model add m.*M-x incant-setup-models" (car messages)))))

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
