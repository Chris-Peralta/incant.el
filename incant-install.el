;;; incant-install.el --- Download the helper and its models -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; `incant-install-helper' fetches this platform's archive (incant and
;; its libraries) of the Incant release incant.el pins, checks the
;; release's SHA256SUMS is signed with Incant's key and names that
;; release, checks the archive against it and unpacks it into
;; `user-emacs-directory'.  Uses curl, tar, ssh-keygen and sha256sum or
;; shasum, which Linux and macOS have.  Then `incant-setup-models' shows
;; the models' URLs and, once the user agrees, has `incant model add'
;; download them from incant.el's release and approves this Emacs.

;;; Code:

(require 'incant-process)

(defconst incant-version "0.0.4"
  "This incant.el's version, whose release has its models.
The release workflow sets it, with the header's in incant.el.")

(defconst incant-helper-version "0.5.1"
  "The Incant release incant.el installs and is checked against, its tag
without the v.  tools/incant-bin.sh reads it.")

(defconst incant-release-key
  "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIBJkODplLZP/QG/Ot2boIz4v31dPtLmpFQsJhNXD519d"
  "The public key Incant signs its releases with, as ssh-keygen writes it.")

(defconst incant--release-namespace "incant-release"
  "The ssh-keygen namespace, and the signer's name, of a release's signature.")

(defcustom incant-release-url
  (format "https://github.com/Chris-Peralta/incant/releases/download/v%s/" incant-helper-version)
  "Where `incant-install-helper' downloads from, ending in a slash."
  :type 'string
  :group 'incant)

(defconst incant--released-platforms '("linux-x86_64" "darwin-arm64" "darwin-x86_64"))

(defvar incant--release-loader "/lib64/ld-linux-x86-64.so.2"
  "The dynamic loader used by Linux.")

(defconst incant--build-from-source-url
  "https://github.com/Chris-Peralta/incant#building-from-source")

(defun incant--platform ()
  (let ((os (pcase system-type ('gnu/linux "linux") ('darwin "darwin")))
        (arch (car (split-string system-configuration "-"))))
    (let ((platform (format "%s-%s" os (if (equal arch "aarch64") "arm64" arch))))
      (unless (and os (member platform incant--released-platforms))
        (user-error "incant: there is no released helper for %s. Build Incant from source instead: %s"
                    system-configuration incant--build-from-source-url))
      (when (and (equal os "linux") (not (file-exists-p incant--release-loader)))
        (user-error "incant: incant-install-helper can't run here because %s is missing. Build Incant from source instead: %s"
                    incant--release-loader incant--build-from-source-url))
      platform)))

(defun incant--install-call (command then fail &optional input)
  "Run COMMAND, then call THEN with its output, or FAIL with an error string.
INPUT, a file, is COMMAND's standard input."
  (let* ((buf (generate-new-buffer " *incant-install*"))
         (proc (make-process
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
    (when input
      (process-send-string proc (with-temp-buffer
                                  (insert-file-contents-literally input)
                                  (buffer-string)))
      (process-send-eof proc))))

(defun incant--sha256-command (file)
  (if (executable-find "sha256sum")
      (list "sha256sum" file)
    (list "shasum" "-a" "256" file)))

(defun incant--verify-sums (tmp then fail)
  "Call THEN once SHA256SUMS in TMP is signed with `incant-release-key'
and names release `incant-helper-version', else FAIL with why."
  (let ((sums (expand-file-name "SHA256SUMS" tmp))
        (signers (expand-file-name "allowed_signers" tmp)))
    (with-temp-file signers
      (insert incant--release-namespace " " incant-release-key "\n"))
    (incant--install-call
     (list "ssh-keygen" "-Y" "verify" "-f" signers "-I" incant--release-namespace
           "-n" incant--release-namespace "-s" (concat sums ".sig"))
     (lambda (_)
       (let ((first (with-temp-buffer
                      (insert-file-contents sums)
                      (buffer-substring (point-min) (line-end-position)))))
         (if (equal first (concat "version v" incant-helper-version))
             (funcall then)
           (funcall fail (format "SHA256SUMS is for %s, not version v%s"
                                 (string-remove-prefix "version " first) incant-helper-version)))))
     (lambda (err) (funcall fail (format "SHA256SUMS is not signed with Incant's key: %s" err)))
     sums)))

(defun incant--install (archives dir callback)
  "Download ARCHIVES, check them and unpack them into DIR.
CALLBACK gets nil on success or an error string.  Nothing is unpacked
unless SHA256SUMS is signed with Incant's key and names the release
incant.el pins, and every archive matches it."
  (let* ((dir (expand-file-name dir))
         (tmp (make-temp-file "incant-install" t))
         (sums (expand-file-name "SHA256SUMS" tmp))
         ;; Run outside the sentinel, so an error in CALLBACK is not taken for the install's.
         (finish (lambda (err) (delete-directory tmp t) (run-at-time 0 nil callback err)))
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
    (funcall fetch "SHA256SUMS"
             (lambda ()
               (funcall fetch "SHA256SUMS.sig"
                        (lambda () (incant--verify-sums tmp (lambda () (funcall check archives)) finish)))))))

;;;###autoload
(defun incant-install-helper (dictation)
  "Download incant for this platform, then its models.
With DICTATION, also the optional dictation model: 480 MB to download
and 1 GB of memory while listening."
  (interactive (progn (incant--platform)
                      (list (y-or-n-p "Also download the dictation model (480 MB, uses 1 GB of memory)? "))))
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

;; Each incant.el release carries these, packed by tools/package-release.sh.
(defconst incant--models-url
  (format "https://github.com/Chris-Peralta/incant.el/releases/download/v%s/" incant-version))
(defconst incant--command-model "sherpa-onnx-nemo-parakeet_tdt_ctc_110m-en-36000")
(defconst incant--dictation-model "sherpa-onnx-nemo-parakeet-tdt-0.6b-v2-int8")
(defconst incant--wake-model "sherpa-onnx-kws-zipformer-gigaspeech-3.3M-2024-01-01"
  "The model that hears the wake phrase while asleep.")

;;;###autoload
(defun incant-setup-models (&optional dictation callback)
  "Have incant download its models, once agreed to, and approve this Emacs.
With DICTATION, also the dictation model.  Progress shows in the echo
area.  CALLBACK, if given, gets nil once done, or an error string."
  (interactive (list (y-or-n-p "Also download the dictation model (480 MB, uses 1 GB of memory)? ")))
  (unless (file-executable-p incant-program)
    (user-error "incant: incant is not at %s; M-x incant-install-helper downloads it" incant-program))
  (let* ((models `(,incant--command-model ,@(when dictation (list incant--dictation-model))
                                          ,incant--wake-model))
         (urls (append (mapcar (lambda (m)
                                 (concat incant--models-url m ".tar.bz2"))
                               models)
                       (list (concat incant--models-url "silero_vad.onnx")))))
    (if (not (y-or-n-p (format "incant model add downloads what it lacks of:\n  %s\nDownload? "
                               (string-join urls "\n  "))))
        (progn (message "incant: nothing downloaded")
               (when callback (funcall callback "declined")))
      (incant--setup-run
       ;; Approved first, so a failed optional download leaves Emacs usable.
       (cons (list "allow" (incant--emacs-executable))
             (mapcar (lambda (m) (list "model" "add" "-yes" "-mirror" incant--models-url m)) models))
       (lambda (err)
         (if err
             (message "incant: setup did not finish: %s" err)
           (message "incant: Incant is set up; M-x incant-on to start"))
         (when callback (funcall callback err)))))))

(defun incant--setup-run (commands callback &optional errors)
  "Run incant with each of COMMANDS, a list of argument lists, in turn,
showing each line it prints, and going on past one that fails.
CALLBACK gets nil once all succeed, or the failing ones' output.
ERRORS are the failures so far."
  (if (null commands)
      (funcall callback (and errors (string-join (nreverse errors) "\n")))
    (let ((buf (generate-new-buffer " *incant-setup*")))
      (make-process
       :name "incant-setup" :buffer buf :noquery t :connection-type 'pipe
       :command (cons incant-program (car commands))
       :filter (lambda (proc chunk)
                 (incant--lines proc chunk
                                 (lambda (line)
                                   (with-current-buffer buf (insert line "\n"))
                                   (message "incant: %s" line))))
       :sentinel (lambda (proc _)
                   (unless (process-live-p proc)
                     (let ((ok (eql (process-exit-status proc) 0))
                           (out (with-current-buffer buf (string-trim (buffer-string)))))
                       (kill-buffer buf)
                       (unless ok
                         (push (format "incant %s: %s" (string-join (car commands) " ") out) errors))
                       (incant--setup-run (cdr commands) callback errors))))))))

(provide 'incant-install)
;;; incant-install.el ends here
