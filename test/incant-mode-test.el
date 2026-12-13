;;; incant-mode-test.el --- incant.el with no command set but a fixture -*- lexical-binding: t -*-

;; Runs with no command set's files, and none of hatty, cursorfree and
;; multiple-cursors, on the load path.

(require 'ert)
(require 'incant)
(require 'incant-fixture)

;; Typed words are parsed as Incant parsed them (incant-ert.el).
(require 'incant-ert)
(incant-ert-use (expand-file-name "parses.eld" (file-name-directory (or load-file-name buffer-file-name))))

(defun incant-test-end () "End `incant-test-say'." (interactive))
(define-key global-map [incant-test-end] #'incant-test-end)

(defun incant-test-say (text)
  "Run TEXT through `incant-execute' from a timer, as a process filter
would, then let the command loop run what it queued."
  (let ((done nil))
    (run-at-time 0 nil (lambda () (unwind-protect (incant-execute text) (setq done t))))
    (while (not done) (accept-process-output nil 0.01))
    (execute-kbd-macro [incant-test-end])))

(defmacro incant-test-in-buffer (&rest body)
  "Run BODY in a selected empty buffer, incant.el awake."
  (declare (indent 0))
  `(with-temp-buffer
     (save-window-excursion
       (switch-to-buffer (current-buffer))
       (let ((incant-state 'awake))
         (incant-loop--events-mode 1)
         (unwind-protect (progn ,@body)
           (incant-loop--events-mode -1))))))

(ert-deftest incant-a-command-sets-commands-run-with-their-fields ()
  (incant-test-in-buffer
    (incant-test-say "plant apple")
    (should (equal (buffer-string) "apple"))))

(ert-deftest incant-a-chain-runs-each-command-in-turn ()
  (incant-test-in-buffer
    (incant-test-say "say hello then plant pear")
    (should (equal (buffer-string) "hellopear"))))

(defmacro incant-test-with-basket (provider &rest body)
  "Run BODY with PROVIDER, a user's `phony-defun' of the fixture's
basket, defined and said."
  (declare (indent 1))
  `(unwind-protect
       (progn ,provider
              (incant-grammar-sync-user (incant-compat-grammar))
              ,@body)
     (phony-remove-rule ',(cadr provider))
     (incant-grammar-sync-user (incant-compat-grammar))))

(ert-deftest incant-a-users-provider-replaces-a-command-sets-interface ()
  (incant-test-in-buffer
    (incant-test-with-basket
        (phony-defun incant-test-basket ("plum" "please") :provides incant-fixture-basket :interactive nil
          "plum")
      (incant-test-say "pick plum please")
      (should (equal (buffer-string) "plum"))
      (should-not (incant-parse "pick apple" 'awake)))
    (incant-test-say "pick apple")
    (should (equal (buffer-string) "plumapple"))))

(ert-deftest incant-a-users-provider-may-add-to-the-command-sets ()
  (incant-test-in-buffer
    (incant-test-with-basket
        (phony-defun incant-test-basket ((| (plum "plum") (given incant-fixture-basket/default)))
          :provides incant-fixture-basket :interactive nil
          (if plum "plum" given))
      (incant-test-say "pick plum")
      (incant-test-say "pick apple")
      (should (equal (buffer-string) "plumapple")))))

(ert-deftest incant-a-phrase-heard-through-a-replaced-provider-is-refused ()
  "Words Incant heard through a provider that has since been replaced
refuse their command, rather than being read as the command set's."
  (let ((heard (incant-test-with-basket
                   (phony-defun incant-test-basket ("plum" "please") :provides incant-fixture-basket :interactive nil
                     "plum")
                 (incant-parse-said "pick plum please" 'awake))))
    (should heard)
    (incant-test-with-basket
        (phony-defun incant-test-other-basket ("fig" "please") :provides incant-fixture-basket :interactive nil
          "fig")
      (should (plist-get (cdr (car (incant-parse-commands heard))) :refused)))))

(ert-deftest incant-a-users-provider-that-fails-refuses-its-command-alone ()
  (incant-test-with-basket
      (phony-defun incant-test-basket ("plum" (| (fine "please") (broken "now"))) :provides incant-fixture-basket
        :interactive nil (ignore fine) (if broken (error "No plums now") "plum"))
    (let ((chain (incant-parse-chain "pick plum now then plant pear" 'awake)))
      (should (plist-get (cdar chain) :refused))
      (should (equal (plist-get (cdadr chain) :command) "plant")))))

(ert-deftest incant-a-users-provider-the-command-set-refuses-is-left-out ()
  (incant-test-with-basket
      (phony-defun incant-test-basket ("plum" "please") :provides incant-fixture-basket :interactive nil 42)
    (should (seq-some (lambda (w) (string-search "incant.el leaves out `incant-test-basket'" w))
                      (incant-parse-user-warnings (incant-compat-grammar))))
    (should (incant-parse "pick apple" 'awake))
    (should-not (incant-parse "pick plum please" 'awake))))

(ert-deftest incant-a-users-rule-on-a-refused-provider-is-left-out ()
  "A user's rule that takes an interface whose provider incant.el refuses is
left out with a warning, as phony would give it that provider."
  (incant-test-with-basket
      (phony-defun incant-test-basket ("plum" "please") :provides incant-fixture-basket :interactive nil 42)
    (phony-defun incant-test-grab ("grab" incant-fixture-basket) :interactive t
      (ignore incant-fixture-basket) (insert "grabbed"))
    (unwind-protect
        (progn
          (incant-grammar-sync-user (incant-compat-grammar))
          (should (seq-some (lambda (w) (string-search "`incant-test-grab'" w))
                            (incant-parse-user-warnings (incant-compat-grammar))))
          (should-not (incant-parse "grab apple" 'awake))
          (should (incant-parse "pick apple" 'awake)))
      (phony-remove-rule 'incant-test-grab))))

(ert-deftest incant-a-provider-refused-for-an-empty-dictionary-is-said-once-it-fills ()
  (phony-define-dictionary incant-test-places nil)
  (incant-test-in-buffer
    (incant-test-with-basket
        (phony-defun incant-test-basket ("plum" (place incant-test-places)) :provides incant-fixture-basket
          :interactive nil place)
      (should-not (incant-parse "pick plum home" 'awake))
      (phony-dictionary-put "home" 'incant-test-places "home")
      (incant-grammar-sync-user-dictionaries (incant-compat-grammar))
      (incant-test-say "pick plum home")
      (should (equal (buffer-string) "home")))))

(ert-deftest incant-a-provider-that-refers-to-its-interface-is-left-out ()
  "Without a command set's check too, a provider that refers to its own
interface is left out, and the command set's grammar is still heard."
  (let ((incant-provider-checks nil))
    (incant-test-with-basket
        (phony-defun incant-test-basket ("grab" (| (whole "whole") (inner incant-fixture-basket)))
          :provides incant-fixture-basket :interactive nil
          (if whole "whole" inner))
      (should (seq-some (lambda (w) (string-search "incant.el leaves out `incant-test-basket': `incant-test-basket' refers to `incant-fixture-basket' itself" w))
                        (incant-parse-user-warnings (incant-compat-grammar))))
      (should (incant-parse "pick apple" 'awake))
      (should-not (incant-parse "pick grab whole" 'awake)))))

(ert-deftest incant-a-users-rule-on-a-command-sets-words-is-warned-of ()
  "Once `incant lint' has found it, a sync warns of a user's rule taking a
command's words, and not of one with words of its own."
  :tags '(incant)
  (let ((warnings nil)
        (deadline (+ (float-time) 30))
        (taken "`incant-test-plant' takes the words of the command set's `plant', \"plant apple\", and runs instead of it"))
    (cl-letf (((symbol-function 'display-warning)
               (lambda (type message &rest _) (when (eq type 'incant) (push message warnings)))))
      (unwind-protect
          (progn
            (phony-defun incant-test-plant ("plant" (| "apple" "kiwi")) :interactive t (insert "mine"))
            (phony-defun incant-test-own "frobnicate wildly" :interactive t (insert "own"))
            (incant-grammar-sync-user (incant-compat-grammar) t)
            (while (and (not (member taken warnings)) (< (float-time) deadline))
              (accept-process-output nil 0.05))
            (should (member taken warnings))
            (should-not (seq-some (lambda (w) (string-search "incant-test-own" w)) warnings)))
        (phony-remove-rule 'incant-test-plant)
        (phony-remove-rule 'incant-test-own)
        (incant-grammar-sync-user (incant-compat-grammar))))))

(defun incant-test-batch (form)
  "What a batch Emacs with this load path prints for FORM."
  (with-output-to-string
    (apply #'call-process (expand-file-name invocation-name invocation-directory) nil standard-output nil
           "-Q" "-batch" (append (mapcan (lambda (dir) (list "-L" dir)) load-path)
                                 (list "--eval" (prin1-to-string form))))))

(ert-deftest incant-a-users-rule-is-heard-runs-and-is-undone-with-no-command-set ()
  :tags '(incant)
  (let ((out (incant-test-batch
              `(progn (require 'incant)
                      (setq incant-parse-program ,incant-parse-program)
                      (phony-defun incant-test-hello "hello there" :interactive t (insert "hello"))
                      (incant-mode 1)
                      (switch-to-buffer (generate-new-buffer "said"))
                      (buffer-enable-undo)
                      (incant-run-command "hello there")
                      (prin1 (list incant-mode phony-recognition-engine (buffer-string)))
                      (incant-undo)
                      (prin1 (buffer-string))
                      (incant-mode -1)
                      (prin1 (list incant-mode phony-recognition-engine))))))
    (should (string-suffix-p "(t incant \"hello\")\"\"(nil nil)" (string-trim out)))))

(ert-deftest incant-every-file-loads-on-its-own ()
  (dolist (file (directory-files (file-name-directory (locate-library "incant")) nil "\\`[a-z].*\\.el\\'"))
    (let ((status (apply #'call-process (expand-file-name invocation-name invocation-directory) nil nil nil
                         "-Q" "-batch" (append (mapcan (lambda (dir) (list "-L" dir)) load-path)
                                               (list "-l" (file-name-sans-extension file))))))
      (should (equal (cons file status) (cons file 0))))))

(provide 'incant-mode-test)
;;; incant-mode-test.el ends here
