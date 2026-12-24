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

(defun incant-test-say (text &optional keys)
  "Run TEXT through `incant-execute' from a timer, as a process filter
would, then let the command loop run what it queued, then KEYS."
  (let ((done nil))
    (run-at-time 0 nil (lambda () (unwind-protect (incant-execute text) (setq done t))))
    (while (not done) (accept-process-output nil 0.01))
    (execute-kbd-macro (vconcat keys [incant-test-end]))))

(setq incant-command-set 'incant-fixture)
(incant-command-set--start)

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

(ert-deftest incant-repeat-after-a-chain-says-its-last-command-again ()
  (incant-test-in-buffer
    (incant-test-say "say hello then plant pear" (kbd "C-x z"))
    (should (equal (buffer-string) "hellopearpear"))))

(ert-deftest incant-a-slot-function-that-fails-leaves-commands-heard ()
  (incant-test-in-buffer
    (let ((incant--slot-providers (list (cons "broken" (lambda () (error "Broke"))))))
      (incant-test-say "plant apple")
      (should (equal (buffer-string) "apple")))))

(ert-deftest incant-the-drop-phrase-is-ignored-and-runs-nothing ()
  (incant-test-in-buffer
    (let ((results nil))
      (incant-test-with-run (lambda (&rest _) (error "Ran"))
        (let ((incant-command-functions (list (lambda (text result) (push (list text result) results)))))
          (incant-execute "cancel cancel"
                          [((words . "cancel cancel") (command (id . "drop") (parts . []) (values)))])
          (execute-kbd-macro [incant-test-end])))
      (should (equal results '(("cancel cancel" ignored)))))))

(ert-deftest incant-describe-key-reads-a-queued-voice-event ()
  (incant-test-in-buffer
    (let ((unread-command-events nil))
      (incant--say-later "plant apple")
      (let ((event (car unread-command-events)))
        (should (equal (posn-point (event-start event)) (point)))
        (save-window-excursion
          (describe-key (vector event))
          (with-current-buffer (help-buffer)
            (should (string-search "incant-say" (buffer-string)))))))))

(defmacro incant-test-with-run (run &rest body)
  "Run BODY with RUN as the command set's `:run'."
  (declare (indent 1))
  `(let ((incant-command-set--running (plist-put (copy-sequence incant-command-set--running) :run ,run)))
     ,@body))

(ert-deftest incant-a-chain-waits-for-each-command-to-call-back ()
  (incant-test-in-buffer
    (let ((waiting nil))
      (incant-test-with-run (lambda (command done) (push (cons command done) waiting) nil)
        (incant-test-say "say hello then plant pear")
        (should (equal (mapcar (lambda (w) (plist-get (car w) :command)) waiting) '("say hello")))
        (funcall (cdr (pop waiting)) nil)
        (execute-kbd-macro [incant-test-end])
        (should (equal (mapcar (lambda (w) (plist-get (car w) :command)) waiting) '("plant")))))))

(ert-deftest incant-a-chain-ends-when-its-command-set-stopped-before-it-called-back ()
  (incant-test-in-buffer
    (let ((waiting nil))
      (incant-test-with-run (lambda (command done) (push (cons command done) waiting) nil)
        (incant-test-say "say hello then plant pear"))
      (funcall (cdr (pop waiting)) nil)
      (execute-kbd-macro [incant-test-end])
      (should (equal (buffer-string) "")))))

(ert-deftest incant-a-chain-stops-at-a-command-that-calls-back-refused ()
  (incant-test-in-buffer
    (let ((waiting nil) (messages nil))
      (incant-test-with-run (lambda (command done) (push (cons command done) waiting) nil)
        (incant-test-say "say hello then plant pear")
        (cl-letf (((symbol-function 'message) (lambda (fmt &rest args) (push (apply #'format fmt args) messages))))
          (funcall (cdr (pop waiting)) '(user-error "Not now")))
        (execute-kbd-macro [incant-test-end])
        (should-not waiting)
        (should (member "incant: Not now (command 1 of 2; 1 dropped)" messages))))))

(ert-deftest incant-a-command-that-calls-back-any-error-is-reported-refused ()
  (incant-test-in-buffer
    (let ((reports nil) (messages nil))
      (incant-test-with-run (lambda (_command done) (funcall done '(error "Boom")) nil)
        (let ((incant-command-functions (list (lambda (text result) (push (list text result) reports)))))
          (cl-letf (((symbol-function 'message) (lambda (fmt &rest args) (push (apply #'format fmt args) messages))))
            (incant-test-say "plant apple"))))
      (should (equal reports '(("plant apple" failed))))
      (should (member "incant: Boom" messages)))))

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

(define-minor-mode incant-test-ripe-mode "For tests." :global t)

(defmacro incant-test-with-ripe-basket (&rest body)
  "Run BODY with a user's basket that takes a rule with a mode, on."
  (declare (indent 0))
  `(unwind-protect
       (progn
         (phony-defun incant-test-ripe "sprocket" :interactive nil :mode incant-test-ripe-mode "ripe")
         (incant-test-ripe-mode 1)
         (incant-test-with-basket
             (phony-defun incant-test-basket ("plum" (ripe incant-test-ripe)) :provides incant-fixture-basket
               :interactive nil ripe)
           ,@body))
     (incant-test-ripe-mode -1)
     (phony-remove-rule 'incant-test-ripe)))

(ert-deftest incant-a-providers-rule-with-a-mode-is-heard-in-every-vocabulary ()
  (incant-test-with-ripe-basket
    (dolist (case '(("pick plum sprocket" awake) ("quote plum sprocket" lispwords) ("quote plum sprocket" lisp)))
      (should (apply #'incant-parse case))
      (incant-test-ripe-mode -1)
      (should-not (apply #'incant-parse case))
      (incant-test-ripe-mode 1))))

(ert-deftest incant-a-provider-may-use-a-rule-named-with-capitals ()
  (unwind-protect
      (progn
        (phony-defun incant-test-Ripe "sprocket" :interactive nil :mode incant-test-ripe-mode "ripe")
        (incant-test-ripe-mode 1)
        (incant-test-with-basket
            (phony-defun incant-test-basket ("plum" (ripe incant-test-Ripe)) :provides incant-fixture-basket
              :interactive nil ripe)
          (should (incant-parse "pick plum sprocket" 'awake))))
    (incant-test-ripe-mode -1)
    (phony-remove-rule 'incant-test-Ripe)))

(ert-deftest incant-the-users-names-may-hold-any-character ()
  "Also those that mean something in a template."
  (let ((ripe (intern "incant-test:ripe+<a>[b] %3a")) (tree 'incant-test:tree))
    (unwind-protect
        (progn
          (eval `(phony-defun ,ripe "sprocket" :interactive nil :mode incant-test-ripe-mode "ripe") t)
          (eval `(phony-define-dictionary ,tree '(("oak" . "Oak"))) t)
          (eval `(phony-defun incant-test-wiggle ("wiggle" (tree ,tree) (? (ripe ,ripe))) (insert tree (or ripe ""))) t)
          (incant-grammar-sync-user (incant-compat-grammar))
          (should (incant-parse "plant apple" 'awake))
          (should-not (incant-parse "wiggle oak sprocket" 'awake))
          (incant-test-ripe-mode 1)
          (incant-test-in-buffer
            (incant-test-say "wiggle oak sprocket")
            (should (equal (buffer-string) "Oakripe"))))
      (incant-test-ripe-mode -1)
      (mapc #'phony-remove-rule (list 'incant-test-wiggle ripe tree))
      (incant-grammar-sync-user (incant-compat-grammar)))))

(ert-deftest incant-overlaps-are-found-beside-a-provider-whose-rule-has-a-mode ()
  :tags '(incant)
  (incant-test-with-ripe-basket
    (phony-defun incant-test-plant ("plant" "apple") :interactive t (insert "mine"))
    (unwind-protect
        (let ((got 'waiting)
              (deadline (+ (float-time) 30)))
          (incant-grammar-sync-user (incant-compat-grammar))
          (incant-parse-user-overlaps (incant-grammar-user-rules (incant-compat-grammar))
                                      (lambda (overlaps) (setq got overlaps)))
          (while (and (eq got 'waiting) (< (float-time) deadline))
            (accept-process-output nil 0.05))
          (should (equal got '((incant-test-plant "plant apple" "plant")))))
      (phony-remove-rule 'incant-test-plant))))

(ert-deftest incant-a-users-rule-that-is-only-dictation-is-said-alone ()
  "As dictation is, also when the words come from a rule with a mode."
  (phony-defun incant-test-prose ((text phony--builtin-phrase)) :interactive nil :mode incant-test-ripe-mode text)
  (phony-defun incant-test-outer ((text incant-test-prose)) :interactive nil :mode incant-test-ripe-mode text)
  (phony-defun incant-test-type ((text (+ incant-test-outer))) :interactive t (insert (car text)))
  (unwind-protect
      (progn
        (incant-test-ripe-mode 1)
        (incant-grammar-sync-user (incant-compat-grammar))
        (dolist (text '("hello there over plant apple" "plant apple then hello there"))
          (should (equal (mapcar #'car (incant-parse-chain text 'awake)) (list text)))))
    (incant-test-ripe-mode -1)
    (mapc #'phony-remove-rule '(incant-test-type incant-test-outer incant-test-prose))
    (incant-grammar-sync-user (incant-compat-grammar))))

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

(ert-deftest incant-a-users-dictionary-entry-is-said-as-incant-hears-it ()
  "An entry with characters Incant never writes is said as the words it
writes, and gives its value."
  (phony-define-dictionary incant-test-terms '(("pseudo-device" . "pseudo-device") ("Kripke frame" . "K")))
  (unwind-protect
      (progn
        (phony-defun incant-test-define ("define" (term incant-test-terms)) :interactive t (insert term))
        (incant-grammar-sync-user (incant-compat-grammar))
        (incant-test-in-buffer
          (incant-test-say "define pseudo device")
          (incant-test-say "define kripke frame")
          (should (equal (buffer-string) "pseudo-deviceK"))))
    (phony-remove-rule 'incant-test-define)
    (phony-remove-rule 'incant-test-terms)
    (incant-grammar-sync-user (incant-compat-grammar))))

(ert-deftest incant-a-users-dictionary-entries-said-alike-are-warned-of ()
  "Of two entries said alike, the first is heard, and the second is warned
of.  A key written twice is not."
  (phony-define-dictionary incant-test-terms '(("pseudo-device" . "hyphen") ("pseudo device" . "space")
                                               ("Kripke frame" . "K") ("Kripke frame" . "K")))
  (unwind-protect
      (progn
        (phony-defun incant-test-define ("define" (term incant-test-terms)) :interactive t (insert term))
        (incant-grammar-sync-user (incant-compat-grammar))
        (should (member "`incant-test-terms': \"pseudo-device\" and \"pseudo device\" are both said \"pseudo device\"; saying it gives the value of \"pseudo-device\""
                        (incant-parse-user-warnings (incant-compat-grammar))))
        (should-not (seq-some (lambda (w) (string-search "Kripke" w))
                              (incant-parse-user-warnings (incant-compat-grammar))))
        (incant-test-in-buffer
          (incant-test-say "define pseudo device")
          (should (equal (buffer-string) "hyphen"))))
    (phony-remove-rule 'incant-test-define)
    (phony-remove-rule 'incant-test-terms)
    (incant-grammar-sync-user (incant-compat-grammar))))

(ert-deftest incant-a-users-rule-with-a-word-incant-never-writes-is-left-out-alone ()
  "A rule with a word Incant never writes is left out, saying what to
write, and the command set's commands are still heard."
  (phony-defun incant-test-mail ("open" "e-mail") :interactive t (insert "mail"))
  (unwind-protect
      (progn
        (incant-grammar-sync-user (incant-compat-grammar))
        (should (member "incant.el leaves out `incant-test-mail': \"e-mail\" is never heard, as Incant writes words of letters, digits and apostrophes: write \"e mail\""
                        (incant-parse-user-warnings (incant-compat-grammar))))
        (should-not (incant-parse "open e mail" 'awake))
        (should (incant-parse "pick apple" 'awake)))
    (phony-remove-rule 'incant-test-mail)
    (incant-grammar-sync-user (incant-compat-grammar))))

(ert-deftest incant-a-spoken-form-is-said-as-incant-writes-it ()
  (let ((pick (incant-parse "pick apple" 'awake)))
    (unwind-protect
        (progn
          (setopt incant-spoken-forms '(("pick" . "Go-Pick")))
          (should (equal (incant-parse "go pick apple" 'awake) pick))
          (should-not (incant-parse "pick apple" 'awake)))
      (setopt incant-spoken-forms nil))))

(ert-deftest incant-a-users-dictionary-entry-with-no-words-is-never-heard ()
  (phony-define-dictionary incant-test-terms '(("++" . "inc") ("pseudo-device" . "pd")))
  (unwind-protect
      (progn
        (phony-defun incant-test-define ("define" (term incant-test-terms)) :interactive t (insert term))
        (incant-grammar-sync-user (incant-compat-grammar))
        (should (member "`incant-test-terms': \"++\" is never heard: it has no letters or digits"
                        (incant-parse-user-warnings (incant-compat-grammar))))
        (should-not (incant-parse "define" 'awake))
        (incant-test-in-buffer
          (incant-test-say "define pseudo device")
          (should (equal (buffer-string) "pd"))))
    (phony-remove-rule 'incant-test-define)
    (phony-remove-rule 'incant-test-terms)
    (incant-grammar-sync-user (incant-compat-grammar))))

(ert-deftest incant-a-users-command-runs-after-a-users-dictionary-is-removed ()
  "Removing a dictionary a user's rule says, before incant.el syncs again,
leaves the user's other commands running."
  (phony-define-dictionary incant-test-terms '(("pseudo-device" . "pd")))
  (phony-defun incant-test-define ("define" (term incant-test-terms)) :interactive t (insert term))
  (phony-defun incant-test-greet ("greet") :interactive t (insert "hi"))
  (unwind-protect
      (progn
        (incant-grammar-sync-user (incant-compat-grammar))
        (phony-remove-rule 'incant-test-terms)
        (incant-grammar-sync-user (incant-compat-grammar) t)
        (incant-test-in-buffer
          (incant-test-say "greet")
          (should (equal (buffer-string) "hi"))))
    (phony-remove-rule 'incant-test-greet)
    (phony-remove-rule 'incant-test-define)
    (ignore-errors (phony-remove-rule 'incant-test-terms))
    (incant-grammar-sync-user (incant-compat-grammar))))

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
                      ;; As the command loop would after it.
                      (undo-boundary)
                      (undo)
                      (prin1 (buffer-string))
                      (incant-mode -1)
                      (prin1 (list incant-mode phony-recognition-engine))))))
    (should (string-suffix-p "(t incant \"hello\")\"\"(nil nil)" (string-trim out)))))

(defmacro incant-test-with-hum (body &rest forms)
  "Run FORMS in a buffer with the user's rule \"hum\", which does BODY."
  (declare (indent 1))
  `(unwind-protect
       (progn
         (phony-defun incant-test-hum "hum" :interactive t ,body)
         (incant-grammar-sync-user (incant-compat-grammar))
         (incant-test-in-buffer ,@forms))
     (phony-remove-rule 'incant-test-hum)
     (incant-grammar-sync-user (incant-compat-grammar))))

(ert-deftest incant-a-users-rule-goes-through-phony-evaluate-as-event ()
  (incant-test-with-hum (insert "hum")
    (let* ((heard nil)
           (hear (lambda (words) (push words heard))))
      (advice-add 'phony-evaluate-as-event :before hear)
      (unwind-protect (incant-test-say "hum")
        (advice-remove 'phony-evaluate-as-event hear))
      (should (equal heard '("hum")))
      (should (equal (buffer-string) "hum")))))

(ert-deftest incant-a-users-evaluation-function-runs-their-rules-in-chain-order ()
  (incant-test-with-hum (insert "hum")
    (let ((phony-ast-evaluation-function (lambda (ast) (insert "<") (phony-generate-event ast))))
      (incant-test-say "hum then plant pear")
      (should (equal (buffer-string) "<humpear")))))

(ert-deftest incant-a-users-evaluation-function-may-queue-a-command-twice ()
  (incant-test-with-hum (insert "hum")
    (let ((phony-ast-evaluation-function (lambda (ast) (phony-generate-event ast) (phony-generate-event ast))))
      (incant-test-say "hum then plant pear")
      (should (equal (buffer-string) "humhumpear")))))

(ert-deftest incant-a-command-a-users-evaluation-function-copies-still-stops-its-chain ()
  (incant-test-with-hum (error "Flat")
    (let* ((phony-ast-evaluation-function (lambda (ast) (phony-generate-event (copy-tree ast))))
           (results nil)
           (incant-command-functions (list (lambda (text result) (push (list text result) results)))))
      (incant-test-say "hum then plant pear")
      (should (equal results '(("hum" failed))))
      (should (equal (buffer-string) "")))))

(ert-deftest incant-a-hook-may-have-phony-evaluate-the-words-first ()
  (incant-test-with-hum (insert "hum")
    (let ((hook (lambda (words) (phony-evaluate words) (insert "|"))))
      (advice-add 'phony-evaluate-as-event :before hook)
      (unwind-protect (incant-test-say "hum then plant pear")
        (advice-remove 'phony-evaluate-as-event hook))
      (should (equal (buffer-string) "hum|humpear")))))

(ert-deftest incant-a-users-evaluation-function-gets-what-phonys-own-parse-gives ()
  "Also one it keeps, and evaluates once phony's own grammar is back."
  (incant-test-with-hum (insert "hum")
    (let* ((phony--exported-grammar (incant-compat-grammar))
           (given nil)
           (phony-ast-evaluation-function (lambda (ast) (push ast given))))
      (phony-evaluate-as-event "hum")
      (incant-test-say "hum")
      (should (= (length given) 2))
      (should (equal (car given) (cadr given)))
      (should (equal (buffer-string) ""))
      (incant-compat-evaluate-ast (car given))
      (should (equal (buffer-string) "hum")))))

(ert-deftest incant-a-command-runs-in-the-buffer-a-users-evaluation-function-shows ()
  (incant-test-with-hum (insert "hum")
    (let* ((first (current-buffer))
           (shown (generate-new-buffer "shown"))
           (phony-ast-evaluation-function (lambda (ast) (switch-to-buffer shown) (phony-generate-event ast))))
      (unwind-protect
          (progn
            (incant-test-say "hum")
            (should (equal (with-current-buffer shown (buffer-string)) "hum"))
            (should (equal (with-current-buffer first (buffer-string)) "")))
        (kill-buffer shown)))))

(ert-deftest incant-a-users-rule-that-fails-drops-the-rest-of-its-chain ()
  (incant-test-with-hum (error "Flat")
    (let* ((results nil)
           (incant-command-functions (list (lambda (text result) (push (list text result) results)))))
      (incant-test-say "hum then plant pear")
      (should (equal results '(("hum" failed))))
      (should (equal (buffer-string) "")))))

(ert-deftest incant-a-users-rule-may-select-another-window ()
  (incant-test-with-hum (other-window 1)
    (let ((other (split-window)))
      (incant-test-say "hum")
      (should (eq (selected-window) other)))))

(ert-deftest incant-the-users-evaluation-function-is-kept-while-the-mode-is-on ()
  :tags '(incant)
  (let ((out (incant-test-batch
              `(progn (require 'incant)
                      (setq incant-parse-program ,incant-parse-program
                            phony-ast-evaluation-function
                            (lambda (ast) (insert "<") (phony-generate-event ast)))
                      (phony-defun incant-test-hello "hello there" :interactive t (insert "hello"))
                      (incant-mode 1)
                      (switch-to-buffer (generate-new-buffer "said"))
                      (incant-run-command "hello there")
                      (prin1 (buffer-string))))))
    (should (string-suffix-p "\"<hello\"" (string-trim out)))))

(ert-deftest incant-a-missing-command-set-warns-and-leaves-the-users-rules ()
  (let ((out (incant-test-batch
              '(progn (require 'incant)
                      (setq incant-command-set 'incant-no-such-set)
                      (advice-add 'incant-on :override #'ignore)
                      (cl-letf (((symbol-function 'display-warning)
                                 (lambda (_type msg &rest _) (princ msg) (terpri))))
                        (incant-mode 1))
                      (prin1 (list incant-mode phony-recognition-engine))))))
    (should (string-search "no command set" out))
    (should (string-suffix-p "(t incant)" (string-trim out)))))

(ert-deftest incant-a-command-set-switched-off-leaves-only-the-users-rules ()
  (let ((heard (lambda (&rest before)
                 (incant-test-batch
                  `(progn (require 'incant)
                          (advice-add 'incant-on :override #'ignore)
                          (phony-defun incant-test-hello "hello there" :interactive t (insert "hello"))
                          ,@before
                          (setopt incant-command-set nil)
                          (prin1 (incant-grammar-protocol-vocabulary 'awake)))))))
    (should (equal (funcall heard '(setopt incant-command-set 'incant-fixture) '(incant-mode 1))
                   (funcall heard '(incant-mode 1))))))

(ert-deftest incant-a-rule-a-command-set-defines-once-started-is-heard-with-another-engine ()
  (let ((out (incant-test-batch
              '(progn (require 'incant)
                      (require 'incant-fixture)
                      (advice-add 'incant-on :override #'ignore)
                      (let* ((vocabulary (plist-get incant-fixture-command-set :vocabulary))
                             (rules (plist-get vocabulary :rules)))
                        (setq incant-fixture-command-set
                              (plist-put incant-fixture-command-set :vocabulary
                                         (lambda () (plist-put (copy-sequence vocabulary) :rules rules))))
                        (setopt incant-phony-engine nil incant-command-set 'incant-fixture)
                        (incant-mode 1)
                        (setq rules (append rules '((incant-fixture-awake/greet))))
                        (incant-fixture--template awake greet (said incant-fixture-literal/say-hello) (fruit incant-fixture-fruit))
                        (prin1 (mapcar (lambda (template) (alist-get 'id template))
                                       (alist-get 'templates (incant-grammar-protocol-vocabulary 'awake)))))))))
    (should (string-search "\"{say hello} <fruit>\"" out))))

(ert-deftest incant-a-command-set-that-fails-to-stop-still-turns-the-mode-off ()
  (let ((out (incant-test-batch
              '(progn (require 'incant)
                      (require 'incant-fixture)
                      (advice-add 'incant-on :override #'ignore)
                      (setq incant-fixture-command-set
                            (plist-put incant-fixture-command-set :stop (lambda () (error "Stop broke"))))
                      (setopt incant-command-set 'incant-fixture)
                      (incant-mode 1)
                      (cl-letf (((symbol-function 'display-warning)
                                 (lambda (_type msg &rest _) (princ msg) (terpri))))
                        (incant-mode -1))
                      (prin1 (list incant-mode incant-loop--events-mode
                                   (and (memq 'incant--after-command post-command-hook) t)))))))
    (should (string-search "Stop broke" out))
    (should (string-suffix-p "(nil nil nil)" (string-trim out)))))

(ert-deftest incant-a-command-set-with-no-run-warns ()
  (let ((out (incant-test-batch
              '(progn (require 'incant)
                      (require 'incant-fixture)
                      (advice-add 'incant-on :override #'ignore)
                      (setq incant-fixture-command-set (map-delete incant-fixture-command-set :run))
                      (setopt incant-command-set 'incant-fixture)
                      (cl-letf (((symbol-function 'display-warning)
                                 (lambda (_type msg &rest _) (princ msg) (terpri))))
                        (incant-mode 1))))))
    (should (string-search "has no :run" out))))

(ert-deftest incant-every-file-loads-on-its-own ()
  (dolist (file (directory-files (file-name-directory (locate-library "incant")) nil "\\`[a-z].*\\.el\\'"))
    (let ((status (apply #'call-process (expand-file-name invocation-name invocation-directory) nil nil nil
                         "-Q" "-batch" (append (mapcan (lambda (dir) (list "-L" dir)) load-path)
                                               (list "-l" (file-name-sans-extension file))))))
      (should (equal (cons file status) (cons file 0))))))

(provide 'incant-mode-test)
;;; incant-mode-test.el ends here
