;;; incant-process-test.el --- Bridge tests against a fake helper -*- lexical-binding: t -*-

(require 'incant-mode-test)

(defvar read-passwd-mode)

(defconst incant-test--fake
  (expand-file-name "fake-voiced.py" (file-name-directory (or load-file-name buffer-file-name))))

;; The fake helper is no Incant.app, which macOS's daemon must be.
(setq incant-transport 'stdio)

(defun incant-test--phrase (text)
  "A phrase request for TEXT, whose commands incant.el parses itself."
  `((phrase . ((text . ,text) (commands . [])))))

(defun incant-test--state (&rest state)
  `((emit . ((method . "state")
             (params . ((asleep . ,(if (plist-get state :asleep) t :false))
                        (muted . ,(if (plist-get state :muted) t :false))
                        (pushToTalk . :false) (held . :false) (microphone . "")))))))

(defconst incant-test--listening '((wait_for . "setContext")))

(defun incant-test--received (file)
  "The messages the fake helper replaying FILE got, oldest first."
  (with-temp-buffer
    (when (file-exists-p (concat file ".received"))
      (insert-file-contents (concat file ".received")))
    ;; The helper may still be writing the last line.
    (goto-char (point-max))
    (delete-region (line-beginning-position) (point-max))
    (mapcar (lambda (l) (json-parse-string l :object-type 'alist :null-object nil :false-object nil))
            (split-string (buffer-string) "\n" t))))

(defmacro incant-test-with-helper (scenario &rest body)
  "Run BODY with the fake helper replaying SCENARIO in a pinned test buffer.
Inside BODY, (sent METHOD) returns the params of each message METHOD the
helper got, and `received' all of them."
  (declare (indent 1))
  `(let* ((file (make-temp-file "incant-scenario" nil ".json"
                                (json-serialize (vconcat ,scenario))))
          (incant-program incant-test--fake)
          (incant-args (list file))
          (received (lambda () (incant-test--received file)))
          (sent (lambda (method)
                  (mapcar (lambda (m) (alist-get 'params m))
                          (seq-filter (lambda (m) (equal (alist-get 'method m) method)) (funcall received))))))
     (ignore sent)
     (unwind-protect
         (incant-test-in-buffer
           (add-hook 'incant-state-change-functions #'incant--on-state-change)
           (incant--follow-buffers t)
           (incant--start)
           ,@body)
       (remove-hook 'incant-state-change-functions #'incant--on-state-change)
       (incant--follow-buffers nil)
       (incant--stop)
       (delete-file file)
       (ignore-errors (delete-file (concat file ".received"))))))

(defmacro incant-test-messages (&rest body)
  "Run BODY, then return the messages it showed, oldest first."
  `(let ((messages nil))
     (cl-letf (((symbol-function 'message)
                (lambda (fmt &rest args) (when fmt (push (apply #'format fmt args) messages)))))
       ,@body)
     (nreverse messages)))

(defun incant-test--command-loop ()
  "Let the command loop handle queued events."
  (condition-case nil (execute-kbd-macro [incant-test-end]) (quit nil)))

(defun incant-test--wait (pred &optional seconds)
  (with-timeout ((or seconds 5) (error "Timed out waiting"))
    (while (not (funcall pred))
      (accept-process-output nil 0.02)
      (when unread-command-events (incant-test--command-loop)))))

(define-minor-mode incant-test-warm-mode "For tests.")

(defun incant-test--settle () (dotimes (_ 10) (accept-process-output nil 0.02)))

(defun incant-test--contexts (sent)
  "The vocabularies the helper was told to listen with, by SENT."
  (mapcar (lambda (p) (aref (alist-get 'grammars p) 0)) (funcall sent "setContext")))

(defun incant-test--fields (sent method field)
  "The values of FIELD in the METHOD messages, by SENT, that hold it."
  (mapcar (lambda (p) (alist-get field p))
          (seq-filter (lambda (p) (assq field p)) (funcall sent method))))

(defun incant-test--answers (received)
  "The client's answers in RECEIVED, each (ID RESULT ERROR-MESSAGE)."
  (mapcar (lambda (m) (list (alist-get 'id m) (alist-get 'result m) (alist-get 'message (alist-get 'error m))))
          (seq-remove (lambda (m) (alist-get 'method m)) (funcall received))))

(ert-deftest incant-bridge-starts-awake-and-answers-phrases-once-they-ran ()
  (incant-test-with-helper (list incant-test--listening (incant-test--phrase "plant apple")
                                  (incant-test--phrase "use hammer"))
    (incant-test--wait (lambda () (= 2 (length (incant-test--answers received)))))
    (should (equal (buffer-string) "apple"))
    (should (eq (incant-status) 'awake))
    (let ((init (car (funcall sent "initialize"))))
      (should (equal (alist-get 'protocolVersion init) incant-protocol-version)))
    (should (equal (alist-get 'name (car (funcall sent "setGrammar"))) "awake"))
    (should (equal (incant-test--contexts sent) '("awake")))
    (pcase-let ((`((,_ nil ,ran) (,_ nil ,refusal))
                 (sort (incant-test--answers received) :key #'car)))
      (should-not ran)
      (should (string-match-p "hammer" refusal)))))

;; Errors when run, from the command loop.
(ert-deftest incant-bridge-answers-a-command-once-it-calls-back ()
  "As one that waits for a prompt it opened."
  (let ((later nil))
    (incant-test-with-run (lambda (_command done) (setq later done) #'ignore)
      (incant-test-with-helper (list incant-test--listening (incant-test--phrase "plant apple")
                                     '((wait_for . :null)) (incant-test--phrase "say hello"))
        (incant-test--wait (lambda () later))
        (incant-test--settle)
        (should-not (incant-test--answers received))
        (funcall (prog1 later (setq later nil)) '(user-error "Nothing to refuse"))
        (incant-test--wait (lambda () later))
        (funcall later nil)
        (incant-test--wait (lambda () (= 2 (length (incant-test--answers received)))))
        (pcase-let ((`((,_ nil ,refusal) (,_ nil ,ran))
                     (sort (incant-test--answers received) :key #'car)))
          (should (equal refusal "Nothing to refuse"))
          (should-not ran))))))

(ert-deftest incant-bridge-drops-phrases-heard-before-it-listened-otherwise ()
  (incant-test-with-helper (list incant-test--listening '((wait_for . "set:asleep"))
                                  `((phrase . ((text . "plant apple")
                                               (commands . [((words . "plant apple")
                                                             (command . ((grammar . "awake"))))])))))
    (incant-test--wait (lambda () (eq (incant-status) 'awake)))
    (incant-sleep)
    (incant-test--wait (lambda () (incant-test--answers received)))
    (should (string-match-p "dropped" (nth 2 (car (incant-test--answers received)))))
    (should (equal (buffer-string) ""))))

(ert-deftest incant-bridge-sends-changed-runtime-slots-alone ()
  (incant-test-with-helper (list incant-test--listening)
    (incant-test--wait (lambda () (eq (incant-status) 'awake)))
    ;; Whatever earlier tests changed goes first.
    (incant--send-vocabulary)
    (incant-test--settle)
    (let ((grammars (length (funcall sent "setGrammar")))
          (lists (length (incant-test--fields sent "updateGrammar" 'lists))))
      (unwind-protect
          (progn
            (let ((incant-fixture-tools '("shovel")))
              (incant--send-vocabulary)
              (incant-test--wait (lambda () (> (length (incant-test--fields sent "updateGrammar" 'lists)) lists)))
              (let ((change (car (last (seq-filter (lambda (p) (assq 'lists p)) (funcall sent "updateGrammar"))))))
                (should (equal (alist-get 'name change) "awake"))
                (should (equal (mapcar #'car (alist-get 'lists change)) '(tool)))
                (should (seq-contains-p (alist-get 'tool (alist-get 'lists change)) "shovel"))))
            (let ((incant-fixture-tools '("rake"))
                  (incant-fixture-fruits '("plum")))
              (incant--send-vocabulary)
              (incant-test--wait (lambda () (> (length (incant-test--fields sent "updateGrammar" 'lists)) (1+ lists))))
              (let ((change (car (last (incant-test--fields sent "updateGrammar" 'lists)))))
                (should (= 2 (length change)))))
            (should (= grammars (length (funcall sent "setGrammar")))))
        (incant--send-vocabulary)))))

(ert-deftest incant-bridge-sends-the-whole-grammar-after-a-refused-change ()
  (incant-test-with-helper (list '((refuse . ((updateGrammar:lists . "cannot build")))) incant-test--listening)
    (incant-test--wait (lambda () (eq (incant-status) 'awake)))
    (incant--send-vocabulary)
    (incant-test--settle)
    (let ((grammars (length (funcall sent "setGrammar")))
          (lists (length (incant-test--fields sent "updateGrammar" 'lists))))
      (unwind-protect
          (progn
            (let ((incant-fixture-tools '("shovel")))
              (incant--send-vocabulary)
              (incant-test--wait (lambda () (> (length (incant-test--fields sent "updateGrammar" 'lists)) lists)))
              (incant-test--settle)
              ;; Refused again if sent again: nothing goes until it changes.
              (incant--send-vocabulary)
              (incant-test--settle)
              (should (= (1+ lists) (length (incant-test--fields sent "updateGrammar" 'lists))))
              (should (= grammars (length (funcall sent "setGrammar")))))
            (let ((incant-fixture-tools '("rake")))
              (incant--send-vocabulary)
              (incant-test--wait (lambda () (> (length (funcall sent "setGrammar")) grammars)))
              (should (= (1+ lists) (length (incant-test--fields sent "updateGrammar" 'lists))))))
        (incant--send-vocabulary)))))

(ert-deftest incant-bridge-sends-again-a-change-taken-back ()
  (incant-test-with-helper (list '((refuse_once . ((setGrammar . -32003)))) incant-test--listening)
    (incant-test--wait (lambda () (>= (length (funcall sent "setGrammar")) 2)))))

(ert-deftest incant-bridge-builds-ahead-the-words-of-a-mode-that-is-off ()
  (incant-test-with-helper (list incant-test--listening)
    (incant-test--wait (lambda () incant--listening))
    (incant--warm)
    (incant-test--wait (lambda () (funcall sent "warmContext")))
    (let* ((warmed (aref (aref (alist-get 'contexts (car (funcall sent "warmContext"))) 0) 0))
           (grammar (seq-find (lambda (p) (equal (alist-get 'name p) warmed)) (funcall sent "setGrammar"))))
      (should (seq-contains-p (alist-get 'tool (alist-get 'lists (alist-get 'grammar grammar))) "hammer")))
    (should (equal (incant-test--contexts sent) '("awake")))
    (should-not (member "hammer" (cdr (assoc "tool" incant-grammar--runtime-slots))))))

(ert-deftest incant-bridge-builds-ahead-the-other-speech-modes ()
  (incant-test-with-helper (list '((initialize . ((capabilities . ((recognizer . "fake") (dictation . t))))))
                                  incant-test--listening)
    (incant-test--wait (lambda () incant--listening))
    (let ((incant--speech-modes-used nil))
      (incant--warm)
      (should-not (seq-some (lambda (p) (member (alist-get 'name p) '("dictation" "mixed")))
                            (funcall sent "setGrammar")))
      (unwind-protect
          (progn
            (incant-set-speech-mode 'mixed)
            (incant-set-speech-mode 'command)
            (incant-test--settle)
            (let ((before (length (funcall sent "warmContext"))))
              (incant--warm)
              (incant-test--wait (lambda () (> (length (funcall sent "warmContext")) before))))
            (should (member ["dictation"] (append (alist-get 'contexts (car (last (funcall sent "warmContext")))) nil)))
            (let ((grammars (length (funcall sent "setGrammar"))))
              (incant-set-speech-mode 'dictation)
              (incant-test--wait (lambda () (member "dictation" (incant-test--contexts sent))))
              (should (= grammars (length (funcall sent "setGrammar"))))))
        (incant-set-speech-mode 'command)))))

(ert-deftest incant-bridge-stops-a-helper-that-refuses-its-versions ()
  (incant-test-with-helper '(((initialize_error . "this engine speaks protocol 4")))
    (let ((messages (incant-test-messages
                     (incant-test--wait (lambda () (not (incant-running-p)))))))
      (should (seq-find (lambda (m) (string-search "protocol 4" m)) messages)))
    (should (eq (incant-status) 'off))
    (should-not (funcall sent "setGrammar"))))

(ert-deftest incant-bridge-follows-the-helpers-sleep ()
  (incant-test-with-helper (list incant-test--listening (incant-test--state :asleep t)
                                  '((wait_for . "set:asleep")) (incant-test--state))
    (incant-test--wait (lambda () (eq (incant-status) 'asleep)))
    ;; The helper hears asleep with its own grammar.
    (should (equal (incant-test--contexts sent) '("awake")))
    (should-not (incant-test--fields sent "set" 'asleep))
    (incant-wake)
    (incant-test--wait (lambda () (equal (incant-test--fields sent "set" 'asleep) '(nil))))
    (incant-sleep)
    (incant-test--wait (lambda () (equal (incant-test--fields sent "set" 'asleep) '(nil t))))))

(ert-deftest incant-bridge-shows-the-microphone-muted ()
  (incant-test-with-helper (list incant-test--listening '((wait_for . "set:muted"))
                                  (incant-test--state :muted t))
    (incant-test--wait (lambda () (eq (incant-status) 'awake)))
    (incant-toggle-mute)
    (incant-test--wait (lambda () (eq (incant-status) 'muted)))
    (incant-hold)
    (incant-release)
    (incant-test--wait (lambda () (= 2 (length (incant-test--fields sent "set" 'held)))))
    (should (equal (incant-test--fields sent "set" 'held) '(t nil)))))

(ert-deftest incant-select-microphone-asks-the-helper-and-sends-the-choice ()
  (incant-test-with-helper (list '((replies . ((listMicrophones . ((devices . [((id . "USB headset") (name . "USB headset"))
                                                                                  ((id . "Built-in") (name . "Built-in") (default . t))])
                                                                       (chosen . ""))))))
                                  incant-test--listening)
    (incant-test--wait (lambda () (eq (incant-status) 'awake)))
    (let (offered)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt names &rest _) (setq offered names) "USB headset")))
        (incant-select-microphone))
      (should (equal offered '("System default" "USB headset" "Built-in"))))
    (incant-test--wait (lambda () (funcall sent "setMicrophone")))
    (should (equal (funcall sent "setMicrophone") '(((id . "USB headset")))))))

(ert-deftest incant-bridge-surfaces-helper-errors ()
  (incant-test-with-helper (list '((emit . ((method . "log")
                                             (params . ((level . "error") (code . "mic_unavailable") (message . "no device")))))))
    (let ((messages nil))
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args) (push (apply #'format fmt args) messages))))
        (incant-test--wait (lambda () (seq-find (lambda (m) (string-match-p "mic_unavailable" m)) messages)))))))

(defun incant-test--level (&rest problems)
  "A startup report, or with a first argument of `check' a requested one."
  `((emit . ((method . "audioLevel")
             (params . ((requested . ,(if (eq (car problems) 'check) (progn (pop problems) t) :false))
                        (peakDb . -3.0) (speechDb . -20.5) (noiseDb . -61.0) (clipped . 0.0)
                        (problems . ,(vconcat problems))))))))

(ert-deftest incant-bridge-warns-of-a-poor-microphone-at-startup ()
  (incant-test-with-helper (list incant-test--listening (incant-test--level "clipping" "no_speech"))
    (should (member "incant: microphone: it clips: lower the input volume (M-x incant-check-microphone measures again)"
                    (incant-test-messages
                     (incant-test--wait (lambda () (seq-find (lambda (m) (string-search "clips" m)) messages))))))))

(ert-deftest incant-bridge-says-nothing-of-a-silent-start ()
  (incant-test-with-helper (list incant-test--listening (incant-test--level "no_speech") '((stderr . "done")))
    (should-not (seq-find (lambda (m) (string-search "microphone" m))
                          (incant-test-messages
                           (incant-test--wait (lambda ()
                                                 (with-current-buffer "*incant-log*"
                                                   (string-search "stderr done" (buffer-string))))))))))

(ert-deftest incant-check-microphone-reports-what-the-helper-measured ()
  (incant-test-with-helper (list incant-test--listening
                                  ;; The startup report crosses the request.
                                  '((wait_for . "checkAudio")) (incant-test--level "no_speech")
                                  (incant-test--level 'check))
    (incant-test--wait (lambda () (eq (incant-status) 'awake)))
    (should (member "incant: microphone speech -20.5 dBFS, noise -61.0 dBFS: fine"
                    (incant-test-messages
                     (incant-check-microphone)
                     (incant-test--wait (lambda () (seq-find (lambda (m) (string-search "fine" m)) messages))))))))

(ert-deftest incant-check-microphone-gives-up-without-a-report ()
  (incant-test-with-helper (list incant-test--listening)
    (incant-test--wait (lambda () (eq (incant-status) 'awake)))
    (let ((incant--level-timeout 0.2))
      (incant-test-messages
       (incant-check-microphone)
       (incant-test--wait (lambda () (seq-find (lambda (m) (string-search "too little audio" m)) messages)))))))

(ert-deftest incant-normalize-microphone-reaches-the-helper-and-restarts-it ()
  (let ((incant-normalize-microphone t))
    (incant-test-with-helper (list incant-test--listening)
      (incant-test--wait (lambda () (eq (incant-status) 'awake)))
      (incant-sleep)
      (let ((first (jsonrpc--process incant--connection)))
        (should-not (member "-front-end" (process-command first)))
        (setopt incant-normalize-microphone nil)
        (should-not (process-live-p first))
        (should (equal (cadr (member "-front-end" (process-command (jsonrpc--process incant--connection)))) "none"))
        (should (eq incant-state 'asleep))))))

(defun incant-test--silence ()
  "The trailing silence the helper running was given, or nil."
  (cadr (member "-trailing-silence" (process-command (jsonrpc--process incant--connection)))))

(ert-deftest incant-trailing-silence-reaches-the-helper-and-restarts-it ()
  (let ((incant-trailing-silence nil))
    (incant-test-with-helper (list incant-test--listening)
      (incant-test--wait (lambda () (eq (incant-status) 'awake)))
      (let ((first (jsonrpc--process incant--connection)))
        (should-not (incant-test--silence))
        (setopt incant-trailing-silence nil)
        (should (process-live-p first))
        (setopt incant-trailing-silence 0.9)
        (should-not (process-live-p first))
        (should (equal (incant-test--silence) "0.9"))))))

(ert-deftest incant-a-restart-keeps-the-microphone-muted ()
  (let ((incant-trailing-silence nil))
    (incant-test-with-helper (list incant-test--listening '((wait_for . "set:muted")) (incant-test--state :muted t))
      (incant-test--wait (lambda () (eq (incant-status) 'awake)))
      (incant-mute)
      (incant-test--wait (lambda () (eq (incant-status) 'muted)))
      (setopt incant-trailing-silence 0.5)
      ;; Again before the helper answers, which must not lose it.
      (setopt incant-trailing-silence 0.6)
      (incant-test--wait (lambda () (eq (incant-status) 'muted)))
      (should (equal (incant-test--fields sent "set" 'muted) '(t)))
      (let ((methods (mapcar (lambda (m) (alist-get 'method m)) (funcall received))))
        (should (< (seq-position methods "set") (seq-position methods "setGrammar")))))))

(ert-deftest incant-a-restart-keeps-push-to-talk ()
  (let ((incant-trailing-silence nil))
    (incant-test-with-helper (list incant-test--listening)
      (incant-test--wait (lambda () (eq (incant-status) 'awake)))
      (incant--engine-state '((approved . t) (pushToTalk . t)))
      (setopt incant-trailing-silence 0.5)
      (incant-test--wait (lambda () (incant-test--fields sent "set" 'pushToTalk)))
      (should (equal (incant-test--fields sent "set" 'pushToTalk) '(t)))
      (should (equal (incant-test--fields sent "set" 'held) '(nil))))))

(ert-deftest incant-what-the-user-does-after-a-restart-comes-last ()
  (let ((incant-trailing-silence nil))
    (incant-test-with-helper (list incant-test--listening)
      (incant-test--wait (lambda () (eq (incant-status) 'awake)))
      (incant--engine-state '((approved . t) (muted . t) (pushToTalk . t) (held . t)))
      (setopt incant-trailing-silence 0.5)
      ;; Before the helper answers.
      (incant-release)
      (incant-toggle-mute)
      (incant-test--wait (lambda () (eq (incant-status) 'awake)))
      (incant-test--wait (lambda () (= 2 (length (incant-test--fields sent "set" 'muted)))))
      (should (equal (incant-test--fields sent "set" 'held) '(t nil)))
      (should (equal (incant-test--fields sent "set" 'muted) '(t nil))))))

(ert-deftest incant-toggling-mute-asks-again-after-a-refusal ()
  (incant-test-with-helper (list '((refuse . ((set:muted . "no microphone")))) incant-test--listening)
    (incant-test--wait (lambda () (eq (incant-status) 'awake)))
    (incant--engine-state '((approved . t) (muted . t)))
    (let ((refusals (lambda (messages) (seq-count (lambda (m) (string-search "no microphone" m)) messages))))
      (incant-test-messages
       (incant-toggle-mute)
       (incant-test--wait (lambda () (= 1 (funcall refusals messages))))
       (incant-toggle-mute)
       (incant-test--wait (lambda () (= 2 (funcall refusals messages))))))
    (should (equal (incant-test--fields sent "set" 'muted) '(nil nil)))))

(ert-deftest incant-toggling-mute-follows-the-last-press-not-an-older-answer ()
  (incant-test-with-helper (list incant-test--listening)
    (incant-test--wait (lambda () (eq (incant-status) 'awake)))
    (incant-toggle-mute)
    (incant-toggle-mute)
    ;; The first press's state, before the second's.
    (incant--engine-state '((approved . t) (muted . t) (changed . ["muted"])))
    (incant-toggle-mute)
    (incant-test--wait (lambda () (= 3 (length (incant-test--fields sent "set" 'muted)))))
    (should (equal (incant-test--fields sent "set" 'muted) '(t nil t)))))

(ert-deftest incant-stopping-a-recording-leaves-voice-off ()
  (let ((incant-trailing-silence nil)
        (incant-record-directory (make-temp-file "incant-rec" t)))
    (unwind-protect
        (incant-test-with-helper (list incant-test--listening)
          (incant-test--wait (lambda () (eq (incant-status) 'awake)))
          (cl-letf (((symbol-function 'incant-mode) #'ignore))
            (incant-record-session)
            (setopt incant-trailing-silence 0.9)
            (incant-off)
            (incant-test--wait (lambda () (eq (incant-status) 'off)))
            (incant-record-session)
            (should (eq (incant-status) 'off))))
      (delete-directory incant-record-directory t))))

(ert-deftest incant-trailing-silence-refuses-a-number-not-above-zero ()
  (let ((incant-trailing-silence 0.5))
    (dolist (n '(0 -1 0.0))
      (should-error (funcall (get 'incant-trailing-silence 'custom-set) 'incant-trailing-silence n) :type 'user-error))
    (should (equal incant-trailing-silence 0.5))))

(ert-deftest incant-a-setting-changed-while-recording-applies-once-it-stops ()
  (let ((incant-trailing-silence nil)
        (incant-record-directory (make-temp-file "incant-rec" t)))
    (unwind-protect
        (incant-test-with-helper (list incant-test--listening)
          (incant-test--wait (lambda () (eq (incant-status) 'awake)))
          (cl-letf (((symbol-function 'incant-mode) #'ignore))
            (incant-record-session)
            (setopt incant-trailing-silence 0.9)
            (should-not (incant-test--silence))
            (incant-record-session)
            (should (equal (incant-test--silence) "0.9"))
            (let ((proc (jsonrpc--process incant--connection)))
              (incant-record-session)
              (incant-record-session)
              (should (process-live-p proc)))))
      (delete-directory incant-record-directory t))))

(ert-deftest incant-bridge-reports-crashes ()
  (incant-test-with-helper (list incant-test--listening '((exit . 3)))
    (let ((messages nil))
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args) (push (apply #'format fmt args) messages))))
        (incant-test--wait (lambda () (not (incant-running-p))))
        (incant-test--settle))
      (should (eq (incant-status) 'off))
      (should (seq-find (lambda (m) (string-match-p "exited unexpectedly" m)) messages)))))

;;;; macOS microphone permission

(defmacro incant-test-with-macos-app (plist &rest body)
  "Run BODY as GUI Emacs on macOS from an Emacs.app whose Info.plist is PLIST."
  (declare (indent 1))
  `(let* ((app (make-temp-file "incant-app" t))
          (macos (expand-file-name "Emacs.app/Contents/MacOS/" app))
          (system-type 'darwin)
          (incant-transport 'stdio)
          (initial-window-system 'ns)
          (invocation-directory macos))
     (unwind-protect
         (progn
           (make-directory macos t)
           (with-temp-file (expand-file-name "../Info.plist" macos) (insert ,plist))
           ,@body)
       (delete-directory app t))))

(defconst incant-test--plist-without-mic
  "<plist><dict><key>CFBundleIdentifier</key><string>org.gnu.Emacs</string></dict></plist>")

(defconst incant-test--plist-with-mic
  "<plist><dict><key>NSMicrophoneUsageDescription</key><string>Voice editing</string></dict></plist>")

(ert-deftest incant-macos-refuses-an-app-without-the-microphone-key ()
  (incant-test-with-macos-app incant-test--plist-without-mic
    (let ((err (should-error (incant-test-with-helper nil nil)
                             :type 'user-error)))
      (should (string-match-p "NSMicrophoneUsageDescription" (cadr err))))
    (should (eq (incant-status) 'off))))

(ert-deftest incant-macos-starts-an-app-with-the-microphone-key ()
  (incant-test-with-macos-app incant-test--plist-with-mic
    (incant-test-with-helper (list incant-test--listening)
      (incant-test--wait (lambda () (eq (incant-status) 'awake))))))

(defmacro incant-test-with-fake-app (&rest body)
  "Run BODY with the fake helper inside an Incant.app, as macOS's daemon must be."
  (declare (indent 0))
  `(let* ((dir (make-temp-file "incant" t))
          (fake incant-test--fake)
          (incant-test--fake (expand-file-name "Incant.app/Contents/MacOS/incant" dir)))
     (unwind-protect
         (progn
           (make-directory (file-name-directory incant-test--fake) t)
           (copy-file fake incant-test--fake)
           ,@body)
       (delete-directory dir t))))

(ert-deftest incant-macos-daemon-needs-no-microphone-key-in-emacs ()
  "Incant.app holds the microphone permission, not this Emacs's app."
  (incant-test-with-fake-app
    (incant-test-with-macos-app incant-test--plist-without-mic
      (let ((incant-transport 'daemon))
        (incant-test-with-helper (list incant-test--listening)
          (incant-test--wait (lambda () (eq (incant-status) 'awake)))
          (should (equal (nth 1 (process-command (jsonrpc--process incant--connection))) "connect")))))))

(ert-deftest incant-macos-check-can-be-turned-off ()
  (incant-test-with-macos-app incant-test--plist-without-mic
    (let ((incant-macos-check nil))
      (incant-test-with-helper (list incant-test--listening)
        (incant-test--wait (lambda () (eq (incant-status) 'awake)))))))

(ert-deftest incant-macos-warns-that-the-terminal-gets-the-microphone ()
  (let ((system-type 'darwin)
        (incant-transport 'stdio)
        (initial-window-system nil)
        (messages nil))
    (cl-letf (((symbol-function 'message)
               (lambda (fmt &rest args) (push (apply #'format fmt args) messages))))
      (incant-test-with-helper (list incant-test--listening)
        (incant-test--wait (lambda () (eq (incant-status) 'awake)))))
    (should (seq-find (lambda (m) (string-match-p "microphone to your terminal" m)) messages))))

(defun incant-test--messages-when-killed (signal)
  "Messages shown when the fake helper kills itself with SIGNAL."
  (let ((messages nil))
    (cl-letf (((symbol-function 'message)
               (lambda (fmt &rest args) (push (apply #'format fmt args) messages))))
      (incant-test-with-helper (list incant-test--listening `((signal . ,signal)))
        (incant-test--wait (lambda () (not (incant-running-p))))
        (incant-test--settle)))
    messages))

(ert-deftest incant-macos-explains-a-helper-killed-for-the-missing-key ()
  (incant-test-with-macos-app incant-test--plist-without-mic
    (let* ((incant-macos-check nil)
           (messages (incant-test--messages-when-killed 6)))
      (should (seq-find (lambda (m) (string-match-p "NSMicrophoneUsageDescription.*incant-log" m)) messages)))))

(ert-deftest incant-macos-reports-other-aborts-as-crashes ()
  (incant-test-with-macos-app incant-test--plist-with-mic
    (let ((messages (incant-test--messages-when-killed 6)))
      (should-not (seq-find (lambda (m) (string-match-p "NSMicrophoneUsageDescription" m)) messages))
      (should (seq-find (lambda (m) (string-match-p "exited unexpectedly" m)) messages)))))

(ert-deftest incant-bridge-off-leaves-the-daemon-running ()
  (incant-test-with-fake-app
    (let ((incant-transport 'daemon))
      (incant-test-with-helper (list incant-test--listening)
        (incant-test--wait (lambda () (eq (incant-status) 'awake)))
        (let ((relay (jsonrpc--process incant--connection)))
          (should (equal (nth 1 (process-command relay)) "connect"))
          (incant--stop)
          (should-not (process-live-p relay)))
        (should (eq (incant-status) 'off))
        (should-not (funcall sent "shutdown"))))))

(ert-deftest incant-bridge-off-shuts-its-own-helper-down ()
  (let ((incant-transport 'stdio))
    (incant-test-with-helper (list incant-test--listening)
      (incant-test--wait (lambda () (eq (incant-status) 'awake)))
      (should (equal (nth 1 (process-command (jsonrpc--process incant--connection))) "stdio"))
      (incant--stop)
      (should (eq (incant-status) 'off))
      (should (equal (alist-get 'method (car (last (funcall received)))) "shutdown")))))

(ert-deftest incant-bridge-switches-the-users-rules-without-a-grammar ()
  (phony-defun incant-test-snake "wiggle gadget" :interactive incant-test-warm-mode (insert "_"))
  (unwind-protect
      (progn
        (incant-grammar-sync-user (incant-compat-grammar))
        (incant-test-with-helper (list incant-test--listening '((wait_for . "updateGrammar:tags") (count . 2)))
          (incant-test--wait (lambda () (incant-test--fields sent "updateGrammar" 'tags)))
          (should (equal (car (incant-test--fields sent "updateGrammar" 'tags)) []))
          (let ((grammars (funcall sent "setGrammar")))
            (incant-test-warm-mode 1)
            (incant--after-command)
            (incant-test--wait (lambda () (cdr (incant-test--fields sent "updateGrammar" 'tags))))
            (should (equal (cadr (incant-test--fields sent "updateGrammar" 'tags)) ["alone/incant-test-snake"]))
            (should (equal (funcall sent "setGrammar") grammars)))))
    (phony-remove-rule 'incant-test-snake)
    (incant-grammar-set-user-commands nil)))

(ert-deftest incant-bridge-switches-off-a-rule-whose-mode-is-off ()
  (phony-defun incant-test-snake "wiggle gadget" :mode incant-test-warm-mode (insert "_"))
  (unwind-protect
      (progn
        (incant-grammar-sync-user (incant-compat-grammar))
        (incant-test-with-helper (list incant-test--listening '((wait_for . "updateGrammar:tags") (count . 2)))
          (incant-test--wait (lambda () (incant-test--fields sent "updateGrammar" 'tags)))
          (should (equal (car (incant-test--fields sent "updateGrammar" 'tags)) []))
          (incant-test-warm-mode 1)
          (incant--after-command)
          (incant-test--wait (lambda () (cdr (incant-test--fields sent "updateGrammar" 'tags))))
          (should (equal (cadr (incant-test--fields sent "updateGrammar" 'tags)) ["alone/incant-test-snake"]))))
    (incant-test-warm-mode -1)
    (phony-remove-rule 'incant-test-snake)
    (incant-grammar-set-user-commands nil)))

(ert-deftest incant-bridge-switches-rules-inside-others-by-their-modes ()
  "With no grammar sent again, also when only phony's idle sync finds the
mode changed."
  (phony-defun incant-test-part "sprocket" :interactive nil :mode incant-test-warm-mode "s")
  (phony-defun incant-test-prose ((text phony--builtin-phrase)) :interactive nil :mode incant-test-warm-mode text)
  (phony-defun incant-test-snake ("wiggle" (? (part incant-test-part))) (insert (or part "_")))
  (phony-defun incant-test-note ("jot" (text incant-test-prose)) (insert text))
  (unwind-protect
      (let ((phony-recognition-engine 'incant)
            (phony-export-function #'ignore)
            (phony--exported-grammar (incant-compat-grammar))
            (cold ["alone/incant-test-note" "alone/incant-test-snake"])
            (warm ["alone/incant-test-note" "alone/incant-test-snake" "rule/incant-test-part" "rule/incant-test-prose"]))
        (phony--sync-grammar phony--exported-grammar)
        (phony--sync-active-rules)
        (incant-test-with-helper (list incant-test--listening '((wait_for . "updateGrammar:tags") (count . 3)))
          (let ((last-tags (lambda () (car (last (incant-test--fields sent "updateGrammar" 'tags))))))
            (incant-test--wait (lambda () (equal (funcall last-tags) cold)))
            (let ((grammars (funcall sent "setGrammar")))
              (incant-test-warm-mode 1)
              (phony--sync-active-rules)
              (incant-test--wait (lambda () (equal (funcall last-tags) warm)))
              (incant-test-warm-mode -1)
              (incant--after-command)
              (incant-test--wait (lambda () (equal (funcall last-tags) cold)))
              (should (equal (funcall sent "setGrammar") grammars))))))
    (incant-test-warm-mode -1)
    (mapc #'phony-remove-rule '(incant-test-snake incant-test-note incant-test-prose incant-test-part))
    (incant-grammar-set-user-commands nil)))

(ert-deftest incant-a-users-rule-inside-others-is-heard-in-its-modes-only ()
  "Dictation that a rule gives is the template's own: \"over\" ends it."
  (phony-defun incant-test-part "sprocket" :interactive nil :mode incant-test-warm-mode "s")
  (phony-defun incant-test-prose ((text phony--builtin-phrase)) :interactive nil :mode incant-test-warm-mode text)
  (phony-defun incant-test-snake ("wiggle" (? (part incant-test-part))) (insert (or part "_")))
  (phony-defun incant-test-note ("jot" (text incant-test-prose)) (insert text))
  (unwind-protect
      (let ((words (lambda (text) (mapcar (lambda (c) (alist-get 'words c)) (incant-parse-said text 'awake)))))
        (incant-grammar-sync-user (incant-compat-grammar))
        (should (equal (funcall words "wiggle") '("wiggle")))
        (should-not (funcall words "wiggle sprocket"))
        (should-not (funcall words "jot hello world"))
        (incant-test-warm-mode 1)
        (should (equal (funcall words "wiggle sprocket") '("wiggle sprocket")))
        (should (equal (funcall words "jot hello world") '("jot hello world")))
        (should (equal (funcall words "jot hello over jot world") '("jot hello" "jot world"))))
    (incant-test-warm-mode -1)
    (mapc #'phony-remove-rule '(incant-test-snake incant-test-note incant-test-prose incant-test-part))
    (incant-grammar-sync-user (incant-compat-grammar))
    (incant-grammar-set-user-commands nil)))

(ert-deftest incant-bridge-switches-an-interface-with-its-provider ()
  (phony-defun incant-test-basket ("plum" "please") :provides incant-fixture-basket :interactive nil
    :mode incant-test-warm-mode "plum")
  (unwind-protect
      (progn
        (incant-grammar-sync-user (incant-compat-grammar))
        (incant-test-with-helper (list incant-test--listening '((wait_for . "updateGrammar:tags") (count . 2)))
          (incant-test--wait (lambda () (incant-test--fields sent "updateGrammar" 'tags)))
          (should (equal (car (incant-test--fields sent "updateGrammar" 'tags)) []))
          (incant-test-warm-mode 1)
          (incant--after-command)
          (incant-test--wait (lambda () (cdr (incant-test--fields sent "updateGrammar" 'tags))))
          (should (equal (cadr (incant-test--fields sent "updateGrammar" 'tags)) ["rule/incant-test-basket"]))
          (let ((grammars (funcall sent "setGrammar")))
            (incant-grammar-sync-user (incant-compat-grammar))
            (incant-test--settle)
            (should (equal (funcall sent "setGrammar") grammars)))))
    (incant-test-warm-mode -1)
    (phony-remove-rule 'incant-test-basket)
    (incant-grammar-sync-user (incant-compat-grammar))
    (incant-grammar-set-user-commands nil)))

(ert-deftest incant-bridge-follows-a-providers-mode-turned-on-without-a-command ()
  (phony-defun incant-test-part "please" :interactive nil :mode incant-test-warm-mode "please")
  (phony-defun incant-test-basket ("plum" (part incant-test-part)) :provides incant-fixture-basket :interactive nil
    :mode incant-test-warm-mode (ignore part) "plum")
  (unwind-protect
      (let ((phony-recognition-engine 'incant)
            (phony-export-function #'ignore)
            (phony--exported-grammar (incant-compat-grammar)))
        (phony--sync-grammar phony--exported-grammar)
        (incant-test-with-helper (list incant-test--listening '((wait_for . "updateGrammar:tags") (count . 2)))
          (let ((last-tags (lambda () (car (last (incant-test--fields sent "updateGrammar" 'tags))))))
            (incant-test--wait (lambda () (equal (funcall last-tags) [])))
            (phony--sync-active-rules)
            (incant-test-warm-mode 1)
            (phony--sync-active-rules)
            (incant-test--wait (lambda () (equal (funcall last-tags) ["rule/incant-test-basket" "rule/incant-test-part"])))
            (should (equal (funcall last-tags) ["rule/incant-test-basket" "rule/incant-test-part"])))))
    (incant-test-warm-mode -1)
    (mapc #'phony-remove-rule '(incant-test-basket incant-test-part))
    (incant-grammar-sync-user (incant-compat-grammar))
    (incant-grammar-set-user-commands nil)))

;; Buffer-local, as major modes are.
(define-minor-mode incant-test-local-mode "For tests." :global nil)

(ert-deftest incant-bridge-hears-a-rule-whose-mode-is-on-in-the-selected-buffer ()
  "From the start, and after the helper wakes, before any command runs."
  (phony-defun incant-test-snake "wiggle gadget" :mode incant-test-local-mode (insert "_"))
  (unwind-protect
      (progn
        (incant-grammar-sync-user (incant-compat-grammar))
        (incant-test-with-helper (list incant-test--listening
                                       (incant-test--state :asleep t)
                                       (incant-test--state))
          (incant-test-local-mode 1)
          (incant-test--wait (lambda () (incant-test--contexts sent)))
          (incant-test--settle)
          (should (equal (delete-dups (incant-test--fields sent "updateGrammar" 'tags)) '(["alone/incant-test-snake"])))))
    (phony-remove-rule 'incant-test-snake)
    (incant-grammar-set-user-commands nil)))

(ert-deftest incant-bridge-follows-a-mode-turned-on-without-a-command ()
  (phony-defun incant-test-snake "wiggle gadget" :mode (text-mode incant-test-local-mode) (insert "_"))
  (unwind-protect
      (let ((phony-recognition-engine 'incant)
            (phony-export-function #'ignore)
            (phony--exported-grammar (incant-compat-grammar)))
        (phony--sync-grammar phony--exported-grammar)
        (incant-test-with-helper (list incant-test--listening '((wait_for . "updateGrammar:tags") (count . 4)))
          (let ((last-tags (lambda () (car (last (incant-test--fields sent "updateGrammar" 'tags))))))
            (incant-test--wait (lambda () (equal (funcall last-tags) [])))
            (text-mode)
            (incant-test--wait (lambda () (equal (funcall last-tags) ["alone/incant-test-snake"])))
            (fundamental-mode)
            (incant-test--wait (lambda () (equal (funcall last-tags) [])))
            ;; A minor mode has no hook: phony finds it when Emacs is idle.
            (phony--sync-active-rules)
            (incant-test-local-mode 1)
            (phony--sync-active-rules)
            (incant-test--wait (lambda () (equal (funcall last-tags) ["alone/incant-test-snake"]))))))
    (phony-remove-rule 'incant-test-snake)
    (incant-grammar-set-user-commands nil)))

(ert-deftest incant-bridge-hears-a-rule-under-a-vocabularys-mode ()
  (phony-defun incant-test-snake "wiggle gadget" :mode incant-fixture-vocabulary-awake (insert "_"))
  (unwind-protect
      (progn
        (incant-grammar-sync-user (incant-compat-grammar))
        (should (equal (incant-grammar-tags 'awake) '("alone/incant-test-snake"))))
    (phony-remove-rule 'incant-test-snake)
    (incant-grammar-set-user-commands nil)))

(ert-deftest incant-a-rule-gone-from-the-grammar-stops-no-sync ()
  "phony keeps the grammar it exported last while a new one fails to sync."
  (phony-defun incant-test-snake "wiggle gadget" (insert "_"))
  (let ((phony-recognition-engine 'incant)
        (phony-export-function #'ignore)
        (phony--exported-grammar (incant-compat-grammar))
        (incant-compat--engine-grammar nil))
    (unwind-protect
        (progn
          (phony-remove-rule 'incant-test-snake)
          (setq incant-compat--engine-grammar (incant-compat-grammar))
          (phony--sync-active-rules)
          (should-not incant-grammar--user-commands))
      (incant-grammar-set-user-commands nil))))

(ert-deftest incant-bridge-explains-a-rejection-when-asked ()
  (let ((incant-explain-rejections t))
    (incant-test-with-helper (list '((replies . ((parse . ((commands)
                                                           (closest . ((id . "call") (grammar . "awake")
                                                                       (matched . 2) (unfitted . "jones"))))))))
                                    incant-test--listening
                                    '((emit . ((method . "rejected") (params . ((text . "call alice jones now")))))))
      (with-current-buffer (get-buffer-create "*incant-log*") (erase-buffer))
      (incant-test--wait (lambda () (string-search "jones\" did not fit"
                                                    (with-current-buffer "*incant-log*" (buffer-string)))))
      (should (equal (alist-get 'text (car (funcall sent "parse"))) "call alice jones now")))))

(ert-deftest incant-bridge-explains-no-rejection-while-a-password-is-read ()
  (let ((incant-explain-rejections t))
    (incant-test-with-helper (list incant-test--listening)
      (incant-test--wait (lambda () (eq (incant-status) 'awake)))
      (with-current-buffer (get-buffer-create "*incant-log*") (erase-buffer))
      (let ((incant--sensitive t))
        (incant--notification incant--connection "rejected" '((text . "hunter two"))))
      (should-not (string-match-p "hunter" (with-current-buffer "*incant-log*" (buffer-string)))))))

(ert-deftest incant-bridge-reports-its-focus ()
  (incant-test-with-helper (list incant-test--listening '((wait_for . "set:focused")))
    (incant-test--wait (lambda () (incant-test--fields sent "set" 'focused)))
    (should (memq (car (incant-test--fields sent "set" 'focused)) '(t nil)))))

(ert-deftest incant-bridge-takes-focus-back-beside-a-terminal-frame ()
  ;; A terminal frame cannot tell its focus; a graphical one beside it
  ;; has focus, loses it to another program, then gets it back.
  (incant-test-with-helper (list incant-test--listening '((wait_for . "set:focused")))
    (incant-test--wait (lambda () (incant-test--fields sent "set" 'focused)))
    (let ((before (length (incant-test--fields sent "set" 'focused)))
          (graphical nil))
      (cl-letf (((symbol-function 'frame-list) (lambda () '(tty gui)))
                ((symbol-function 'frame-focus-state) (lambda (f) (if (eq f 'tty) 'unknown graphical))))
        (dolist (state '(t nil t))
          (setq graphical state)
          (incant--send-focus)))
      (ignore-errors (incant-test--wait (lambda () (>= (length (incant-test--fields sent "set" 'focused)) (+ before 3))) 1))
      (should (equal (nthcdr before (incant-test--fields sent "set" 'focused))
                     '(t nil t))))))

(ert-deftest incant-bridge-refuses-a-grammar-it-never-sent ()
  (incant-test-with-helper (list incant-test--listening
                                  `((phrase . ((text . "plant apple")
                                               (commands . [((words . "plant apple")
                                                             (command . ((grammar . "planted"))))])))))
    (incant-test--wait (lambda () (incant-test--answers received)))
    (should (string-match-p "planted" (nth 2 (car (incant-test--answers received)))))
    (should (equal (buffer-string) ""))
    (should (string-match-p "never sent" (with-current-buffer "*incant-log*" (buffer-string))))))

(ert-deftest incant-bridge-keeps-a-password-out-of-its-log ()
  (incant-test-with-helper (list incant-test--listening '((wait_for . "set:sensitive"))
                                  '((phrase . ((text . "say hunter two") (commands . []))))
                                  '((wait_for . "set:sensitive") (count . 2)))
    (incant-test--wait (lambda () (eq (incant-status) 'awake)))
    (with-current-buffer (get-buffer-create "*incant-log*") (erase-buffer))
    (let ((read-passwd-mode t)) (incant--send-sensitive))
    (incant-test--wait (lambda () (incant-test--answers received)))
    (let ((read-passwd-mode nil)) (incant--send-sensitive))
    (incant-test--wait (lambda () (= 2 (length (incant-test--fields sent "set" 'sensitive)))))
    (should (equal (incant-test--fields sent "set" 'sensitive) '(t nil)))
    (should-not (string-match-p "hunter" (with-current-buffer "*incant-log*" (buffer-string))))))

(ert-deftest incant-bridge-says-when-incant-has-not-approved-it ()
  (let ((messages nil))
    (cl-letf (((symbol-function 'message)
               (lambda (fmt &rest args) (push (apply #'format fmt args) messages))))
      (incant-test-with-helper (list '((initialize . ((state . ((approved . :false))))))
                                      incant-test--listening)
        (incant-test--wait (lambda () (seq-find (lambda (m) (string-match-p "incant allow" m)) messages)))))))

(ert-deftest incant-bridge-sends-its-vocabulary-again-once-approved ()
  (incant-test-with-helper (list '((initialize . ((state . ((approved . :false))))))
                                  '((refuse_once . ((setBase . -32603))))
                                  incant-test--listening '((sleep . 0.3))
                                  '((emit . ((method . "state")
                                             (params . ((approved . t) (owner . t)
                                                        (changed . "approval")))))))
    (incant-test--wait (lambda () (= 2 (length (funcall sent "setBase")))))
    (incant-test--wait (lambda () (= 2 (length (funcall sent "setContext")))))))

(ert-deftest incant-bridge-runs-phrases-of-a-grammar-sent-before-a-refusal ()
  (incant-test-with-helper (list '((refuse_once . ((setContext . -32603))))
                                  incant-test--listening '((sleep . 0.2))
                                  `((phrase . ((text . "plant apple")
                                               (commands . [((words . "plant apple")
                                                             (command . ((grammar . "awake"))))])))))
    (with-current-buffer (get-buffer-create "*incant-log*") (erase-buffer))
    (incant-test--wait (lambda () (incant-test--answers received)))
    (should-not (string-match-p "sent no grammar" (or (nth 2 (car (incant-test--answers received))) "")))
    (should-not (string-match-p "never sent" (with-current-buffer "*incant-log*" (buffer-string))))))

(ert-deftest incant-bridge-keeps-a-password-out-of-its-log-however-jsonrpc-gives-it ()
  (incant-test-with-helper (list incant-test--listening)
    (incant-test--wait (lambda () (eq (incant-status) 'awake)))
    (with-current-buffer (get-buffer-create "*incant-log*") (erase-buffer))
    (let ((incant--sensitive t))
      (string-match "x\\(y\\)" "xy")
      (jsonrpc-convert-from-endpoint incant--connection
                                     '(:jsonrpc "2.0" :method "partial" :params (:text "say hunter two")))
      (should (equal (match-string 1 "xy") "y")))
    (should-not (string-match-p "hunter" (with-current-buffer "*incant-log*" (buffer-string))))))

(ert-deftest incant-bridge-refuses-the-daemon-where-incant-has-none ()
  (let ((incant-transport 'daemon)
        (system-type 'berkeley-unix))
    (should-error (incant--start) :type 'user-error)
    (should-not (incant-running-p))))

(ert-deftest incant-bridge-says-incant-does-not-run-on-windows ()
  (let ((incant-transport 'stdio)
        (system-type 'windows-nt))
    (should (string-match-p "Windows" (cadr (should-error (incant--start) :type 'user-error))))
    (should-not (incant-running-p))))

(ert-deftest incant-bridge-on-macos-needs-the-incant-inside-the-app ()
  (let* ((dir (make-temp-file "incant" t))
         (incant-program (expand-file-name "incant" dir))
         (incant-transport 'daemon)
         (system-type 'darwin))
    (unwind-protect
        (progn
          (write-region "" nil incant-program)
          (set-file-modes incant-program #o755)
          (should (string-match-p "Incant\\.app"
                                  (cadr (should-error (incant--start) :type 'user-error))))
          (should-not (incant-running-p)))
      (delete-directory dir t))))

(ert-deftest incant-bridge-listens-once-a-late-reply-comes ()
  "As after a first start's model download."
  (let ((jsonrpc-default-request-timeout 0.5))
    (incant-test-with-helper (list '((delay . ((setContext . 1.5)))) incant-test--listening)
      (incant-test--wait (lambda () incant--listening))
      (should incant--listening))))

(ert-deftest incant-bridge-answers-a-ping ()
  (incant-test-with-helper (list incant-test--listening
                                  '((emit . ((id . 99) (method . "ping")))))
    (incant-test--wait (lambda () (seq-find (lambda (m) (equal (alist-get 'id m) 99)) (funcall received))))
    (let ((reply (seq-find (lambda (m) (equal (alist-get 'id m) 99)) (funcall received))))
      (should (alist-get 'result reply))
      (should-not (alist-get 'error reply)))))

(ert-deftest incant-bridge-tells-how-to-take-speech-back ()
  (let ((messages nil))
    (cl-letf (((symbol-function 'message)
               (lambda (fmt &rest args) (push (apply #'format fmt args) messages))))
      (incant-test-with-helper (list incant-test--listening
                                      '((emit . ((method . "state")
                                                 (params . ((approved . t) (owner . :false)
                                                            (changed . ["owner"])))))))
        (incant-test--wait (lambda () (seq-find (lambda (m) (string-match-p "took over" m)) messages)))
        (should (string-match-p "incant-off.*incant-on"
                                (seq-find (lambda (m) (string-match-p "took over" m)) messages)))))))

(ert-deftest incant-record-session-saves-before-after-and-events ()
  (let* ((incant-record-directory (make-temp-file "incant-rec" t))
         (scenario (list '((wait_for . "record")) (incant-test--phrase "plant apple")))
         (file (make-temp-file "incant-scenario" nil ".json" (json-serialize (vconcat scenario))))
         (incant-program incant-test--fake)
         (incant-args (list file)))
    (unwind-protect
        (incant-test-in-buffer
          (insert "pear")
          (cl-letf (((symbol-function 'incant-mode) #'ignore))
            (incant-record-session)
            (incant-test--wait (lambda () (equal (buffer-string) "pearapple")))
            (incant-record-session))
          (let ((dir (car (directory-files incant-record-directory t "^[0-9]"))))
            (incant-test--wait (lambda () (= 2 (length (seq-filter (lambda (m) (equal (alist-get 'method m) "record"))
                                                                     (incant-test--received file))))))
            (should (equal (mapcar (lambda (m) (alist-get 'path (alist-get 'params m)))
                                   (seq-filter (lambda (m) (equal (alist-get 'method m) "record"))
                                               (incant-test--received file)))
                           (list (expand-file-name "audio.wav" dir) "")))
            (should (equal (with-temp-buffer (insert-file-contents (expand-file-name "before.txt" dir)) (buffer-string))
                           "pear"))
            (should (equal (with-temp-buffer (insert-file-contents (expand-file-name "after.txt" dir)) (buffer-string))
                           "pearapple"))
            (should (string-match-p "plant apple"
                                    (with-temp-buffer (insert-file-contents (expand-file-name "events.jsonl" dir)) (buffer-string))))
            (should (equal (with-temp-buffer (insert-file-contents (expand-file-name "fixture.txt" dir)) (buffer-string))
                           "pear"))))
      (incant--stop)
      (delete-directory incant-record-directory t))))

;;;; Log

(defun incant-test--log ()
  (with-current-buffer (get-buffer-create "*incant-log*") (buffer-string)))

(defmacro incant-test-with-fresh-log (&rest body)
  `(progn (when (get-buffer "*incant-log*") (kill-buffer "*incant-log*"))
          ,@body))

(ert-deftest incant-log-summarizes-grammars ()
  (incant-test-with-fresh-log
   (incant-test-with-helper (list incant-test--listening)
     (incant-test--wait (lambda () (eq (incant-status) 'awake)))
     (let ((line (seq-find (lambda (l) (string-search "setGrammar" l))
                           (split-string (incant-test--log) "\n"))))
       (should (string-match-p "setGrammar awake (grammar)" line))
       (should-not (string-search "<emacs>" line))))))

(ert-deftest incant-log-keeps-the-helper-stderr ()
  "A helper that fails is reported, and what it wrote is in the log."
  (incant-test-with-fresh-log
   (let ((messages (incant-test-messages
                    (incant-test-with-helper (list '((stderr . "model failed to load")) '((exit . 1)))
                      (incant-test--wait (lambda () (and (not (incant-running-p))
                                                          (string-search "model failed to load" (incant-test--log)))))
                      (incant-test--settle)))))
     (should (seq-find (lambda (m) (string-search "helper exited unexpectedly (status 1)" m)) messages)))))

(ert-deftest incant-log-drops-the-oldest-lines ()
  (incant-test-with-fresh-log
   (let ((incant-log-max-size 2000))
     (incant-test-with-helper
         ;; Exits once it listens: a batch Emacs writing to a helper
         ;; that has exited dies of SIGPIPE.
         (append (list incant-test--listening)
                 (mapcar (lambda (i) `((stderr . ,(format "line %03d %s" i (make-string 40 ?x)))))
                         (number-sequence 1 200))
                 '(((exit . 0))))
       (incant-test-messages
        (incant-test--wait (lambda () (string-search "line 200" (incant-test--log))))
        (incant-test--settle))
       (let ((log (incant-test--log)))
         (should (<= (length log) 2000))
         (should-not (string-search "line 001" log))
         (should (string-match-p "\\`[0-9:.]+ " log)))))))

(ert-deftest incant-bridge-switches-the-vocabulary-with-the-speech-mode ()
  (incant-test-with-helper (list '((initialize . ((capabilities . ((dictation . t))))))
                                  incant-test--listening
                                  (incant-test--phrase "dictation mode") '((wait_for . "setContext") (count . 2))
                                  (incant-test--phrase "see you") (incant-test--phrase "command mode")
                                  '((wait_for . "setContext") (count . 3)) (incant-test--phrase "hello again"))
    (goto-char (point-max))
    (incant-test--wait (lambda () (= 4 (length (incant-test--answers received)))))
    (should (equal (incant-test--contexts sent) '("awake" "dictation" "awake")))
    ;; Each grammar is sent once, and listened with again by name.
    (should (equal (mapcar (lambda (p) (alist-get 'name p)) (funcall sent "setGrammar")) '("awake" "dictation")))
    (should (equal (buffer-string) "see you"))))

(ert-deftest incant-bridge-switches-the-vocabulary-when-a-command-changes-the-mode ()
  (incant-test-with-helper (list incant-test--listening)
    (incant-test--wait (lambda () (eq (incant-status) 'awake)))
    (let ((overriding-terminal-local-map (define-keymap "<incant-test-elisp>" #'emacs-lisp-mode)))
      (execute-kbd-macro [incant-test-elisp]))
    (incant-test--wait (lambda () (= 2 (length (funcall sent "setContext")))))
    (should (equal (incant-test--contexts sent) '("awake" "lisp")))))

(ert-deftest incant-bridge-sends-the-vocabulary-a-command-changed-before-its-answer ()
  "The helper hears speech after a phrase once it is answered."
  (incant-test-with-helper (list incant-test--listening (incant-test--phrase "lisp mode"))
    (incant-test--wait (lambda () (incant-test--answers received)))
    (let* ((messages (funcall received))
           (context (seq-position messages "lisp" (lambda (m lisp)
                                                    (equal (alist-get 'grammars (alist-get 'params m)) (vector lisp)))))
           (answer (seq-position messages nil (lambda (m _) (and (alist-get 'id m) (not (alist-get 'method m)))))))
      (should (eq major-mode 'emacs-lisp-mode))
      (should (and context answer (< context answer))))))

(ert-deftest incant-bridge-sends-a-modules-templates-while-it-is-enabled ()
  (phony-define-module incant-test-module)
  (phony-define-dictionary incant-test-literal/zork-frob :module incant-test-module '(("zork frob" . "zork frob")))
  (phony-defun incant-test-awake/zork-frob ((said incant-test-literal/zork-frob))
    :module incant-test-module :interactive (incant-fixture-vocabulary-awake) said)
  (unwind-protect
      (let ((incant-fixture-command-set
             (plist-put (copy-sequence incant-fixture-command-set) :vocabulary
                        (let ((vocabulary (copy-sequence (plist-get incant-fixture-command-set :vocabulary))))
                          (plist-put vocabulary :rules
                                     (append (plist-get vocabulary :rules)
                                             '((incant-test-literal/zork-frob :literal "zork frob" :module incant-test-module)
                                               (incant-test-awake/zork-frob :module incant-test-module))))))))
        (incant-command-set--start)
        (incant-test-with-helper (list incant-test--listening)
          (incant-test--wait (lambda () (eq (incant-status) 'awake)))
          (let ((templates (lambda ()
                             (incant-test--settle)
                             (mapcar (lambda (p)
                                       (seq-some (lambda (tm) (equal (alist-get 'id tm) "{zork frob}"))
                                                 (alist-get 'templates (alist-get 'grammar p))))
                                     (funcall sent "setGrammar"))))
                (inhibit-message t))
            (should (equal (funcall templates) '(nil)))
            (phony-enable-module 'incant-test-module)
            (incant--send-vocabulary)
            (should (equal (funcall templates) '(nil t)))
            (phony-disable-module 'incant-test-module)
            (incant--send-vocabulary)
            (should (equal (funcall templates) '(nil t nil))))))
    (let ((inhibit-message t)) (phony-disable-module 'incant-test-module))
    (phony-remove-rule 'incant-test-awake/zork-frob)
    (phony-remove-rule 'incant-test-literal/zork-frob)
    (incant-command-set--start)))

(ert-deftest incant-bridge-sends-the-vocabulary-once-when-ready ()
  "Even when a slot's words change as the helper starts."
  (let ((incant--slot-providers (cons (cons "incant-test-slot" (lambda () '("frob"))) incant--slot-providers)))
    (unwind-protect
        (incant-test-with-helper (list incant-test--listening)
          (incant-test--wait (lambda () (eq (incant-status) 'awake)))
          (incant-test--settle)
          (should (= 1 (length (funcall sent "setGrammar"))))
          (should-not (incant-test--fields sent "updateGrammar" 'lists)))
      (incant-grammar-unset-runtime-slots '("incant-test-slot")))))

(ert-deftest incant-bridge-refuses-dictation-without-the-model ()
  (incant-test-with-helper (list incant-test--listening (incant-test--phrase "dictation mode"))
    (incant-test--wait (lambda () (incant-test--answers received)))
    (should (eq incant-speech-mode 'command))
    (should (equal (incant-test--contexts sent) '("awake")))
    (should (nth 2 (car (incant-test--answers received))))))
