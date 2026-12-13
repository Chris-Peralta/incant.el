;;; incant-ert.el --- Recorded parses for ERT suites -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; A suite whose tests say words runs without Incant on parses recorded
;; from it, as Cursorless's recorded tests hold the command a spoken form
;; meant.  `incant-ert-use' names the suite's record, a file holding, for
;; each test, the words it had parsed, in order, and Incant's answers.
;; The environment's INCANT_ERT says what a parse does:
;; - unset: answers from the record, starting no Incant; a test whose
;;   words are not recorded in that order fails;
;; - check: asks the Incant INCANT_PROGRAM names, and fails the test when
;;   it answers otherwise than the record says;
;; - record: asks that Incant and writes its answers to the record when
;;   Emacs exits.

;;; Code:

(require 'ert)
(require 'incant-parse)

(defvar incant-program)

(defvar incant-ert--file nil "The record's file.")
(defvar incant-ert--record (make-hash-table) "Test name to its parses.")
(defvar incant-ert--heard (make-hash-table) "Test name to its parses this run.")
(defvar incant-ert--ran nil "The tests run, in record mode.")

(defun incant-ert--mode ()
  (pcase (getenv "INCANT_ERT")
    ((or 'nil "") 'replay)
    ("check" 'check)
    ("record" 'record)
    (other (error "INCANT_ERT is %s, not check or record" other))))

(defun incant-ert--read (file)
  (let ((table (make-hash-table)))
    (when (file-exists-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (condition-case nil
            (while t
              (let ((entry (read (current-buffer))))
                (puthash (car entry) (cdr entry) table)))
          (end-of-file nil))))
    table))

(defun incant-ert--write ()
  "Write the record: the parses of each test run, and the record's of
each test not run that is still defined."
  (dolist (test incant-ert--ran)
    (if-let* ((parses (gethash test incant-ert--heard)))
        (puthash test (reverse parses) incant-ert--record)
      (remhash test incant-ert--record)))
  (let ((names (sort (seq-filter #'ert-test-boundp (hash-table-keys incant-ert--record))
                     (lambda (a b) (string< (symbol-name a) (symbol-name b))))))
    (with-temp-file incant-ert--file
      (insert ";; Incant's answers to the words each test parses, in order,\n"
              ";; written by INCANT_ERT=record (tools/compat.sh -record).\n")
      (let ((print-length nil) (print-level nil) (print-escape-newlines t))
        (dolist (name names)
          (insert "(" (symbol-name name))
          (dolist (parse (gethash name incant-ert--record))
            (insert "\n ")
            (prin1 parse (current-buffer)))
          (insert ")\n"))))))

(defun incant-ert--test ()
  (or (and (ert-running-test) (ert-test-name (ert-running-test)))
      (error "incant-ert: words parsed outside a test")))

(defun incant-ert--recorded (test said)
  "The results the record holds for SAID, TEST's next parse."
  (let* ((parses (gethash test incant-ert--record))
         (n (length (gethash test incant-ert--heard)))
         (entry (nth n parses)))
    (unless (equal (seq-take entry 2) said)
      (error "incant-ert: %s's parse %d, %S, is not recorded (the record has %S); \
rerecord with tools/compat.sh -record" test (1+ n) said (seq-take entry 2)))
    (nth 2 entry)))

(defun incant-ert--parse (parse texts vocabulary &optional grammar)
  "PARSE's results for TEXTS in VOCABULARY, as INCANT_ERT says."
  (let* ((test (incant-ert--test))
         (said (list vocabulary texts))
         (results (pcase (incant-ert--mode)
                    ('replay (incant-ert--recorded test said))
                    ('check (let ((want (incant-ert--recorded test said))
                                  (got (funcall parse texts vocabulary grammar)))
                              (unless (equal want got)
                                (error "incant-ert: Incant parses %S in %s as %S, the record as %S"
                                       texts vocabulary got want))
                              got))
                    ('record (funcall parse texts vocabulary grammar)))))
    (push (append said (list results)) (gethash test incant-ert--heard))
    results))

(defun incant-ert--start-test (test &rest _)
  (remhash (ert-test-name test) incant-ert--heard)
  (push (ert-test-name test) incant-ert--ran))

(defun incant-ert-use (file)
  "Parse the words tests say as INCANT_ERT says, with FILE the record.
Unless INCANT_ERT is set, nothing may start Incant: `incant-program'
names no file."
  (setq incant-ert--file file
        incant-ert--record (incant-ert--read file))
  (if (eq (incant-ert--mode) 'replay)
      (setq incant-parse-program "/nonexistent/incant"
            incant-program "/nonexistent/incant")
    (setq incant-parse-program
          (or (getenv "INCANT_PROGRAM") (error "INCANT_ERT is set but INCANT_PROGRAM is not"))))
  (advice-add 'incant-parse--results :around #'incant-ert--parse)
  (advice-add 'ert-run-test :before #'incant-ert--start-test)
  (when (eq (incant-ert--mode) 'record)
    (add-hook 'kill-emacs-hook #'incant-ert--write)))

(provide 'incant-ert)
;;; incant-ert.el ends here
