;;; voxmacs-history.el --- Voice undo and redo -*- lexical-binding: t -*-

;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Each voice command is one undo step in every buffer it touches, and
;; `voxmacs-undo' and `voxmacs-redo' replay those steps.  Commands may
;; arrive from a process filter, outside the command loop, so undo
;; boundaries are made here.

;;; Code:

(require 'cl-lib)

(declare-function multiple-cursors-mode "multiple-cursors-core")

(defvar voxmacs--history nil
  "Voice commands that can be undone, newest first, in every buffer.
Each entry is (WINDOW . CHANGES): the window selected before the
command, and for each buffer it touched (BUFFER UNDO-ENTRIES POINT MARK
MARK-ACTIVE BUFFER-WINDOW).")

(defvar voxmacs--redo nil
  "Voice commands `voxmacs-undo' undid, newest first, as in
`voxmacs--history', for `voxmacs-redo'.  A new voice command clears it.")

(defconst voxmacs--history-length 100)

(defvar-local voxmacs--tick nil
  "`buffer-chars-modified-tick' after the last voice edit or voice undo.")

(defvar voxmacs--recording nil
  "The `recursion-depth' at which `voxmacs--record-changes' makes what it
calls one voice command, so the edits in it are not voice commands of
their own; edits in a prompt it opens still are.")

(defvar voxmacs--replayed nil
  "Whether the voice command being recorded ran a voice undo or redo,
which is not a voice command of its own.")

(defun voxmacs--undoable (buffers fn)
  "Call FN as one undo step in each of BUFFERS, and remember it for voice
undo."
  (when-let* ((off (seq-find (lambda (b) (eq (buffer-local-value 'buffer-undo-list b) t)) buffers)))
    (user-error "undo is disabled in %s" (buffer-name off)))
  (let* ((window (selected-window))
         (states (mapcar #'voxmacs--cursor-state buffers))
         (group (mapcan (lambda (b) (with-current-buffer b (undo-boundary) (prepare-change-group)))
                        buffers))
         (heads (mapcar (lambda (b) (buffer-local-value 'buffer-undo-list b)) buffers))
         (ok nil))
    (unwind-protect
        (progn
          (activate-change-group group)
          (funcall fn)
          (setq ok t))
      (if ok (accept-change-group group) (cancel-change-group group)))
    (undo-amalgamate-change-group group)
    (unless (eql voxmacs--recording (recursion-depth))
      (voxmacs--remember window buffers heads states))))

(defun voxmacs--remember (window buffers heads states)
  "Remember a voice command that changed BUFFERS, whose undo lists were
HEADS and cursors STATES before it, with WINDOW selected."
  (push (cons window
              (cl-mapcar (lambda (buffer head state)
                           (with-current-buffer buffer
                             (prog1 (cons buffer (cons (voxmacs--entries-since head) state))
                               (undo-boundary)
                               (setq voxmacs--tick (buffer-chars-modified-tick)))))
                         buffers heads states))
        voxmacs--history)
  (setq voxmacs--redo nil)
  (voxmacs--trim 'voxmacs--history))

(defun voxmacs--edited-p (buffer)
  "Whether BUFFER holds text a voice command edits: not a minibuffer,
an internal buffer or a process's buffer, and with undo on."
  (not (or (minibufferp buffer)
           (string-prefix-p " " (buffer-name buffer))
           (get-buffer-process buffer)
           (eq (buffer-local-value 'buffer-undo-list buffer) t))))

(defun voxmacs--record-changes (fn)
  "Call FN, which may prompt or visit files, and remember what it changed
as one voice command."
  (let ((window (selected-window))
        (before (mapcan (lambda (b)
                          (when (voxmacs--edited-p b)
                            (with-current-buffer b
                              (undo-boundary)
                              (list (list b buffer-undo-list (buffer-chars-modified-tick)
                                          (voxmacs--cursor-state b))))))
                        (buffer-list)))
        (voxmacs--replayed nil)
        changed)
    (unwind-protect (let ((voxmacs--recording (recursion-depth))) (funcall fn))
      (dolist (buffer (buffer-list))
        (when (voxmacs--edited-p buffer)
          (pcase (assq buffer before)
            (`(,_ ,head ,tick ,state)
             (when (/= tick (buffer-chars-modified-tick buffer))
               (push (list buffer head state) changed)))
            ('nil
             (when (buffer-local-value 'buffer-undo-list buffer)
               (push (list buffer nil (voxmacs--cursor-state buffer)) changed))))))
      (when (and changed (not voxmacs--replayed))
        (setq changed (nreverse changed))
        (voxmacs--remember window (mapcar #'car changed) (mapcar #'cadr changed) (mapcar #'caddr changed))))))

(defun voxmacs--entries-since (head)
  "This buffer's undo entries added since HEAD, without boundaries."
  (cl-loop for tail on buffer-undo-list
           until (eq tail head)
           when (car tail) collect (car tail)))

(defun voxmacs--trim (stack)
  "Keep the newest `voxmacs--history-length' entries of STACK, a symbol."
  (when-let* ((cut (nthcdr (1- voxmacs--history-length) (symbol-value stack))))
    (setcdr cut nil)))

(defun voxmacs--cursor-state (buffer)
  "(POINT MARK MARK-ACTIVE WINDOW) of BUFFER, POINT as its window shows it."
  (with-current-buffer buffer
    (let ((window (get-buffer-window buffer)))
      (list (if window (window-point window) (point)) (copy-marker (mark t)) mark-active window))))

(defun voxmacs--replay (from to verb)
  "Undo the newest command on the stack FROM, in every buffer it changed,
and push what undoes that onto the stack TO.  VERB names it in messages."
  (let* ((changes (cdr (car (symbol-value from))))
         (edited (seq-filter (lambda (c) (nth 1 c)) changes)))
    (cond
     ((null (symbol-value from)) (user-error "nothing to %s" verb))
     ((seq-some (lambda (c) (not (buffer-live-p (car c)))) edited)
      (set from (cdr (symbol-value from)))
      (user-error "a buffer the last voice command changed was killed"))
     ((seq-some (lambda (c) (with-current-buffer (car c)
                              (/= voxmacs--tick (buffer-chars-modified-tick))))
                edited)
      (user-error "buffer was edited since the last voice command")))
    (let ((window (car (car (symbol-value from))))
          (selected (selected-window))
          inverse)
      (set from (cdr (symbol-value from)))
      (when (eql voxmacs--recording (recursion-depth)) (setq voxmacs--replayed t))
      (pcase-dolist (`(,buffer ,entries ,pt ,mk ,active ,buffer-window) changes)
        (when (buffer-live-p buffer)
          (with-current-buffer buffer
            (let ((state (voxmacs--cursor-state buffer))
                  (head buffer-undo-list))
              (voxmacs--restore entries pt mk active)
              (push (cons buffer (cons (voxmacs--entries-since head) state)) inverse))
            (when (and (window-live-p buffer-window) (eq (window-buffer buffer-window) buffer))
              (set-window-point buffer-window pt)))))
      (set to (cons (cons selected (nreverse inverse)) (symbol-value to)))
      (when (window-live-p window) (select-window window))
      (setq deactivate-mark nil))))

(defun voxmacs-undo ()
  "Undo the last voice command in every buffer it changed.
Refuse when one of them was edited since."
  (interactive)
  (voxmacs--replay 'voxmacs--history 'voxmacs--redo "undo"))

(defun voxmacs-redo ()
  "Redo what `voxmacs-undo' undid, until another voice command runs."
  (interactive)
  (voxmacs--replay 'voxmacs--redo 'voxmacs--history "redo"))

(defun voxmacs--restore (entries pt mk active)
  "Undo ENTRIES in this buffer and put point and mark back."
  (undo-boundary)
  (when entries
    (let ((undo-in-progress t))
      (primitive-undo 1 (copy-sequence entries))))
  (undo-boundary)
  (when (bound-and-true-p multiple-cursors-mode) (multiple-cursors-mode 0))
  (deactivate-mark)
  (set-marker (mark-marker) mk)
  (goto-char pt)
  (when active (activate-mark))
  (setq voxmacs--tick (buffer-chars-modified-tick)))

(provide 'voxmacs-history)
;;; voxmacs-history.el ends here
