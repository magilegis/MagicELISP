;;; magic-edits.el --- Turn local operations into one checked editor change -*- lexical-binding:t -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Keep assessment and effect separate. A plan records exactly what was
;; read, which action was chosen and which characters would change. A plan
;; is scoped to one original buffer. It never saves to disk.
;;; Code:
(require 'magic-objects)
(require 'kmacro)
(require 'subr-x)

(defvar magic-edits-events (make-ring 256)
  "Recent [stage wall-seconds Emacs-CPU-seconds completed] samples.")

(defmacro magic-edits--time (name &rest body)
  (declare (indent 1))
  (let ((wall (gensym)) (cpu (gensym)) (ok (gensym)))
    `(let ((,wall (current-time)) (,cpu (current-cpu-time)) ,ok)
       (unwind-protect (prog1 (progn ,@body) (setq ,ok t))
         (ring-insert magic-edits-events
                      (vector ,name (float-time (time-since ,wall))
                              (float-time (time-subtract (current-cpu-time) ,cpu))
                              (or ,ok :false)))))))

(defun magic-buffer-lines (&optional buffer)
  "Capture nonblank accessible lines in BUFFER without their line endings."
  (magic-edits--time 'lines
    (with-current-buffer (or buffer (current-buffer))
      (save-excursion
        (save-match-data
          (goto-char (point-min))
          (let (lines)
            (while (< (point) (point-max))
              (unless (looking-at-p "[ \t]*$")
                (push (magic-objects--span 'region (point) (line-end-position)) lines))
              (forward-line))
            (nreverse lines)))))))

(defun magic-edits--validate (objects)
  "Validate every span, including the ones a transformation will leave alone."
  (magic-edits--time 'validate
    (unless (consp objects) (user-error "Select at least one editable span"))
    (let ((source (magic-object-buffer (car objects))) end)
      (dolist (obj (sort (copy-sequence objects)
                         (lambda (a b) (< (magic-object-start a) (magic-object-start b)))))
        (magic-object-check obj)
        (let ((a (magic-object-start obj)) (b (magic-object-end obj)))
          (unless (and (eq (magic-object-buffer obj) source)
                       (memq (magic-object-kind obj) '(region defun org section))
                       (< a b) (or (not end) (<= end a))
                       (with-current-buffer source
                         (equal (buffer-substring-no-properties a b) (magic-object-text obj))))
            (user-error "Need distinct, unchanged, nonoverlapping spans in one buffer"))
          (setq end b)))
      source)))

(defun magic-edit-plan (objects transform)
  "Run TRANSFORM on every original object, returning a plan without writing it.
TRANSFORM receives a captured object. Return replacement Text or nil to
leave the span untouched. The function itself should be free of effects."
  (magic-edits--time 'plan
    (let* ((source (magic-edits--validate objects))
           (items
            (cl-loop for obj in objects for old = (magic-object-text obj)
                     for new = (magic-edits--time 'transform (funcall transform obj))
                     when (and new (not (stringp new))) do (user-error "Expected Text or nil")
                     collect (list :object obj :before old :after (if new (substring-no-properties new) old)
                                   :changed (and new (not (equal old new)))))))
      (magic-edits--validate objects)
      (list :buffer source :edits items
            :count (cl-count-if (lambda (x) (plist-get x :changed)) items)))))

(defun magic-apply-edits (plan)
  "Commit PLAN as one unsaved undo group, or roll back its buffer edits.
Only validated changes are written. Apply right to left so earlier
coordinates remain valid. Return refreshed objects in the caller's order."
  (magic-edits--time 'apply
    (mapc #'magic-object-check (plist-get plan :sources))
    (let* ((entries (plist-get plan :edits))
           (objects (mapcar (lambda (e) (plist-get e :object)) entries))
           (source (magic-edits--validate objects))
           (ordered (cl-stable-sort (copy-sequence entries) #'<
                                    :key (lambda (e) (magic-object-start (plist-get e :object)))))
           (offset 0) ranges changed)
      (unless (eq source (plist-get plan :buffer)) (user-error "Plan source changed"))
      (dolist (item ordered)
        (let* ((obj (plist-get item :object))
               (old (plist-get item :before)) (new (plist-get item :after))
               (pos (+ offset (magic-object-start obj))))
          (unless (and (stringp new) (equal (magic-object-text obj) old))
            (user-error "Plan has changed. Rebuild it"))
          (push (list item pos (+ pos (length new))) ranges)
          (unless (equal new old)
            (push item changed)
            (cl-incf offset (- (length new) (length old))))))
      (with-current-buffer source
        (let ((inhibit-read-only nil) (positions (make-hash-table :test 'eq)))
          (when (or buffer-read-only (eq buffer-undo-list t) (derived-mode-p 'special-mode 'dired-mode))
            (user-error "Need an editable buffer with undo enabled"))
          (when changed
            (barf-if-buffer-read-only)
            (undo-boundary)
            (save-excursion
              (atomic-change-group
                (dolist (item changed)
                  (let* ((obj (plist-get item :object)) (a (magic-object-start obj))
                         (b (magic-object-end obj)))
                    (unless (equal (buffer-substring-no-properties a b) (plist-get item :before))
                      (user-error "Edit hook changed a pending target"))
                    (goto-char a)
                    (delete-region a b)
                    (insert (substring-no-properties (plist-get item :after)))))
                (pcase-dolist (`(,item ,a ,b) ranges)
                  (unless (equal (buffer-substring-no-properties a b) (plist-get item :after))
                    (user-error "An edit changed another result")))))
            (deactivate-mark)
            (undo-boundary))
          (pcase-dolist (`(,item ,a ,b) ranges)
            (puthash item (magic-objects--span 'region a b) positions))
          (let ((result (list :status :ok :count (length changed) :plan plan
                              :objects (mapcar (lambda (item) (gethash item positions)) entries)
                              :summary (format "Changed %d of %d spans in %s · unsaved" (length changed)
                                               (length entries) (buffer-name source)))))
            (when-let ((after (plist-get plan :after-commit)))
              (funcall after result))
            result))))))

(defun magic-macro-call (action)
  "Run the user's ACTION in the current editor context.
A named action consults its current binding. Key sequences and keyboard
macros use ordinary Emacs execution. A plain zero-argument function may
itself be a Molecule or an editor command."
  (when (or defining-kbd-macro (and (symbolp action) (memq action '(nil t))))
    (user-error "Finish recording and choose a command first"))
  (cond ((or (vectorp action) (stringp action)) (execute-kbd-macro action))
        ((commandp action) (call-interactively action))
        ((functionp action) (funcall action))
        (t (user-error "Invalid macro action"))))

(defun magic-macro-at (object action)
  "Execute ACTION on the original checked OBJECT, with point at its start.
This is the live, single-target operation. The action may change editor
state or visit another buffer. It has all the effects of the actual command."
  (magic-object-check object)
  (switch-to-buffer (magic-object-buffer object))
  (magic-object-check object)
  (goto-char (magic-object-start object))
  (magic-edits--time 'live (magic-macro-call action)))

(defun magic-replay-on-copy (object action)
  "Exercise a text ACTION at the start of a copy of OBJECT and return Text.
A copy is useful for local text transformations. It does not sandbox Lisp
or commands. Only use actions intended to edit the current text. Commands
that need the original editor environment belong in `magic-macro-at'."
  (magic-edits--time 'replay
    (magic-object-check object)
    (let* ((mode (buffer-local-value 'major-mode (magic-object-buffer object)))
           (scratch (generate-new-buffer " *Magic edit rehearsal*"))
           (inhibit-redisplay t) (last-kbd-macro last-kbd-macro)
           (kill-ring (copy-sequence kill-ring))
           (kill-ring-yank-pointer kill-ring)
           (interprogram-cut-function nil) (interprogram-paste-function nil))
      (unwind-protect
          (save-window-excursion
            (save-current-buffer
              (switch-to-buffer scratch)
              (delay-mode-hooks (funcall mode))
              (insert (magic-object-text object))
              (buffer-enable-undo)
              (goto-char (point-min))
              (magic-macro-call action)
              (unless (and (eq scratch (current-buffer))
                           (eq scratch (window-buffer (selected-window))))
                (user-error "This command left the rehearsal buffer"))
              (save-restriction
                (widen)
                (buffer-substring-no-properties (point-min) (point-max)))))
        (when (buffer-live-p scratch)
          (with-current-buffer scratch (set-buffer-modified-p nil))
          (kill-buffer scratch))))))

(defun magic-apply-to-objects (objects action &optional plan-only)
  "Rehearse ACTION once per original span. Return PLAN-ONLY or commit together."
  (let ((plan (magic-edit-plan objects (lambda (o) (magic-replay-on-copy o action)))))
    (if plan-only plan (magic-apply-edits plan))))

(provide 'magic-edits)
;;; magic-edits.el ends here
