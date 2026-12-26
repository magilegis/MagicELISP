;;; magic-objects.el --- Keep native sources beside frozen evidence -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

(require 'cl-lib)
(require 'dired)
(require 'eieio)
(require 'ring)
(require 'thingatpt)

(declare-function magit-section-ident "magit-section" (section))
(declare-function magit-section-at "magit-section" (&optional position))
(declare-function org-back-to-heading "org" (&optional invisible-ok))
(declare-function org-end-of-subtree "org" (&optional invisible-ok to-heading))

(cl-defstruct magic-object
  "Keep VALUE local.  Only LABEL and TEXT are intended as projections."
  kind label text value buffer tick start end revision origin)

(defvar magic-objects-events (make-ring 128)
  "Recent [stage wall-seconds Emacs-CPU-seconds completed] samples.
Inclusive, newest first via `ring-elements'.  No source contents recorded.")

(defmacro magic-objects--stage (stage &rest body)
  (declare (indent 1))
  (let ((wall (gensym)) (cpu (gensym)) (done (gensym)))
    `(let ((,wall (current-time)) (,cpu (current-cpu-time)) ,done)
       (unwind-protect
           (prog1 (progn ,@body) (setq ,done t))
         (ring-insert magic-objects-events
                      (vector ,stage (float-time (time-since ,wall))
                              (float-time (time-subtract (current-cpu-time) ,cpu))
                              ,done))))))

(defun magic-objects--capture (kind start end value label &optional revision)
  (make-magic-object
   :kind kind :label (truncate-string-to-width (substring-no-properties label)
                                                96 nil nil "…")
   :text (if (eq kind 'dired) (substring-no-properties value)
           (buffer-substring-no-properties start end))
   :value value :buffer (current-buffer) :tick (buffer-chars-modified-tick)
   :start start :end end :revision revision))

(defun magic-objects-buffer (&optional buffer)
  "Snapshot the accessible text of BUFFER, by default the current buffer."
  (magic-objects--stage 'buffer
    (with-current-buffer (or buffer (current-buffer))
      (magic-objects--capture 'buffer (point-min) (point-max)
                              (current-buffer) (buffer-name) (point)))))

(defun magic-objects-buffers (&optional buffers)
  "Snapshot BUFFERS in order.  Default to all non-internal live buffers."
  (magic-objects--stage 'buffers
    (mapcar #'magic-objects-buffer
            (or buffers (cl-remove-if (lambda (b) (string-prefix-p " " (buffer-name b)))
                                       (buffer-list))))))

(defun magic-objects--span (kind start end)
  (magic-objects--capture
   kind start end (copy-marker start)
   (format "%s:%d %s" (buffer-name) (line-number-at-pos start t)
           (save-excursion
             (goto-char start)
             (buffer-substring-no-properties start (min end (+ start 96) (line-end-position)))))))

(defun magic-objects-region (&optional buffer)
  "Capture the active, contiguous region in BUFFER."
  (magic-objects--stage 'region
    (with-current-buffer (or buffer (current-buffer))
      (unless (and (use-region-p) (not (region-noncontiguous-p)))
        (user-error "Select a contiguous region"))
      (magic-objects--span 'region (region-beginning) (region-end)))))

(defun magic-objects-defun (&optional buffer)
  "Capture the definition at point using BUFFER's mode conventions."
  (magic-objects--stage 'defun
    (with-current-buffer (or buffer (current-buffer))
      (save-excursion
        (let ((bounds (bounds-of-thing-at-point 'defun)))
          (unless bounds (user-error "No definition at point"))
          (magic-objects--span 'defun (car bounds) (cdr bounds)))))))

(defun magic-objects-org (&optional buffer)
  "Capture the enclosing Org subtree in BUFFER, including folded text."
  (magic-objects--stage 'org
    (with-current-buffer (or buffer (current-buffer))
      (unless (derived-mode-p 'org-mode) (user-error "Expected Org"))
      (save-excursion
        (org-back-to-heading t)
        (let ((start (point)))
          (org-end-of-subtree t t)
          (magic-objects--span 'org start (point)))))))

(defun magic-objects--headings ()
  "Find heading starts, tracking Markdown fences before the restriction."
  (let ((beg (point-min)) (end (point-max)) (org (derived-mode-p 'org-mode))
        fence starts)
    (save-restriction
      ;; Recover fence state even when narrowing starts inside a shell block.
      ;; Only headings and bodies inside the original restriction can escape.
      (widen)
      (narrow-to-region (point-min) end)
      (goto-char (if org beg (point-min)))
      (let ((regexp (if org "^\\*+ +.+$"
                      "^\\(?:#\\{1,6\\} +.+\\| \\{0,3\\}\\(`\\{3,\\}\\|~\\{3,\\}\\)\\(.*\\)\\)$")))
        (while (re-search-forward regexp nil t)
          (let ((start (match-beginning 0))
                (run (and (not org) (match-string-no-properties 1)))
                (tail (and (not org) (match-string-no-properties 2))))
            (cond
             (fence
              (when (and run (string-prefix-p fence run) (string-blank-p tail))
                (setq fence nil)))
             (run
              ;; A backtick fence cannot contain backticks in its info string.
              (unless (and (= (aref run 0) ?`) (string-search "`" tail))
                (setq fence run)))
             ((>= start beg) (push start starts)))))))
    (nreverse starts)))

(defun magic-buffer-sections (&optional buffer)
  "Capture nonempty sections of BUFFER in source order.
Use Org star headings in Org mode or Markdown ATX headings outside
backtick and tilde fences.  Keep the heading and body up to the next
heading of any depth.  Return nil for a document without candidates."
  (magic-objects--stage 'sections
    (with-current-buffer (or buffer (current-buffer))
      (save-excursion
        (save-match-data
          (cl-loop for (start next) on (magic-objects--stage 'headings (magic-objects--headings))
                   for end = (or next (point-max))
                   do (goto-char start)
                   for heading = (buffer-substring-no-properties start (line-end-position))
                   do (forward-line)
                   when (re-search-forward "[^[:space:]]" end t)
                   collect (magic-objects--stage 'section
                             (magic-objects--capture 'section start end (copy-marker start)
                                                     heading))))))))

(defun magic-objects--stat (path)
  (when (file-remote-p path) (user-error "Expected a local Dired entry"))
  (let ((attrs (file-attributes path)))
    (unless attrs (user-error "Dired entry no longer available"))
    (list (file-attribute-device-number attrs) (file-attribute-inode-number attrs)
          (file-attribute-size attrs) (file-attribute-modification-time attrs)
          (file-attribute-status-change-time attrs))))

(defun magic-objects--entry ()
  (magic-objects--stage 'entry
    (let ((path (dired-get-filename)))
      (magic-objects--capture 'dired (line-beginning-position) (line-end-position)
                              path (file-name-nondirectory path)
                              (magic-objects--stat path)))))

(defun magic-objects-dired (&optional buffer)
  "Return local Dired entries in display order, marked or else at point.
Both text and value are absolute paths.  File contents are never read."
  (magic-objects--stage 'dired
    (with-current-buffer (or buffer (current-buffer))
      (unless (derived-mode-p 'dired-mode) (user-error "Expected Dired"))
      (save-excursion
        (nreverse (dired-map-over-marks (magic-objects--entry) nil))))))

(defun magic-dired-files (&optional buffer)
  "Capture local Dired entries in BUFFER's restriction, excluding . and .."
  (magic-objects--stage 'dired-files
    (with-current-buffer (or buffer (current-buffer))
      (unless (derived-mode-p 'dired-mode) (user-error "Expected Dired"))
      (save-excursion
        (goto-char (point-min))
        (let (entries)
          (while (not (eobp))
            (when-let* ((name (dired-get-filename 'no-dir t))
                        ((not (member name '("." "..")))))
              (push (magic-objects--entry) entries))
            (forward-line))
          (nreverse entries))))))

(defun magic-object-file-text (object)
  "Explicitly read an unchanged, regular local Dired OBJECT as UTF-8.
This is an opt-in projection for e.g. magic-assess. The default is its path."
  (magic-objects--stage 'file-projection
    (unless (eq (magic-object-kind object) 'dired) (user-error "Expected a Dired object"))
    (let ((file (magic-object-value (magic-object-check object))))
      (when (or (file-remote-p file) (file-symlink-p file) (not (file-regular-p file)))
        (user-error "Select a regular local file, not a symbolic link"))
      (with-temp-buffer
        (set-buffer-multibyte nil)
        (let ((file-name-handler-alist nil)) (insert-file-contents-literally file))
        (let* ((raw (buffer-string))
               (text (decode-coding-string raw 'utf-8-unix)))
          (unless (and (not (string-match-p "[\0\x110000-\x3fffff]" text))
                       (equal raw (encode-coding-string text 'utf-8-unix)))
            (user-error "Expected UTF-8 source without NUL characters"))
          (magic-object-check object)
          text)))))

(defun magic-dired-mark (objects &optional unmark)
  "Mark OBJECTS together in their original Dired listing.
With UNMARK, remove ordinary marks.  Return fresh objects for just
the changed rows, suitable for reversing this operation.  Never
replace deletion flags, change other rows or perform file operations."
  (magic-objects--stage 'dired-mark
    (when objects
      (let ((buffer (magic-object-buffer (car objects))) changes)
        ;; Check every row before the first change invalidates their ticks.
        (dolist (obj objects)
          (unless (and (eq (magic-object-kind obj) 'dired)
                       (eq buffer (magic-object-buffer obj)))
            (user-error "Select entries from one Dired listing"))
          (magic-object-check obj)
          (with-current-buffer buffer
            (let* ((pos (magic-object-start obj)) (mark (char-after pos)))
              (unless (and (eq major-mode 'dired-mode)
                           (/= dired-marker-char dired-del-marker)
                           (memq mark (list ?\s dired-marker-char)))
                (user-error "Only ordinary Dired marks may be changed"))
              (when (= mark (if unmark dired-marker-char ?\s))
                (cl-pushnew pos changes)))))
        (with-current-buffer buffer
          (save-excursion
            (atomic-change-group
              (dolist (pos changes)
                (goto-char pos)
                (if unmark (dired-unmark 1) (dired-mark 1)))
              (mapcar (lambda (pos) (goto-char pos) (magic-objects--entry))
                      (nreverse changes)))))))))

(defun magic-objects-magit (&optional buffer)
  "Capture the real Magit section at point and its rendered text in BUFFER."
  (magic-objects--stage 'magit
    (with-current-buffer (or buffer (current-buffer))
      (unless (and (featurep 'magit-section) (derived-mode-p 'magit-section-mode))
        (user-error "Expected a Magit section buffer"))
      (let ((section (magit-section-at)))
        (unless section (user-error "No section at point"))
        (let ((start (+ 0 (oref section start))) (end (+ 0 (oref section end))))
          (unless (<= (point-min) start (point) end (point-max))
            (user-error "Section outside restriction"))
          (magic-objects--capture
           'magit start end section
           (save-excursion
             (goto-char start)
             (let ((file (and (eq (oref section type) 'hunk)
                              (alist-get 'file (magit-section-ident section)))))
               (format "%s %s"
                       (or file (oref section type))
                       (buffer-substring-no-properties
                        start (min end (+ start 96) (line-end-position))))))
           (point)))))))

(defun magic-magit-hunks (&optional buffer)
  "Collect already rendered Magit hunks in BUFFER, in display order.
Include folded hunks with materialized text.  Do not request more Git
output or capture partially narrowed sections."
  (magic-objects--stage 'magit-hunks
    (with-current-buffer (or buffer (current-buffer))
      (unless (and (featurep 'magit-section) (derived-mode-p 'magit-section-mode))
        (user-error "Expected a Magit section buffer"))
      (save-excursion
        (goto-char (point-min))
        (let (hunks)
          (while (not (eobp))
            (let ((section (magit-section-at)))
              (when (and section (eq (oref section type) 'hunk)
                         (= (point) (oref section start))
                         (<= (oref section end) (point-max)))
                (push (magic-objects-magit) hunks)))
            (goto-char (next-single-property-change (point) 'magit-section nil (point-max))))
          (nreverse hunks))))))

(defun magic-object-check (object)
  "Return OBJECT if its original source is unchanged and accessible."
  (magic-objects--stage 'check
    (let ((buffer (magic-object-buffer object)) (value (magic-object-value object))
          (start (magic-object-start object)) (end (magic-object-end object)))
      (unless (and (buffer-live-p buffer)
                   (with-current-buffer buffer
                     (and (= (magic-object-tick object) (buffer-chars-modified-tick))
                          (<= (point-min) start end (point-max))
                          (save-excursion
                            (goto-char start)
                            (pcase (magic-object-kind object)
                              ('buffer (eq value buffer))
                              ('dired
                               (and (derived-mode-p 'dired-mode)
                                    (equal value (dired-get-filename nil t))
                                    (equal (magic-object-revision object)
                                           (magic-objects--stat value))))
                              ('magit
                               (and (derived-mode-p 'magit-section-mode)
                                    (goto-char (magic-object-revision object))
                                    (eq value (magit-section-at))))
                              ((or 'region 'org 'defun 'section)
                               (and (eq (marker-buffer value) buffer)
                                    (= start (marker-position value)))))))))
        (user-error "Source changed, hidden or closed. Capture again"))
      object)))

(defun magic-object-visit (object)
  "Show OBJECT in its original buffer.  Never open a path from text."
  (magic-objects--stage 'visit
    (magic-object-check object)
    (pop-to-buffer (magic-object-buffer object))
    (magic-object-check object)
    (goto-char (if (memq (magic-object-kind object) '(buffer magit))
                   (magic-object-revision object) (magic-object-start object)))
    (when (eq (magic-object-kind object) 'dired) (dired-move-to-filename))
    object))

(defun magic-object-replace (object string)
  "Replace a checked region, defun, section or Org subtree with literal STRING.
Return a new span.  Require undo, respect read-only state and never save."
  (interactive (list (magic-objects-region) (read-string "Replace region with: ")))
  (magic-objects--stage 'replace
    (magic-object-check object)
    (unless (memq (magic-object-kind object) '(region defun org section))
      (user-error "Select an editable span"))
    (with-current-buffer (magic-object-buffer object)
      (let ((start (magic-object-start object)) (end (magic-object-end object))
            (inhibit-read-only nil))
        (when (or buffer-read-only (eq buffer-undo-list t)
                  (derived-mode-p 'special-mode 'dired-mode)
                  (not (equal (magic-object-text object)
                              (buffer-substring-no-properties start end))))
          (user-error "Expected unchanged, editable text with undo enabled"))
        (undo-boundary)
        (prog1
            (save-excursion
              (atomic-change-group
                (goto-char start)
                (delete-region start end)
                (insert (substring-no-properties string))
                (magic-objects--span 'region start (point))))
          (undo-boundary))))))

(provide 'magic-objects)
;;; magic-objects.el ends here
