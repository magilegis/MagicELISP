;;; magic-studio-compare.el --- Inspect exact Magic Text changes in memory -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

;; Each change is [old-start old-end new-start new-end].  Ranges are
;; zero-based and half-open.  Labels and values are data, never filenames.

(require 'cl-lib)
(require 'diff-mode)
(require 'subr-x)

(defvar magic-studio-compare-events nil
  "Newest first.  Vectors of stage, wall seconds, Emacs CPU seconds, success.
Outer timings include substeps.  No provider or external diff process runs.")

(defmacro magic-studio-compare--time (stage &rest body)
  (declare (indent 1))
  (let ((wall (gensym)) (cpu (gensym)) (ok (gensym)))
    `(let ((,wall (current-time)) (,cpu (current-cpu-time)) ,ok)
       (unwind-protect (prog1 (progn ,@body) (setq ,ok t))
         (push (vector ,stage (float-time (time-since ,wall))
                       (float-time (time-subtract (current-cpu-time) ,cpu))
                       (or ,ok :false))
               magic-studio-compare-events)))))

(defvar-local magic-studio-compare--texts nil)
(defvar-local magic-studio-compare--labels nil)
(defvar-local magic-studio-compare--changes nil)
(defvar-local magic-studio-compare--positions nil)
(defvar-local magic-studio-compare--side nil)
(defvar-local magic-studio-compare--coarse nil)

(defun magic-studio-compare--edits (old new &optional cost)
  "Collect Emacs's native in-memory character edits from OLD to NEW.
The edit log belongs to a transient non-file buffer.  Discard an unusable
log, including a comparison that ran past the native time bound."
  (catch 'alignment-limit
    (magic-studio-compare--time (if cost "native-line-alignment" "native-character-alignment")
      (with-temp-buffer
        (insert new)
        (let ((source (current-buffer)))
          (with-temp-buffer
            (insert old)
            (buffer-enable-undo)
            (let ((undo-limit most-positive-fixnum)
                  (undo-strong-limit most-positive-fixnum)
                  (undo-outer-limit nil)
                  (offset 0) ranges)
              ;; Emacs edits from the end.  Undo entries thus run in original
              ;; order.  Never trust that ordering without checking the gaps.
              (unless (replace-buffer-contents source 0.20 (or cost 800))
                ;; Record this attempt as incomplete before retrying on lines.
                (throw 'alignment-limit nil))
              (dolist (entry buffer-undo-list)
                (let (start (removed 0) (added 0))
                  (pcase entry
                    (`(,(and begin (pred integerp)) . ,(and end (pred integerp)))
                     (setq start (1- begin) added (- end begin)))
                    (`(,(and deleted (pred stringp)) . ,(and pos (pred integerp)))
                     (setq start (1- (abs pos)) removed (length deleted))))
                  (when start
                    (let ((at (+ start offset)))
                      (push (vector start (+ start removed) at (+ at added)) ranges)
                      (cl-incf offset (- added removed))))))
              (nreverse ranges))))))))

(defun magic-studio-compare--verified (old new ranges)
  "Every unchanged gap, including the suffix, must agree exactly."
  (magic-studio-compare--time "verify-alignment"
    (let ((a 0) (b 0))
      (and (cl-every
            (lambda (r)
              (and (<= a (aref r 0) (aref r 1) (length old))
                   (<= b (aref r 2) (aref r 3) (length new))
                   (eq t (compare-strings old a (aref r 0) new b (aref r 2)))
                   (setq a (aref r 1) b (aref r 3))))
            ranges)
           (eq t (compare-strings old a nil new b nil))))))

(defun magic-studio-compare--group (ranges gap)
  "Group changes in RANGES separated by at most GAP equal characters."
  (let (result)
    (dolist (r ranges)
      (let ((prev (car result)))
        (if (and prev (<= (- (aref r 0) (aref prev 1)) gap))
            (progn (aset prev 1 (aref r 1)) (aset prev 3 (aref r 3)))
          (push (copy-sequence r) result))))
    (nreverse result)))

(defun magic-studio-compare--trim (old new a b c d)
  "Remove identical prefix and suffix within OLD [A,B) and NEW [C,D)."
  (let ((comparison (compare-strings old a b new c d)))
    (unless (eq comparison t)
      (let ((common (1- (abs comparison))))
        (cl-incf a common)
        (cl-incf c common))
      (while (and (> b a) (> d c) (= (aref old (1- b)) (aref new (1- d))))
        (cl-decf b) (cl-decf d))
      (vector a b c d))))

(defun magic-studio-compare--lines (s table)
  "Encode S as exact line IDs and a vector of character boundaries.
The line terminator is part of each key in the shared TABLE."
  (let ((start 0) (bounds (list 0)) ids)
    (while (< start (length s))
      (let* ((lf (string-match "\n" s start))
             (end (if lf (1+ lf) (length s)))
             (line (substring s start end))
             (id (or (gethash line table)
                     (puthash line (+ 256 (hash-table-count table)) table))))
        (when (> id #x10ffff) (throw 'too-many-lines nil))
        (push id ids)
        (push end bounds)
        (setq start end)))
    (cons (concat (nreverse ids)) (vconcat (nreverse bounds)))))

(defun magic-studio-compare--line-ranges (old new)
  "Retry on lines when character alignment was too expensive."
  (magic-studio-compare--time "align-lines"
    (when (or (string-match-p "\n" old) (string-match-p "\n" new))
      (catch 'too-many-lines
        (let* ((table (make-hash-table :test 'equal))
               (left (magic-studio-compare--lines old table))
               (right (magic-studio-compare--lines new table))
               (edits (magic-studio-compare--edits (car left) (car right) 120)))
          (when (and edits (magic-studio-compare--verified (car left) (car right) edits))
            (cl-loop for r in (magic-studio-compare--group edits 0)
                     for delta = (magic-studio-compare--trim
                                  old new
                                  (aref (cdr left) (aref r 0)) (aref (cdr left) (aref r 1))
                                  (aref (cdr right) (aref r 2)) (aref (cdr right) (aref r 3)))
                     when delta collect delta)))))))

(defun magic-studio-compare--ranges (old new)
  (unless (equal old new)
    (let* ((edits (magic-studio-compare--edits old new))
           (groups (and edits (magic-studio-compare--verified old new edits)
                        (magic-studio-compare--group edits 12))))
      (if (and groups (<= (length groups) 500))
          groups
        (let ((lines (magic-studio-compare--line-ranges old new)))
          (if (and lines (<= (length lines) 500)
                   (magic-studio-compare--verified old new lines))
              (progn (setq magic-studio-compare--coarse 'lines) lines)
            (setq magic-studio-compare--coarse 'broad)
            (list (magic-studio-compare--trim old new 0 (length old) 0 (length new)))))))))

(defun magic-studio-compare--char (text offset)
  (if (= offset (length text)) "end of Text"
    (let ((ch (aref text offset)))
      (format "U+%04X %s" ch
              (or (pcase ch (?\n "LF") (?\t "TAB") (?\r "CR"))
                  (get-char-code-property ch 'name) "unnamed")))))

(defun magic-studio-compare--visible (s)
  "Make whitespace visible in a short context excerpt."
  (mapconcat (lambda (c)
               (pcase c
                 (?\s "·") (?\t "⇥") (?\n "↵") (?\r "␍")
                 (_ (if (memq (get-char-code-property c 'general-category)
                              '(Cc Cf Zl Zp Zs))
                        (format "⟨U+%04X⟩" c) (char-to-string c)))))
             s ""))

(defun magic-studio-compare--excerpt (s start end)
  (let ((show #'magic-studio-compare--visible))
    (cond ((= start end) "∅")
          ((<= (- end start) 144) (funcall show (substring s start end)))
          (t (concat (funcall show (substring s start (+ start 72)))
                     (format " … %d chars omitted … " (- end start 144))
                     (funcall show (substring s (- end 72) end)))))))

(defun magic-studio-compare--row (side range cursor)
  "Insert one SIDE of RANGE.  CURSOR tracks line starts for a linear scan."
  (let* ((s (aref magic-studio-compare--texts side))
         (start (aref range (* 2 side))) (end (aref range (1+ (* 2 side))))
         (face (if (zerop side) 'diff-removed 'diff-added))
         (strong (if (zerop side) 'diff-refine-removed 'diff-refine-added))
         (line (aref cursor 0)) (bol (aref cursor 1)) (next (aref cursor 2)))
    (while (and next (< next start))
      (cl-incf line)
      (setq bol (1+ next) next (string-match "\n" s bol)))
    (aset cursor 0 line) (aset cursor 1 bol) (aset cursor 2 next)
    (insert (propertize (if (zerop side) "− " "+ ") 'face face)
            (format "L%d C%d   [%d, %d)   %d chars   %s\n"
                    line (1+ (- start bol)) start end (- end start)
                    (if (= start end) "empty span" (magic-studio-compare--char s start)))
            "  "
            (propertize (magic-studio-compare--visible (substring s (max 0 (- start 36)) start))
                        'face 'shadow)
            (propertize (magic-studio-compare--excerpt s start end) 'face strong)
            (propertize (magic-studio-compare--visible
                         (substring s end (min (length s) (+ end 36)))) 'face 'shadow)
            "\n")))

(defun magic-studio-compare--summary ()
  (magic-studio-compare--time "summary"
    (let ((count (length magic-studio-compare--changes))
          (cursors (mapcar (lambda (s) (vector 1 0 (string-match "\n" s)))
                           magic-studio-compare--texts))
          positions)
      (insert (propertize (if (zerop count) "Identical Text"
                            (format "%d changed passage%s" count (if (= count 1) "" "s")))
                          'face 'bold)
              "\n\n")
      (dotimes (side 2)
        (let ((s (aref magic-studio-compare--texts side)))
          (insert (propertize (if (= side 0) "− " "+ ")
                              'face (if (= side 0) 'diff-removed 'diff-added))
                  (aref magic-studio-compare--labels side)
                  (format "    %d chars · %d UTF-8 bytes · %s\n"
                          (length s) (length (encode-coding-string s 'utf-8-unix))
                          (cond ((string-empty-p s) "empty")
                                ((string-suffix-p "\r\n" s) "ends CRLF")
                                ((string-suffix-p "\n" s) "ends LF")
                                (t "no final LF"))))))
      (when (> count 0)
        (insert "\n" (pcase magic-studio-compare--coarse
                       ('broad "Broad comparison · first through last difference\n")
                       ('lines "Changed lines grouped · shared ends trimmed\n")
                       (_ "Nearby edits grouped · up to 12 matching characters between edits\n"))
                "Lines and columns start at 1 · [start, end) counts characters from 0\n"
                "· space   ⇥ tab   ↵ LF   ␍ CR   ∅ empty   o / v inspect full Text\n")
        (cl-loop for change in magic-studio-compare--changes for i from 1 do
                 (insert "\n")
                 (push (point) positions)
                 (insert (propertize (format "Change %d of %d\n" i count) 'face 'bold))
                 (dotimes (side 2)
                   (magic-studio-compare--row side change (nth side cursors)))))
      (setq magic-studio-compare--positions (vconcat (nreverse positions)))
      (goto-char (point-min)))))

(defun magic-studio-compare--index ()
  (let ((i (1- (length magic-studio-compare--positions))))
    (while (and (>= i 0) (> (aref magic-studio-compare--positions i) (point)))
      (cl-decf i))
    i))

(defun magic-studio-compare-next (&optional backwards)
  "Visit the next changed passage, wrapping around.  With BACKWARDS, go back."
  (interactive "P")
  (let ((n (length magic-studio-compare--positions)))
    (when (zerop n) (user-error "The two texts are identical"))
    (let* ((i (magic-studio-compare--index))
           (next (mod (+ (if (and backwards (< i 0)) 0 i) (if backwards -1 1)) n)))
      (goto-char (aref magic-studio-compare--positions next))
      (message "Change %d of %d" (1+ next) n))))

(defun magic-studio-compare-previous ()
  "Visit the preceding changed passage."
  (interactive)
  (magic-studio-compare-next t))

(defun magic-studio-compare-describe ()
  "Describe the character at point in the full Text."
  (interactive)
  (unless magic-studio-compare--side (user-error "Open the full Text with o or v"))
  (let ((pos (1- (point))))
    (message "L%d C%d · offset %d · %s"
             (line-number-at-pos) (1+ (- (point) (line-beginning-position))) pos
             (magic-studio-compare--char (aref magic-studio-compare--texts
                                               magic-studio-compare--side) pos))))

(defun magic-studio-compare-quit ()
  "Discard this in-memory view and return to the previous buffer."
  (interactive)
  (quit-window t))

(defvar magic-studio-compare-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "n") #'magic-studio-compare-next)
    (define-key map (kbd "p") #'magic-studio-compare-previous)
    (define-key map (kbd "o") #'magic-studio-compare-old)
    (define-key map (kbd "v") #'magic-studio-compare-new)
    (define-key map (kbd "RET") #'magic-studio-compare-describe)
    (define-key map (kbd "q") #'magic-studio-compare-quit)
    map))

(define-derived-mode magic-studio-compare-mode special-mode "Magic Compare"
  "Inspect exact Text differences without inference.
Use n and p to visit changes.  Open the full original with o or the
current Text with v.  Press RET there for the character code at point.
The summary uses visible whitespace and may abbreviate long passages.
Full views retain the complete strings without normalization.
\\{magic-studio-compare-mode-map}"
  (setq-local buffer-auto-save-file-name nil
              buffer-offer-save nil
              header-line-format
              " n/p changes   o original   v current   RET character in full Text   q back")
  (visual-line-mode 1)
  (buffer-disable-undo))

(defun magic-studio-compare--full (side)
  (magic-studio-compare--time "full-text"
    (let* ((changes magic-studio-compare--changes)
           (texts magic-studio-compare--texts)
           (labels magic-studio-compare--labels)
           (index (max 0 (magic-studio-compare--index)))
           (buffer (generate-new-buffer "*Magic full Text*")))
      (with-current-buffer buffer
        (magic-studio-compare-mode)
        (let ((inhibit-read-only t) positions)
          (setq magic-studio-compare--side side
                magic-studio-compare--texts texts
                magic-studio-compare--labels labels
                magic-studio-compare--changes changes
                header-line-format
                (concat " " (replace-regexp-in-string "%" "%%" (aref labels side) t t)
                        "   n/p changes   RET character   q back"))
          (insert (aref texts side))
          (dolist (change changes)
            (let* ((start (1+ (aref change (* 2 side))))
                   (end (1+ (aref change (1+ (* 2 side)))))
                   (mark (make-overlay start end)))
              (push start positions)
              (if (= start end)
                  (overlay-put mark 'before-string (propertize "∅" 'face 'shadow))
                (overlay-put mark 'face (if (zerop side) 'diff-refine-removed 'diff-refine-added)))))
          (setq magic-studio-compare--positions (vconcat (nreverse positions)))
          (goto-char (if changes (aref magic-studio-compare--positions index) (point-min)))
          (set-buffer-modified-p nil)))
      (pop-to-buffer-same-window buffer))))

(defun magic-studio-compare-old ()
  "Open the original Text at this change."
  (interactive)
  (magic-studio-compare--full 0))

(defun magic-studio-compare-new ()
  "Open the current Text at this change."
  (interactive)
  (magic-studio-compare--full 1))

;;;###autoload
(defun magic-studio-compare-text (old new old-label new-label)
  "Show and return a local comparison of OLD and NEW.
OLD-LABEL and NEW-LABEL identify their sources.  Each argument must be a
string.  No Unicode, whitespace or final-newline normalization is applied."
  (magic-studio-compare--time "compare"
    (unless (cl-every #'stringp (list old new old-label new-label))
      (user-error "Comparison needs two Text strings and two labels"))
    (let ((buffer (generate-new-buffer "*Magic Text changes*")) ready)
      (unwind-protect
          (progn
            (with-current-buffer buffer
              (magic-studio-compare-mode)
              (setq magic-studio-compare--texts
                    (vector (substring-no-properties old) (substring-no-properties new))
                    magic-studio-compare--labels
                    (vector (substring-no-properties old-label) (substring-no-properties new-label)))
              (let ((inhibit-read-only t))
                (setq magic-studio-compare--changes
                      (magic-studio-compare--ranges (aref magic-studio-compare--texts 0)
                                                    (aref magic-studio-compare--texts 1)))
                (magic-studio-compare--summary)
                (set-buffer-modified-p nil)))
            (prog1 (pop-to-buffer-same-window buffer) (setq ready t)))
        (unless ready (kill-buffer buffer))))))

(provide 'magic-studio-compare)
;;; magic-studio-compare.el ends here
