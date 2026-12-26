;;; magic-values.el --- Name and reuse values in a Magic session -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Retain native objects by identity.  Live entries run only on explicit
;; recall.  The table and its reuse commands look at the last value.
;;; Code:
(require 'magic-repl)
(require 'tabulated-list)

(cl-defstruct magic-values--item origin value thunk ready running)

(defun magic-values--table ()
  (magic-repl--session-values (magic-repl--session)))

(defun magic-values--name (name)
  (unless (and (stringp name) (not (string-blank-p name))
               (not (string-match-p "[[:cntrl:]]" name)))
    (user-error "Choose a nonempty single-line name"))
  (substring-no-properties name))

(defun magic-values--lookup (name)
  (or (gethash (magic-values--name name) (magic-values--table))
      (user-error "Unknown value %s in this session" name)))

(defun magic-values--put (name origin value thunk)
  (magic-repl--time 'keep
    (let ((key (magic-values--name name)) (table (magic-values--table)))
      (when (gethash key table) (user-error "Name already in use: %s" key))
      (unless (stringp origin) (user-error "Supply a Text origin"))
      (puthash key (make-magic-values--item :origin (substring-no-properties origin)
                                           :value value :thunk thunk :ready (null thunk)) table))))

;;;###autoload
(defun magic-keep (name value &optional origin)
  "Keep VALUE itself under a new NAME in this session and return it.
ORIGIN is an optional short description.  No copy or serialization."
  (magic-values--put name (or origin "Lisp") value nil)
  value)

;;;###autoload
(defun magic-keep-live (name thunk &optional origin)
  "Keep a zero-argument Lisp THUNK with optional ORIGIN.  Return NAME.
Each explicit `magic-recall' runs it.  Listing and inspection never do."
  (unless (functionp thunk) (user-error "Supply a callable Lisp function"))
  (magic-values--put name (or origin "Lisp function") nil thunk)
  name)

;;;###autoload
(defun magic-recall (name)
  "Retrieve NAME, recomputing it only when explicitly kept live.
A failed computation leaves the previous successful value intact."
  (magic-repl--time 'recall
    (let* ((item (magic-values--lookup name))
           (thunk (magic-values--item-thunk item)))
      (when thunk
        (when (magic-values--item-running item) (user-error "Recursive recall of %s" name))
        (setf (magic-values--item-running item) t)
        (unwind-protect
            (let ((value (magic-repl--time 'live-value
                           (if magic-repl--evaluating (funcall thunk)
                             (magic-repl--run (magic-repl--session) thunk)))))
              (setf (magic-values--item-value item) value (magic-values--item-ready item) t))
          (setf (magic-values--item-running item) nil)))
      (magic-values--item-value item))))

(defun magic-values--stored (name)
  (let ((item (magic-values--lookup name)))
    (unless (magic-values--item-ready item)
      (user-error "No computed value yet. Press e to run the live function"))
    (magic-values--item-value item)))

(defun magic-values--here ()
  (or (tabulated-list-get-id) (user-error "Move to a named value first")))

(defun magic-values--refresh-here (&optional name)
  (when (derived-mode-p 'magic-values-mode) (magic-values-refresh name)))

;;;###autoload
(defun magic-values-freeze (name)
  "Keep NAME's last successful value and detach its live function.
This does not run the function or deep-copy the result."
  (interactive (list (magic-values--here)))
  (magic-repl--time 'freeze
    (let* ((item (magic-values--lookup name)) (value (magic-values--stored name)))
      (when (magic-values--item-running item) (user-error "A computation is in progress"))
      (setf (magic-values--item-thunk item) nil)
      (magic-values--refresh-here name)
      value)))

(defun magic-values--last-lisp (session)
  (let ((peer (magic-repl--session-lisp session)))
    (unless (and (buffer-live-p peer)
                 (with-current-buffer peer (not (ring-empty-p comint-input-ring))))
      (user-error "Evaluate a form in the Lisp REPL first"))
    (buffer-local-value '* peer)))

;;;###autoload
(defun magic-values-keep (name source)
  "Keep SOURCE under NAME in this Magic session.
Choose lisp, objects, result, answer, prepared or source."
  (interactive
   (list (read-string "New name: " nil 'no-history)
         (intern (completing-read "Keep: " '("lisp" "objects" "result" "answer" "prepared" "source")
                                  nil t nil 'no-history))))
  (let* ((s (magic-repl--session))
         (value
          (pcase source
            ('lisp (magic-values--last-lisp s))
            ('objects (or (magic-repl--input-objects (magic-repl--session-input s))
                          (user-error "Capture objects first")))
            ('result (unless (magic-repl--session-result-set s) (user-error "No prompt result yet"))
                     (magic-repl--session-result s))
            ('answer (or (magic-repl--session-answer s) (user-error "No answer yet")))
            ('prepared (or (magic-repl--session-prepared s) (user-error "Prepare a request first")))
            ('source (or (magic-repl--session-source s) (user-error "No source buffer")))
            (_ (user-error "Choose an existing session value")))))
    (magic-keep name value (if (eq source 'lisp) "IELM *" (format "*%s*" source)))
    (magic-values--refresh-here name)
    value))

(defun magic-values-evaluate (name)
  "Explicitly run the live function for NAME and retain its result."
  (interactive (list (magic-values--here)))
  (unless (magic-values--item-thunk (magic-values--lookup name))
    (user-error "This is a kept value, with no live function"))
  (when (yes-or-no-p (format "Run Lisp for %s now? It may have effects or invoke a provider. " name))
    (prog1 (magic-recall name) (magic-values--refresh-here name))))

(defun magic-values-rename (name new)
  "Move NAME to a new key NEW, preserving its value and computation."
  (interactive (list (magic-values--here) (read-string "New name: " nil 'no-history)))
  (magic-repl--time 'rename-value
    (let ((table (magic-values--table)) (item (magic-values--lookup name))
          (key (magic-values--name new)))
      (when (gethash key table) (user-error "Name already in use: %s" key))
      (puthash key item table)
      (remhash name table)
      (magic-values--refresh-here key))))

(defun magic-values-delete (name)
  "Remove NAME from this session.  Leave the original object alone."
  (interactive (list (magic-values--here)))
  (magic-repl--time 'forget-value
    (magic-values--lookup name)
    (when (or (not (called-interactively-p 'interactive))
              (yes-or-no-p (format "Forget %s in this session? " name)))
      (remhash name (magic-values--table))
      (magic-values--refresh-here))))

(defun magic-values-insert (name)
  "Insert a quoted retrieval expression for NAME in IELM without running it."
  (interactive (list (magic-values--here)))
  (magic-repl--time 'insert-recall
    (magic-values--lookup name)
    (let ((print-level nil) (print-length nil)
          (form (list 'magic-recall (magic-values--name name))))
      (magic-repl--lisp (magic-repl--session))
      (unless (comint-after-pmark-p) (goto-char (point-max)))
      (insert (prin1-to-string form)))))

(defun magic-values-bind (name hole)
  "Bind the stored Text or Magic object NAME to HOLE without recomputing."
  (interactive (list (magic-values--here) (magic-repl--read-slot)))
  (magic-repl--time 'bind-kept-value
    (prog1 (magic-repl-bind hole (magic-values--stored name))
      (magic-repl--prompt (magic-repl--session)))))

(defun magic-values-objects (name)
  "Reuse the stored Magic object or collection NAME without recomputing."
  (interactive (list (magic-values--here)))
  (magic-repl--time 'use-kept-objects
    (let ((value (magic-values--stored name)))
      (prog1 (magic-repl-set-objects
              (cond ((magic-object-p value) (list value))
                    ((vectorp value) (append value nil))
                    (t value)))
        (magic-repl--prompt (magic-repl--session))))))

(defun magic-values-inspect (name)
  "Inspect NAME's most recent value without running any live function."
  (interactive (list (magic-values--here)))
  (magic-repl--time 'inspect-kept-value
    (let ((value (magic-values--stored name)))
      (cond ((stringp value) (magic-studio-value-open name (substring-no-properties value)))
            ((magic-object-p value)
             (magic-studio-value-open name (magic-object-text value)
                                      (lambda () (magic-object-visit value))))
            ((magic-decision-p value)
             (magic-studio-value-open name (magic-decision-text value)))
            ((magic-studio-prepared-p value) (magic-studio-inspect-prepared value))
            (t (let ((print-circle t) (print-level 8) (print-length 80))
                 (magic-studio-value-open name (prin1-to-string value))))))))

(defun magic-values--short (text)
  (truncate-string-to-width
   (replace-regexp-in-string "[[:cntrl:]]+" " "
                             (substring-no-properties text 0 (min 160 (length text)))) 64 nil nil "…"))

(defun magic-values--preview (value)
  ;; Do not invoke user printers or walk potentially cyclic collections.
  (cond ((magic-object-p value) (magic-object-label value))
        ((stringp value) (magic-values--short value))
        ((bufferp value) (or (buffer-name value) "closed buffer"))
        ((markerp value) (if (marker-buffer value)
                             (format "%s · %d" (buffer-name (marker-buffer value)) (marker-position value))
                           "detached marker"))
        ((hash-table-p value) (format "%d entries" (hash-table-count value)))
        ((magic-studio-prepared-p value) (magic-studio-prepared-name value))
        ((and (consp value) (magic-object-p (car value)))
         (concat "First · " (magic-object-label (car value))))
        ((consp value) (format "First · %s" (type-of (car value))))
        ((vectorp value) (format "%d elements" (length value)))
        ((or (symbolp value) (numberp value)) (format "%s" value))
        (t "RET to inspect")))

(defun magic-values-refresh (&optional focus)
  "Refresh this table without evaluating computations.  Keep FOCUS selected."
  (interactive)
  (magic-repl--time 'list-values
    (let ((table (magic-values--table)) (selected (or focus (tabulated-list-get-id))))
      (setq tabulated-list-entries
            (cl-loop for name in (sort (hash-table-keys table) #'string<)
                     for item = (gethash name table)
                     for value = (magic-values--item-value item)
                     for ready = (magic-values--item-ready item)
                     for live = (magic-values--item-thunk item)
                     collect (list name (vector name
                                                (if live (if ready "Live · last" "Live · new") "Kept")
                                                (if ready (symbol-name (type-of value)) "—")
                                                (magic-values--short (magic-values--item-origin item))
                                                (if ready (magic-values--short (magic-values--preview value))
                                                  "e runs the function")))))
      (tabulated-list-print)
      (goto-char (point-min))
      (when selected
        (while (and (not (eobp)) (not (equal (tabulated-list-get-id) selected))) (forward-line))
        (when (eobp) (goto-char (point-min)))))))

(defvar-keymap magic-values-mode-map
  :parent tabulated-list-mode-map
  "k" #'magic-values-keep "RET" #'magic-values-inspect
  "e" #'magic-values-evaluate "f" #'magic-values-freeze
  "i" #'magic-values-insert "b" #'magic-values-bind "o" #'magic-values-objects
  "r" #'magic-values-rename "d" #'magic-values-delete "g" #'magic-values-refresh)

(define-derived-mode magic-values-mode tabulated-list-mode "Magic Values"
  "Name and reuse Lisp values from one pair of Magic loops.
Live values run only via explicit recall or e.  f keeps the last result.
\\{magic-values-mode-map}"
  (setq-local tabulated-list-format
              [("Name" 20 t) ("Mode" 13 t) ("Type" 16 t) ("Origin" 16 t) ("Preview" 0 nil)]
              tabulated-list-padding 1 buffer-auto-save-file-name nil
              mode-line-process "  k keep   RET inspect   i insert   b bind   o objects   e run   f freeze")
  (tabulated-list-init-header)
  (buffer-disable-undo))

;;;###autoload
(defun magic-values ()
  "Open the session's named values.  No computation is run by browsing."
  (interactive)
  (let* ((s (magic-repl--session))
         (buffer (or (seq-find (lambda (buf)
                                 (with-current-buffer buf
                                   (and (derived-mode-p 'magic-values-mode) (eq magic-repl--session s))))
                               (buffer-list))
                     (generate-new-buffer "*Magic Values*"))))
    (with-current-buffer buffer
      (unless (derived-mode-p 'magic-values-mode) (magic-values-mode))
      (setq magic-repl--session s)
      (magic-values-refresh))
    (pop-to-buffer-same-window buffer)
    (when (zerop (buffer-size)) (message "Press k to name a session value, or use magic-keep in Lisp"))
    buffer))

(provide 'magic-values)
;;; magic-values.el ends here
