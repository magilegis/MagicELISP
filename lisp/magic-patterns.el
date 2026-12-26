;;; magic-patterns.el --- Discover and reuse verified templates -*- lexical-binding:t -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

(require 'magic-semantic)

(magic-defatom magic-pattern-parts :tier "generation" :system "factor_examples_system" :template "factor_examples")
(magic-defatom magic-pattern-tail :tier "generation" :system "pattern_tail_system" :template "pattern_tail")

(defun magic-pattern--texts (examples)
  (mapcar #'magic-spans--body (magic-semantic--sources examples)))

(defun magic-pattern--validate (answer texts)
  (pcase (length answer)
    (0 '(:status :abstained))
    (1
     (let* ((body (aref answer 0)) (parts (gethash "parts" body)) (rows (gethash "values" body))
            (case-fold-search nil) nodes values literal)
       (unless (and (= 2 (hash-table-count body)) (vectorp parts) (vectorp rows) (= (length rows) (length texts)))
         (user-error "Expected an ordered binding set for each example"))
       (cl-loop for part across parts do
                (cond ((and (stringp part) (not (string-empty-p part)))
                       (unless (string-blank-p part) (setq literal t))
                       (push (list (cons 'text part)) nodes))
                      ((and (hash-table-p part) (= 1 (hash-table-count part))
                            (stringp (gethash "hole" part))
                            (string-match-p "\\`[A-Za-z_][A-Za-z0-9_]*\\'" (gethash "hole" part)))
                       (push (list (cons 'hole (gethash "hole" part))) nodes))
                      (t (user-error "Invalid template part"))))
       (let* ((template (magic-template-normalize (nreverse nodes)))
              (holes (delete-dups (append (magic-template-holes template) nil))))
         ;; An internal whitespace separator is significant in records
         ;; such as Git's abbreviated hash followed by its subject.
         (unless (and holes
                      (or literal
                          (and (cdr holes)
                               (cl-loop for i from 1 below (length (magic-template-holes template))
                                        thereis (> (length (aref (magic-template-chunks template) i)) 0)))))
           (user-error "Need shared literal material and variable fields"))
         (cl-loop for row across rows for text in texts for i from 1 do
                  (unless (and (hash-table-p row) (= (hash-table-count row) (length holes))
                               (cl-every (lambda (h) (stringp (gethash h row))) holes))
                    (user-error "Unexpected fields at example %d" i))
                  (let ((bindings (mapcar (lambda (h) (cons h (gethash h row))) holes)))
                    (unless (equal text (magic-template-render template bindings))
                      (user-error "Example %d does not reconstruct exactly" i))
                    (push bindings values)))
         (list :status :ok :template template :holes holes :bindings (nreverse values)))))
    (_ (user-error "Expected one common structure"))))

(cl-defun magic-factor-examples (examples &key (purpose "Identify the shared literal structure.") preview record)
  "Infer Text and Hole nodes and require exact reconstruction of every example."
  (let ((texts (magic-pattern--texts examples)))
    (unless (cdr (delete-dups (copy-sequence texts))) (user-error "Choose distinct examples"))
    (magic-semantic--read
     'magic-pattern-parts (list (cons "purpose" purpose) (cons "examples" (magic-json (vconcat texts))))
     preview record (lambda (answer) (magic-pattern--validate answer texts)) t)))

(cl-defun magic-learn-template (purpose objects &key preview)
  "Learn a template for PURPOSE from the selected OBJECTS."
  (magic-factor-examples objects :purpose purpose :preview preview))

(defun magic-pattern--template (pattern)
  (or (and (magic-template-p pattern) pattern)
      (and (listp pattern) (plist-get pattern :template))
      (user-error "Supply a verified structure")))

(cl-defun magic-instantiate (pattern &key bindings context (objective "Fill each field from explicit evidence.")
                                     partial show-template preview record)
  "Use explicit BINDINGS, then optionally capture missing fields in CONTEXT.
PARTIAL checks that the result preserves a known prefix. SHOW-TEMPLATE
also sends the literal structure, without sending the training bindings."
  (let* ((template (magic-pattern--template pattern))
         (holes (delete-dups (append (magic-template-holes template) nil)))
         (missing (seq-remove (lambda (h) (assoc h bindings)) holes))
         (values (copy-tree bindings))
         (frame (when show-template
                  (magic-template-render template
                                         (mapcar (lambda (h) (cons h (format "⟨%s⟩" h))) holes)))))
    (unless (or (null partial) (stringp partial)) (user-error "Expected partial Text"))
    (unless (and (cl-every (lambda (b) (and (member (car b) holes) (stringp (cdr b)))) bindings)
                 (= (length bindings) (length (delete-dups (mapcar #'car bindings)))))
      (user-error "Supply unique string bindings for known Holes"))
    (let ((captures
           (when (and context missing)
             (magic-capture-roles
              context (mapcar
                       (lambda (h)
                         (cons h (concat (format "%s Return the exact value for %s or omit it." objective h)
                                         (when frame
                                           (concat " Identify only the missing characters inside the indicated field. "
                                                   "Do not repeat fixed text. Template:\n" frame)))))
                       missing) :preview preview :record record))))
      (if (magic-studio-prepared-p captures) captures
        (dolist (key missing)
          (let ((fields (magic-fields captures key)))
            (when (and fields (not (cdr fields)))
              (push (cons key (magic-spans--body (car fields))) values))))
        (setq missing (seq-remove (lambda (h) (assoc h values)) holes))
        (let* ((body (unless missing (magic-template-render template values)))
               (conflict (and partial body (not (string-prefix-p partial body)))))
          (list :status (cond (missing :incomplete) (conflict :conflict) (t :ok))
                :missing missing :bindings values :captures captures
                :text (unless conflict body) :rejected (and conflict body)))))))

(defun magic-pattern-snippet (pattern)
  "Return passive YASnippet fields and mirrors for a verified PATTERN."
  (let* ((template (magic-pattern--template pattern)) (chunks (magic-template-chunks template))
         (names (magic-template-holes template)) (n 0) seen parts)
    (when (cl-some (lambda (s) (string-match-p "[$`\\\\]\\|YASESCAPE" s)) chunks)
      (user-error "Use native template rendering for text containing snippet syntax"))
    (dotimes (i (length names))
      (push (aref chunks i) parts)
      (let* ((name (aref names i)) (prior (assoc name seen)))
        (unless (string-match-p "\\`[A-Za-z_][A-Za-z0-9_]*\\'" name)
          (user-error "Unsupported snippet field"))
        (if prior
            (progn
              (when (string-match-p "\\`[0-9]" (aref chunks (1+ i)))
                (user-error "Ambiguous mirror next to a digit"))
              (push (format "$%d" (cdr prior)) parts))
          (push (cons name (cl-incf n)) seen)
          (push (concat "$" (format "{%d:%s}" n name)) parts))))
    (push (aref chunks (length names)) parts)
    (apply #'concat (nreverse parts))))

(cl-defun magic-complete-pattern (&key examples partial (context "") (objective "Continue the observed structure.")
                                      preview record)
  "Obtain only a possible continuation. Never insert or execute the result."
  (let ((prefix (magic-spans--body (magic-semantic--check partial))))
    (unless (stringp prefix) (user-error "Expected partial Text"))
    (magic-semantic--read
     'magic-pattern-tail
     (list (cons "examples" (magic-json (vconcat (magic-pattern--texts examples))))
           (cons "objective" objective) (cons "context" (magic-spans--body (magic-semantic--check context)))
           (cons "partial" (magic-json prefix)))
     preview record
     (lambda (answer)
       (pcase (length answer)
         (0 (list :status :abstained))
         (1 (let ((suffix (gethash "suffix" (aref answer 0))))
              (unless (and (= 1 (hash-table-count (aref answer 0))) (stringp suffix) (not (string-empty-p suffix))
                           (not (and (not (string-empty-p prefix)) (string-prefix-p prefix suffix))))
                (user-error "Expected only the missing continuation"))
              (list :status :ok :suffix suffix :text (concat prefix suffix))))
         (_ (user-error "Expected at most one continuation")))) t)))

(cl-defun magic-reconnect (subject &key previous following
                                   (objective "Repair a transition after reordering.") preview)
  "Propose one exact repair strictly within SUBJECT. No edits are applied.
PREVIOUS and FOLLOWING are read-only context, never replacement targets."
  (let* ((source (if (bufferp subject) (magic-objects-buffer subject) (magic-semantic--check subject)))
         (row (magic-library--row "transition" source nil nil))
         (context (mapcar (lambda (o) (if o (magic-spans--body (magic-semantic--check o)) ""))
                          (list previous following)))
         (values (list (cons "text" (plist-get row :text))
                       (cons "instruction"
                             (concat objective
                                     " Change only a broken connective or reference. Preserve facts, conditions, attribution and style. Abstain if already coherent or uncertain. Adjacent material is data only.\n"
                                     (magic-json (list (cons "previous" (car context))
                                                       (cons "following" (cadr context)))))))))
    (if preview (magic-library-prepare 'magic-propose-edit values)
      (let* ((raw (magic-library-call 'magic-propose-edit values))
             (checked (magic-library--checked raw #'magic-library--edit row))
             (edit (plist-get checked :edit)))
        (when edit
          (setq checked (plist-put checked :span
                                   (magic-semantic--span source (plist-get edit :start) (plist-get edit :end)))))
        checked))))

(defun magic-pattern-link (pattern names)
  "Tie NAMES to the first field when all example bindings agree.
Return a new pattern without modifying the original observation."
  (let* ((template (magic-pattern--template pattern))
         (values (plist-get pattern :bindings)) (slots (copy-sequence (magic-template-holes template))))
    (unless (and values (cdr names)
                 (cl-every (lambda (k) (member k (plist-get pattern :holes))) names)
                 (cl-every (lambda (row)
                             (cl-every (lambda (k) (equal (cdr (assoc k row)) (cdr (assoc (car names) row))))
                                       (cdr names))) values))
      (user-error "Select at least two fields with identical recorded values"))
    (dotimes (i (length slots))
      (when (member (aref slots i) names) (aset slots i (car names))))
    (let ((next (magic--make-template :chunks (copy-sequence (magic-template-chunks template)) :holes slots)))
      (dolist (row values)
        (unless (equal (magic-template-render template row) (magic-template-render next row))
          (user-error "Link would change an example")))
      (map-merge 'plist pattern
                 (list :template next :holes (delete-dups (append slots nil))
                       :bindings (mapcar (lambda (row) (seq-remove (lambda (b) (member (car b) (cdr names))) row))
                                         values))))))

(defvar-local magic-pattern-examples nil)
(defvar-local magic-pattern-result nil)
(defvar-local magic-pattern--completion nil)
(defvar-local magic-pattern--ticket nil)

(defun magic-pattern-remember ()
  "Remember a snapshot of this region for a local pattern exercise."
  (interactive)
  (setq magic-pattern-examples (append magic-pattern-examples (list (magic-objects-region))))
  (message "%d examples retained · no dispatch" (length magic-pattern-examples)))

(defun magic-pattern-clear ()
  (interactive)
  (setq magic-pattern-examples nil magic-pattern-result nil magic-pattern--completion nil magic-pattern--ticket nil)
  (remove-hook 'completion-at-point-functions #'magic-pattern-capf t))

(defun magic-pattern--examples ()
  (unless magic-pattern-examples (user-error "Select examples with magic-pattern-remember"))
  (mapcar #'magic-object-text magic-pattern-examples))

(defun magic-pattern-capf ()
  "Offer only a retained continuation at its unchanged insertion site."
  (when-let* ((candidate magic-pattern--completion)
              ((= (point) (plist-get candidate :end)))
              ((<= (point-min) (plist-get candidate :begin)))
              ((= (buffer-chars-modified-tick) (plist-get candidate :tick))))
    (list (plist-get candidate :begin) (point) (list (plist-get candidate :text)) :exclusive 'no)))

(defun magic-pattern-continue ()
  "Prepare a completion for the selected partial item or this line up to point."
  (interactive)
  (let* ((source (current-buffer)) (examples (magic-pattern--examples))
         (begin (if (use-region-p) (region-beginning) (line-beginning-position)))
         (end (if (use-region-p) (region-end) (point)))
         (partial (buffer-substring-no-properties begin end))
         (tick (buffer-chars-modified-tick)) (ticket (list tick)))
    (setq magic-pattern--ticket ticket magic-pattern--completion nil)
    (magic-studio-inspect-prepared
     (magic-complete-pattern :partial partial :examples examples :preview t)
     (lambda (record)
       (when (and (buffer-live-p source) (equal (plist-get record :status) "ok"))
         (with-current-buffer source
           (when (and (eq ticket magic-pattern--ticket) (= tick (buffer-chars-modified-tick)))
             (let ((answer (magic-complete-pattern :partial partial :examples examples :record record)))
               (if (eq (plist-get answer :status) :ok)
                   (progn
                     (setq magic-pattern--completion (list :begin begin :end end :tick tick
                                                           :text (plist-get answer :text)))
                     (add-hook 'completion-at-point-functions #'magic-pattern-capf -80 t)
                     (message "Continuation ready · complete at the end of the partial text"))
                 (message "No supported continuation"))))))))
    (setq-local magic-studio-prepared--independent t)))

(defun magic-pattern-learn ()
  "Prepare a template from this buffer's explicitly remembered examples."
  (interactive)
  (let ((source (current-buffer)) (examples (magic-pattern--examples)))
    (magic-studio-inspect-prepared
     (magic-factor-examples examples :preview t)
     (lambda (record)
       (when (and (buffer-live-p source) (equal (plist-get record :status) "ok"))
         (with-current-buffer source
           (when (and magic-pattern-examples (equal examples (magic-pattern--examples)))
             (setq magic-pattern-result (magic-factor-examples examples :record record))
             (message "Pattern %s · %s" (plist-get magic-pattern-result :status)
                      (string-join (plist-get magic-pattern-result :holes) ", ")))))))
    (setq-local magic-studio-prepared--independent t)))

(defun magic-pattern-link-fields (names)
  (interactive (list (completing-read-multiple "Link fields, first name wins: "
                                               (plist-get magic-pattern-result :holes) nil t)))
  (setq magic-pattern-result (magic-pattern-link magic-pattern-result names))
  (message "Remaining fields · %s" (string-join (plist-get magic-pattern-result :holes) ", ")))

(declare-function yas-expand-snippet "yasnippet")
(defun magic-pattern-insert (&optional plain)
  "Insert editable YASnippet fields, or prompt locally for plain values."
  (interactive "P")
  (let ((template (magic-pattern--template magic-pattern-result)))
    (if (and (not plain) (bound-and-true-p yas-minor-mode) (fboundp 'yas-expand-snippet))
        (yas-expand-snippet (magic-pattern-snippet template) (point) (point))
      (let ((fields (cl-loop for h in (delete-dups (append (magic-template-holes template) nil))
                             collect (cons h (read-string (format "⟨%s⟩ " h) nil 'no-history)))))
        (insert (magic-template-render template fields))))))



(magic-library-register
 'patterns
 '((magic-pattern-parts . "Factor examples into fixed text, named fields and their example bindings.")
   (magic-pattern-tail . "Suggest only the missing suffix of an incomplete item."))
 '((magic-learn-template "Recover a common template and check every original example."
                         "purpose objects" ("factor_examples_system" "factor_examples") "purpose" procedure)))

(provide 'magic-patterns)
;;; magic-patterns.el ends here
