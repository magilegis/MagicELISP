;;; magic-studio-index.el --- Source locations for Magic -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Static reading only.  A reference is never proof of a runtime edge.
;; Emacs Lisp is read natively.
;;; Code:
(require 'cl-lib)
(require 'json)
(require 'subr-x)
(require 'elisp-mode)

(defgroup magic-studio nil "Read the parts of a Magic program together." :group 'tools)
(defconst magic-studio--lib
  (file-name-directory (or (locate-library "magic-studio-index.el")
                           load-file-name buffer-file-name)))

(defun magic-studio-helper-script (relative)
  "Resolve RELATIVE file for checkout or package layouts."
  (let* ((here magic-studio--lib)
         (candidates (list (expand-file-name relative here)
                           (expand-file-name (concat "../" relative) here))))
    (or (cl-find-if #'file-readable-p candidates)
        (car candidates))))
(defcustom magic-studio-template-roots nil
  "Additional local directories containing a templates/ subdirectory.
The program's own store comes first.  Fallback locations are displayed."
  :type '(repeat directory))
(defvar magic-studio-events nil
  "Recent timings, newest first.  No program text or model responses.")
(defmacro magic-studio--timed (stage &rest body)
  (declare (indent 1))
  (let ((wall (make-symbol "wall")) (cpu (make-symbol "cpu")) (ok (make-symbol "ok")))
    `(let ((,wall (current-time)) (,cpu (current-cpu-time)) ,ok)
       (unwind-protect (prog1 (progn ,@body) (setq ,ok t))
         (push (list :stage ,stage :wall (float-time (time-since ,wall))
                     :cpu (float-time (time-subtract (current-cpu-time) ,cpu))
                     :ok ,ok)
               magic-studio-events)))))

(defun magic-studio--source-ref (pos)
  "A reference to the source line at POS."
  (save-excursion
    (goto-char pos)
    (list :line (line-number-at-pos) :text (string-trim
          (buffer-substring-no-properties (line-beginning-position) (line-end-position))))))

;; The index has only a small, known set of fields.  Variable names are
;; carried as string keys in hash tables.
(defun magic-studio--map (object)
  (if (hash-table-p object) object
    (let ((h (make-hash-table :test 'equal)))
      (while object
        (puthash (substring (symbol-name (pop object)) 1) (pop object) h))
      h)))

(defun magic-studio--bare (s)
  (if (symbol-with-pos-p s) (bare-symbol s) s))

(defun magic-studio--plain (x)
  (cond ((symbol-with-pos-p x) (bare-symbol x))
        ((consp x)
         (let (result)
           (while (consp x)
             (push (magic-studio--plain (car x)) result)
             (setq x (cdr x)))
           (nconc (nreverse result) (magic-studio--plain x))))
        (t x)))

(defun magic-studio--describe (x)
  (let ((print-level nil) (print-length nil) (print-circle t))
    (prin1-to-string (magic-studio--plain x))))

(defun magic-studio--line (x)
  (when (symbol-with-pos-p x)
    (line-number-at-pos (symbol-with-pos-pos x))))

(defun magic-studio--operator (form)
  (when (consp form) (magic-studio--bare (car form))))

(defun magic-studio--end-line (form)
  (when (and (consp form) (symbol-with-pos-p (car form)))
    (save-excursion
      (goto-char (symbol-with-pos-pos (car form)))
      (condition-case nil
          (progn (backward-up-list) (forward-sexp) (line-number-at-pos))
        (scan-error (line-number-at-pos))))))

(defun magic-studio--read-forms ()
  (unless (fboundp 'read-positioning-symbols)
    (user-error "The Lisp reader needs Emacs with read-positioning-symbols"))
  (let ((read-circle nil) forms)
    (save-excursion
      (goto-char (point-min))
      (condition-case err
          (while (progn (forward-comment (point-max)) (not (eobp)))
            (push (read-positioning-symbols (current-buffer)) forms))
        (error (user-error "Cannot read Lisp near line %s (%s)"
                           (line-number-at-pos) (error-message-string err)))))
    (nreverse forms)))

(defun magic-studio--declarations (forms file)
  (cl-loop for f in forms
           when (and (eq (magic-studio--operator f) 'magic-defatom)
                     (symbolp (magic-studio--bare (nth 1 f))))
           collect
           (let* ((name (symbol-name (magic-studio--bare (nth 1 f))))
                  (props (magic-studio--plain (cddr f)))
                  (var (plist-get props :variants))
                  (defs (if (eq (car-safe var) 'quote) (cadr var) var))
                  (line (magic-studio--line (car f))))
             (list :name name :line line :end (magic-studio--end-line f)
                   :declaration line :decl-file file :role "declaration"
                   :kind "atom" :resolution "direct"
                   :template (or (plist-get props :template) name)
                   :tier (plist-get props :tier) :system (plist-get props :system)
                   :variants (when (proper-list-p defs)
                               (cl-loop for v in defs when (consp v)
                                        collect (cons :name (cons (format "%s" (car v)) (cdr v)))))
                   :parameters props))))

(defun magic-studio--declaration-files (forms file)
  "Find same-directory local features by literal require, without loading them."
  (let* ((dir (file-name-directory file))
         (dirs (list dir (expand-file-name "../lisp/" dir) magic-studio--lib))
         results)
    (dolist (f forms)
      (when (eq (magic-studio--operator f) 'require)
        (let* ((arg (magic-studio--plain (cadr f)))
               (name (when (and (eq (car-safe arg) 'quote) (symbolp (cadr arg)))
                       (symbol-name (cadr arg))))
               (path (and name (string-match-p "\\`[[:alnum:]_-]+\\'" name)
                          (cl-loop for base in dirs
                                   for p = (expand-file-name (concat name ".el") base)
                                   when (and (file-regular-p p) (not (file-symlink-p p)))
                                   return p))))
          (when (and path (not (equal file path)) (not (member path results)))
            (push path results)))))
    (nreverse results)))

(defun magic-studio--external-declarations (forms file)
  (cl-loop for path in (magic-studio--declaration-files forms file)
           append
           (with-temp-buffer
             (if-let ((buf (find-buffer-visiting path)))
                 (insert (with-current-buffer buf
                           (save-restriction
                             (widen)
                             (buffer-substring-no-properties (point-min) (point-max)))))
               (insert-file-contents path))
             (goto-char 1)
             (when (re-search-forward "^(magic-defatom\\_>" nil t)
               (with-syntax-table emacs-lisp-mode-syntax-table
                 (magic-studio--declarations (magic-studio--read-forms) path))))))

(defun magic-studio--refs (x)
  "Source symbols in X except literal quoted data."
  (let (found)
    (cl-labels ((visit (v)
                  (cond ((symbol-with-pos-p v) (push v found))
                        ((and (consp v) (not (eq (magic-studio--operator v) 'quote)))
                         (while (consp v) (visit (pop v)))))))
      (visit x))
    (nreverse found)))

(defun magic-studio--as-map (args)
  (let ((h (make-hash-table :test 'equal)))
    (while (consp args)
      (let ((key (magic-studio--bare (pop args))))
        (when (and (keywordp key) (consp args))
          (puthash (substring (symbol-name key) 1) (pop args) h))))
    h))

(defun magic-studio--lisp-calls (fun declarations)
  "Locate references in FUN.  Bindings are observations of syntax alone."
  (let ((function (symbol-name (magic-studio--bare (cadr fun))))
        (tokens (magic-studio--refs fun))
        calls
        (locals (make-hash-table :test 'eq)))
    (cl-labels
        ((def (sym)
           (and (symbolp sym)
                (cl-find (symbol-name sym) declarations :key (lambda (d) (plist-get d :name)) :test #'equal)))
         (ref (expr)
           (let ((s (if (consp expr) (car expr) expr)))
             (when (symbol-with-pos-p s)
               (append (magic-studio--source-ref (symbol-with-pos-pos s))
                       (list :end (or (magic-studio--end-line expr)
                                      (magic-studio--line s)))))))
         (walk (x target guards)
           (when (and (consp x) (proper-list-p x))
             (let* ((op (magic-studio--operator x))
                    (direct (def op))
                    (decision (memq op '(magic-decision-ask magic-decision-choose)))
                    (indirect
                     (cl-loop for arg in (cdr x)
                              when (and (eq (magic-studio--operator arg) 'function)
                                        (def (magic-studio--bare (cadr arg))))
                              return (def (magic-studio--bare (cadr arg)))))
                    (decl (or direct indirect (and decision (def 'magic-decision-atom))))
                    (line (magic-studio--line (car x))))
               (cond
                ((memq op '(quote function)) nil)
                ((and line (or decl decision))
                 (let* ((entry (copy-sequence
                                (or decl (list :name "magic-decision-atom" :kind "atom"
                                               :tier "decision" :template "decision_evidence"
                                               :system "decision_questions"))))
                        (bindings (cond
                                   (decision
                                    (let ((h (make-hash-table :test 'equal)))
                                      (puthash "questions" (if (eq op 'magic-decision-ask)
                                                               (nth 1 x) (list 'choice (nth 1 x) (nth 3 x))) h)
                                      (puthash "evidence" (nth 2 x) h) h))
                                   (direct (magic-studio--as-map (cdr x)))
                                   (t (magic-studio--as-map
                                       (cdr (cl-find-if (lambda (v) (eq (magic-studio--operator v) 'list))
                                                        (cdr x)))))))
                        (end (magic-studio--end-line x))
                        (origins (make-hash-table :test 'equal))
                        inputs consumers used-names)
                   (maphash
                    (lambda (key value)
                      (let* ((v (magic-studio--bare value))
                             (origin (or (and (symbolp v) (gethash v locals))
                                         (ref value))))
                        (mapc (lambda (s)
                                (push (symbol-name (bare-symbol s)) used-names)
                                (when-let ((source (gethash (bare-symbol s) locals)))
                                  (push source inputs))) (magic-studio--refs value))
                        (puthash key (or (plist-get origin :line) line) origins)
                        (puthash key (magic-studio--describe value) bindings)))
                    bindings)
                   (when (and target (symbolp target))
                     (dolist (s tokens)
                       (when (and (eq (bare-symbol s) target) (> (magic-studio--line s) end))
                         (push (magic-studio--source-ref (symbol-with-pos-pos s)) consumers))))
                   (dolist (pair (list (cons :role "call") (cons :function function)
                                       (cons :line line) (cons :end end)
                                       (cons :bindings bindings) (cons :origins origins)
                                       (cons :inputs (nreverse (delete-dups inputs)))
                                       (cons :guards (reverse guards))
                                       (cons :consumers (nreverse (delete-dups consumers)))
                                       (cons :expression (magic-studio--describe x))
                                       (cons :resolution (if direct "direct" "inferred"))
                                       (cons :used-names (delete-dups used-names))
                                       (cons :wrapper (unless direct (format "%s" op)))
                                       (cons :result (and target (symbol-name target)))))
                     (setq entry (plist-put entry (car pair) (cdr pair))))
                   (push entry calls)
                   (dolist (sub (cdr x)) (walk sub nil guards))))
                ((memq op '(let let* when-let when-let* if-let if-let* pcase-let pcase-let*))
                 (let ((prior (copy-hash-table locals)))
                   (when (proper-list-p (cadr x))
                     (dolist (pair (cadr x))
                       (when (consp pair)
                         (let ((key (magic-studio--bare (car pair))))
                           (walk (cadr pair) (and (symbolp key) key) guards)
                           (when (symbolp key) (puthash key (ref pair) locals))))))
                   (dolist (sub (cddr x)) (walk sub target guards))
                   (setq locals prior)))
                ((memq op '(setq setq-local))
                 (let ((pairs (cdr x)))
                   (while (consp pairs)
                     (let ((v (pop pairs))) (walk (pop pairs) (magic-studio--bare v) guards)))))
                (t
                 (let ((branch (and (memq op '(when unless if while and or cond)) (ref x))))
                   (dolist (sub (if (symbolp op) (cdr x) x))
                     (walk sub target (if branch (cons branch guards) guards))))))))))
      (dolist (form (cdddr fun)) (walk form nil nil)))
    (nreverse calls)))

(defun magic-studio--lisp-links (ops)
  "Trace name use from an assignment into another site's actual binding.
A name can be rebound or mutated. These links only describe source."
  (let (links)
    (dolist (from ops)
      (let ((result (plist-get from :result)))
        (when (and result (not (member result '("_" "nil"))))
          (dolist (to ops)
            (when (and (equal (plist-get from :function) (plist-get to :function))
                       (< (plist-get from :end) (plist-get to :line))
                       (member result (plist-get to :used-names)))
              (push (list :from (plist-get from :line) :to (plist-get to :line)
                          :via result) links))))))
    (nreverse links)))

(defun magic-studio--lisp-prompt-spans (forms)
  "Find direct literal arguments to typed question constructors."
  (let (spans)
    (dolist (form forms)
      (dolist (token (magic-studio--refs form))
        (when (memq (bare-symbol token)
                    '(magic-decision-choice magic-decision-predicate
                      magic-decision-score magic-decision-choose))
          (save-excursion
            (goto-char (symbol-with-pos-pos token))
            (when (eq (char-before) ?\()
              (forward-sexp)
              (dotimes (_ (if (eq (bare-symbol token) 'magic-decision-predicate) 3 1))
                (forward-comment (point-max))
                (let ((a (point)))
                  (when (and (not (eobp)) (not (eq (char-after) ?\))))
                    (forward-sexp)
                    (when (eq (char-after a) ?\")
                      (push (list :start (line-number-at-pos a) :end (line-number-at-pos)
                                  :text (buffer-substring-no-properties a (point))
                                  :label "instruction") spans))))))))))
    (nreverse spans)))

(defun magic-studio--builders (functions ops)
  "Identify upstream template construction in direct calls and local helpers.
Only count literal names in the call or in one of its lexical inputs.
These are possible contributors, separate from an Atom's own signature."
  (let ((helpers (list (cons 'magic--template 0))))
    (cl-labels
        ((walk (form fn)
           (when (and (consp form) (proper-list-p form)
                      (not (memq (magic-studio--operator form) '(quote function))))
             (funcall fn form)
             (dolist (v form) (walk v fn)))))
      (dolist (f functions)
        (let ((args (magic-studio--plain (nth 2 f))))
          (when (proper-list-p args)
            (walk (cdddr f)
                  (lambda (x)
                    (when (eq 'magic--template (magic-studio--operator x))
                      (when-let ((i (cl-position (magic-studio--bare (nth 1 x)) args)))
                        (push (cons (magic-studio--bare (cadr f)) i) helpers))))))))
      (dolist (f functions)
        (walk (cdddr f)
              (lambda (x)
                (when-let* ((arg (alist-get (magic-studio--operator x) helpers))
                            (name (nth (1+ arg) x))
                            (line (magic-studio--line (car x))))
                  (when (stringp name)
                    (dolist (op ops)
                      (when (and (equal (plist-get op :function)
                                        (symbol-name (magic-studio--bare (cadr f))))
                                 (cl-some (lambda (part)
                                            (<= (plist-get part :line) line
                                                (or (plist-get part :end) (plist-get part :line))))
                                          (cons op (plist-get op :inputs))))
                        (let ((old (plist-get op :builders))
                              (item (list :name name :line line :expression (magic-studio--describe x))))
                          (if old (plist-put op :builders (append old (list item)))
                            (nconc op (list :builders (list item)))))))))))))))

(defun magic-studio--lisp-index (file)
  (with-syntax-table emacs-lisp-mode-syntax-table
    (let* ((forms (magic-studio--read-forms))
           (local (magic-studio--declarations forms file))
           (decls (append local (magic-studio--external-declarations forms file)))
           (functions (cl-remove-if-not
                       (lambda (f) (memq (magic-studio--operator f) '(defun cl-defun defsubst)))
                       forms))
           (ops (cl-loop for form in forms
                         if (memq form functions) append (magic-studio--lisp-calls form decls)
                         else unless (memq (magic-studio--operator form)
                                          '(quote provide require magic-defatom defcustom defmacro))
                         append (magic-studio--lisp-calls (list 'defun 'top-level nil form) decls))))
      (magic-studio--builders functions ops)
      (list :operations (append local ops)
            :links (magic-studio--lisp-links ops)
            :prompts (magic-studio--lisp-prompt-spans functions)
            :declarations local
            :folds (cl-loop for f in functions
                            collect (list :kind "function" :label (format "%s" (magic-studio--bare (cadr f)))
                                          :start (magic-studio--line (car f))
                                          :end (magic-studio--end-line f)))))))

(defun magic-studio-index (buffer)
  "Read BUFFER as ordinary source.  Do not evaluate application code."
  (magic-studio--timed 'index
    (with-current-buffer buffer
      (save-restriction
        (widen)
        (let* ((file (or buffer-file-name
                         (and (buffer-base-buffer) (buffer-file-name (buffer-base-buffer)))
                         (expand-file-name (buffer-name))))
               (index (cond ((or (derived-mode-p 'emacs-lisp-mode 'lisp-interaction-mode)
                                 (string-suffix-p ".el" file))
                             (magic-studio--lisp-index file))
                            (t (user-error "Choose a MagicELISP Emacs Lisp source buffer"))))
               (ops (plist-get index :operations)))
          (dolist (op ops)
            (dolist (key '(:parameters :bindings :origins :transforms))
              (unless (hash-table-p (plist-get op key))
                (let ((map (magic-studio--map (plist-get op key))))
                  (if (plist-member op key) (plist-put op key map) (nconc op (list key map)))))))
          (plist-put index :operations
                     (cl-stable-sort ops #'< :key (lambda (v) (plist-get v :line)))))))))

(provide 'magic-studio-index)
;;; magic-studio-index.el ends here
