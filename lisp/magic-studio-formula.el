;;; magic-studio-formula.el --- Try a Lisp rule on a Decision subset -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

(require 'magic-studio-consequences)
(require 'tabulated-list)
(require 'pp)

;; Only the editable expression is read as Lisp.  In particular, even the
;; initial probability label comes from a runtime argument, never source.
(defvar-local magic-studio-formula--source nil)
(defvar-local magic-studio-formula--batch nil)
(defvar-local magic-studio-formula--inputs nil)
(defvar-local magic-studio-formula--evidence nil)
(defvar-local magic-studio-formula--focus nil)
(defvar-local magic-studio-formula--labels nil)
(defvar-local magic-studio-formula--results nil)
(defvar-local magic-studio-formula--editor nil)
(defvar-local magic-studio-formula--values nil)

(defun magic-studio-formula--lambda ()
  "Read one form written by the programmer and wrap it for trial or export."
  (magic-studio-decisions--time "formula-read"
    (save-excursion
      (goto-char (point-min))
      (let* ((read-circle nil) (form (read (current-buffer))))
        (forward-comment (point-max))
        (unless (eobp) (user-error "Enter exactly one Lisp expression"))
        `(lambda (id question answer evidence)
           (cl-flet ((probability (label)
                       (let ((p (gethash "noul" answer)))
                         (or (if p
                                 (pcase label ("true" p) ("false" (- 1 p)))
                               (gethash label (gethash "probabilities" answer)))
                             (error "Unknown probability label %S" label)))))
             ,form))))))

(defun magic-studio-formula--compute (fn)
  "Apply FN to detached arguments in request order.  Stop at the first error."
  (let (kind (values (make-hash-table :test 'equal)))
    (dolist (input magic-studio-formula--inputs)
      (pcase-let ((`(,id ,q ,a ,_) input))
        (condition-case err
            (magic-studio-decisions--time "formula-row"
              (let* ((args (magic-studio-decisions--time "formula-copy"
                             (list (copy-sequence id) (json-parse-string q)
                                   (json-parse-string a)
                                   (and magic-studio-formula--evidence
                                        (copy-sequence magic-studio-formula--evidence)))))
                     (value (magic-studio-decisions--time "formula-eval"
                              (save-current-buffer (apply fn args))))
                     (type (cond ((booleanp value) 'membership)
                                 ((and (numberp value) (= value value)) 'ranking)
                                 (t (error "Return a number or t/nil")))))
                (when (and kind (not (eq kind type)))
                  (error "Use one result type for the entire subset"))
                (setq kind type)
                (puthash id value values)))
          (error (user-error "Question %s: %s" id (error-message-string err))))))
    values))

(defun magic-studio-formula--less (a b)
  (let ((x (gethash (car a) magic-studio-formula--values))
        (y (gethash (car b) magic-studio-formula--values)))
    (if (numberp x) (< x y) (and (null x) y))))

(defun magic-studio-formula--sort (&optional column)
  "Sort by value or by the zero-based COLUMN."
  (interactive "P")
  (magic-studio-decisions--time "formula-sort"
    (tabulated-list-sort (or column 0))))

(defun magic-studio-formula-edit ()
  "Return to the expression, retaining the current row for the next trial."
  (interactive)
  (let ((id (tabulated-list-get-id)))
    (unless (buffer-live-p magic-studio-formula--editor)
      (user-error "Formula editor was closed"))
    (pop-to-buffer-same-window magic-studio-formula--editor)
    (when id (setq magic-studio-formula--focus id))))

(defun magic-studio-formula-visit ()
  "Inspect this row in the original Decisions buffer."
  (interactive)
  (let ((id (or (tabulated-list-get-id) (user-error "Choose a question")))
        (source magic-studio-formula--source))
    (unless (and (buffer-live-p source)
                 (eq (buffer-local-value 'magic-studio-decisions--batch source)
                     magic-studio-formula--batch))
      (user-error "Original Decision was closed or changed"))
    (pop-to-buffer source)
    (setq magic-studio-decisions--id id)
    (magic-studio-decisions--render)))

(defvar-keymap magic-studio-formula-table-mode-map
  :parent tabulated-list-mode-map
  "e" #'magic-studio-formula-edit "RET" #'magic-studio-formula-visit
  "o" #'magic-studio-formula--sort)

(define-derived-mode magic-studio-formula-table-mode tabulated-list-mode "Magic Results"
  "Inspect the last successful trial.  Sorting never reevaluates Lisp."
  (setq tabulated-list-format
        [("Value" 23 magic-studio-formula--less) ("Question" 20 t) ("Instructions" 0 t)]
        tabulated-list-sort-key (cons "Value" t))
  (setq-local mode-line-process "  o sort · e edit · RET question")
  (tabulated-list-init-header))

(defun magic-studio-formula--render (values)
  (magic-studio-decisions--time "formula-render"
    (let ((editor (current-buffer)) (focus magic-studio-formula--focus)
          (inputs magic-studio-formula--inputs) (source magic-studio-formula--source)
          (batch magic-studio-formula--batch))
      (unless (buffer-live-p magic-studio-formula--results)
        (setq magic-studio-formula--results (generate-new-buffer "*Magic Results*")))
      (pop-to-buffer-same-window magic-studio-formula--results)
      (magic-studio-formula-table-mode)
      (setq magic-studio-formula--editor editor magic-studio-formula--source source
            magic-studio-formula--batch batch magic-studio-formula--values values
            tabulated-list-entries
            (cl-loop for (id _ _ instructions) in inputs
                     for value = (gethash id values)
                     collect (list id (vector (prin1-to-string value)
                                              (string-clean-whitespace id)
                                              (string-clean-whitespace instructions)))))
      (tabulated-list-print)
      (goto-char (point-min))
      (while (and (not (eobp)) (not (equal (tabulated-list-get-id) focus)))
        (forward-line))
      (message "%d results · o reverse value order · e edit · RET question" (length inputs))
      (current-buffer))))

(defun magic-studio-formula-run ()
  "Run the programmer's Lisp once per row with full Emacs privileges."
  (interactive)
  (unless (derived-mode-p 'magic-studio-formula-mode) (user-error "Open a formula first"))
  (magic-studio-decisions--time "formula-run"
    (let* ((form (magic-studio-formula--lambda))
           (fn (magic-studio-decisions--time "formula-prepare" (eval form t))))
      (magic-studio-formula--render (magic-studio-formula--compute fn)))))

(defun magic-studio-formula-export (name)
  "Write a standalone Lisp function named NAME without defining or running it."
  (interactive "sFunction name: ")
  (unless (derived-mode-p 'magic-studio-formula-mode) (user-error "Open a formula first"))
  (unless (string-match-p "\\`[a-zA-Z][a-zA-Z0-9-]*\\'" name)
    (user-error "Use letters, digits and hyphens, starting with a letter"))
  (magic-studio-decisions--time "formula-export"
    (let* ((form (magic-studio-formula--lambda))
           (print-length nil) (print-level nil)
           (code (pp-to-string `(defun ,(intern name) ,@(cdr form)))))
      (pop-to-buffer-same-window (generate-new-buffer "*Magic Function*"))
      (emacs-lisp-mode)
      (insert ";;; -*- lexical-binding: t; -*-\n(require 'cl-lib)\n\n" code)
      (goto-char (point-min))
      (current-buffer))))

(defun magic-studio-formula-labels ()
  "Show exact probability labels for the captured subset."
  (interactive)
  (message "%d questions · probability labels %S" (length magic-studio-formula--inputs)
           magic-studio-formula--labels))

(defvar-keymap magic-studio-formula-mode-map
  :parent emacs-lisp-mode-map
  "C-c ?" #'magic-studio-formula-labels
  "C-c C-c" #'magic-studio-formula-run
  "C-c C-w" #'magic-studio-formula-export)

(define-derived-mode magic-studio-formula-mode emacs-lisp-mode "Magic Formula"
  "Write one expression yielding numbers or booleans.  Lisp can have effects."
  (setq-local header-line-format
              " C-c C-c run local Lisp with full privileges   C-c ? labels   C-c C-w export"
              buffer-auto-save-file-name nil))

;;;###autoload
(defun magic-studio-formula ()
  "Open an unevaluated expression for the current Consequences subset."
  (interactive)
  (unless (derived-mode-p 'magic-studio-consequences-mode)
    (user-error "Open a compatible group in Magic Consequences first"))
  (magic-studio-decisions--time "formula-open"
    (let* ((source magic-studio-consequences--source)
           (batch magic-studio-consequences--batch)
           (focus (magic-studio-consequences--id))
           (labels (magic-studio-consequences--labels))
           (inputs (magic-studio-decisions--time "formula-snapshot"
                     (cl-loop for id in magic-studio-consequences--subset
                              for q = (gethash id magic-studio-consequences--questions)
                              collect (list (copy-sequence id) (json-serialize q)
                                            (json-serialize (magic-decision-answer batch id))
                                            (or (gethash "instructions" q) ""))))))
      (unless (and (buffer-live-p source)
                   (eq batch (buffer-local-value 'magic-studio-decisions--batch source)))
        (user-error "Original Decision was closed or changed"))
      (pop-to-buffer-same-window (generate-new-buffer "*Magic Formula*"))
      (magic-studio-formula-mode)
      (setq magic-studio-formula--source source magic-studio-formula--batch batch
            magic-studio-formula--focus focus magic-studio-formula--inputs inputs
            magic-studio-formula--labels labels
            magic-studio-formula--evidence
            (let ((text (buffer-local-value 'magic-studio-decisions--evidence source)))
              (when (stringp text) (substring-no-properties text))))
      (insert ";; One expression per row. Return numbers to rank, t/nil to select.\n"
              ";; id (string), question and answer (hash tables), evidence (text or nil).\n"
              ";; This runs arbitrary Lisp, including side effects. Review before running.\n\n"
              "(probability (or (gethash \"choice\" answer) \"true\"))\n")
      (forward-line -1)
      (set-buffer-modified-p nil)
      (magic-studio-formula-labels)
      (current-buffer))))

(provide 'magic-studio-formula)
;;; magic-studio-formula.el ends here
