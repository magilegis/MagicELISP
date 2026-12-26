;;; magic-mode.el --- Emacs integration for Magic Atoms -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Optional minor mode for Emacs Lisp buffers.  It adds Atom-aware Eldoc,
;; hole-keyword completion, font-lock, Imenu entries and declaration/template
;; navigation without changing normal Emacs Lisp editing.
;;; Code:
(require 'cl-lib)
(require 'imenu)
(require 'magic)
(require 'subr-x)

(defgroup magic-mode nil
  "Editing support for MagicELISP."
  :group 'languages)

(defvar magic-mode-font-lock-keywords
  `(("(\\_<\\(magic-defatom\\)\\_>[ \t]+\\([^ \t\n()]+\\)"
     (1 font-lock-keyword-face)
     (2 font-lock-function-name-face))
    (,(regexp-opt '(":template" ":tier" ":system" ":variants"
                    ":on-unsupported" ":for" ":arm"))
     . font-lock-builtin-face))
  "Font-lock rules for Magic Atom declarations.")

(defun magic-mode--declaration-at (symbol)
  "Return the declaration plist for SYMBOL, or nil."
  (when-let* ((decl (and symbol (get symbol 'magic-declaration))))
    (condition-case nil
        (if (functionp decl) (funcall decl) decl)
      (error nil))))

(defun magic-mode--template-path ()
  "Return the best-known Magic template root, or nil."
  (or (magic-env :template-path)
      (when (fboundp 'magic-library-root)
        (magic-library-root))
      (condition-case nil
          (progn (require 'magic-library)
                 (when (fboundp 'magic-library-root) (magic-library-root)))
        (error nil))))

(defun magic-mode--holes (spec)
  "Return unique hole names from SPEC system and user templates."
  (let* ((root (magic-mode--template-path))
         (names nil))
    (when root
      (dolist (part (list (plist-get spec :system) (plist-get spec :template)))
        (when (and part (stringp part))
          (condition-case nil
              (let ((magic-env (cons :template-path (cons root magic-env))))
                (setq names
                      (append names
                              (append (magic-template-holes (magic--template part)) nil))))
            (error nil)))))
    (delete-dups names)))

(defun magic-mode--signature (name spec &optional holes)
  "Return a human-readable Atom call signature for NAME/SPEC."
  (let* ((holes (or holes (magic-mode--holes spec)))
         (args (mapconcat (lambda (hole) (format ":%s TEXT" hole)) holes " ")))
    (format "(%s%s) → Text [%s]"
            name (if (string-empty-p args) "" (concat " " args))
            (or (plist-get spec :tier) "unknown"))))

(defun magic-mode--enclosing-call ()
  "Return (NAME SPEC OPEN-POS) for the innermost enclosing Magic Atom call."
  (save-excursion
    (let (found)
      (while (and (not found)
                  (condition-case nil (progn (up-list -1) t) (error nil)))
        (let ((open (point)))
          (save-excursion
            (forward-char 1)
            (skip-chars-forward " \t\n")
            (let* ((symbol (thing-at-point 'symbol t))
                   (name (and symbol (intern symbol)))
                   (spec (magic-mode--declaration-at name)))
              (when spec
                (setq found (list name spec open)))))))
      found)))

(defun magic-mode-eldoc ()
  "Eldoc documentation for an Atom invocation at point."
  (when-let* (((eq major-mode 'emacs-lisp-mode))
              (call (magic-mode--enclosing-call))
              (name (nth 0 call))
              (spec (nth 1 call)))
    (let* ((holes (magic-mode--holes spec))
           (at (thing-at-point 'symbol t))
           (current (and at (string-prefix-p ":" at)
                         (intern (substring at 1)))))
      (if (and current (memq current holes))
          (format "%s  —  hole :%s in Atom %s [%s]"
                  (magic-mode--signature name spec holes)
                  current name (or (plist-get spec :tier) "unknown"))
        (magic-mode--signature name spec holes)))))

(defun magic-mode-completion-at-point ()
  "Offer remaining Magic hole keywords when inside an Atom call."
  (when-let* (((eq major-mode 'emacs-lisp-mode))
              (call (magic-mode--enclosing-call))
              (holes (magic-mode--holes (nth 1 call))))
    (let* ((end (point))
           (start (save-excursion
                    (skip-chars-backward "-a-zA-Z0-9_:")
                    (point)))
           (prefix (buffer-substring-no-properties start end))
           (existing (save-excursion
                       (goto-char (nth 2 call))
                       (let (found)
                         (while (re-search-forward ":\\([a-z][a-z0-9_-]*\\)" end t)
                           (push (match-string-no-properties 1) found))
                         found))))
      (when (or (string-empty-p prefix) (string-prefix-p ":" prefix)
                (save-excursion (goto-char start) (looking-back "[ \t\n]" (line-beginning-position))))
        (list start end
              (cl-loop for hole in holes
                       unless (member hole existing)
                       collect (concat ":" hole)))))))

(defun magic-mode--symbol-at-point ()
  (let ((symbol (thing-at-point 'symbol t)))
    (and symbol (intern symbol))))

;;;###autoload
(defun magic-mode-find-declaration (&optional symbol)
  "Jump to the `magic-defatom' declaration of SYMBOL at point."
  (interactive)
  (let* ((symbol (or symbol (magic-mode--symbol-at-point)
                     (user-error "No Atom name at point")))
         (spec (magic-mode--declaration-at symbol)))
    (unless spec (user-error "%s is not a declared Magic Atom" symbol))
    (find-function symbol)))

(defun magic-mode--template-name-at-point ()
  "Return a template name from a `:template \"NAME\"' literal at point."
  (let ((ppss (syntax-ppss)))
    (when (nth 3 ppss)
      (let ((start (nth 8 ppss)))
        (save-excursion
          (goto-char start)
          (skip-chars-backward " \t\n")
          (when (looking-back ":template\\_>" (line-beginning-position))
            (goto-char start)
            (forward-sexp 1)
            (buffer-substring-no-properties (1+ start) (1- (point)))))))))

;;;###autoload
(defun magic-mode-find-template (&optional symbol)
  "Visit the template store of the Atom SYMBOL at point.
Also accepts a `:template \"NAME\"' string literal at point."
  (interactive)
  (let* ((literal (and (null symbol) (magic-mode--template-name-at-point)))
         (symbol (unless literal
                   (or symbol (magic-mode--symbol-at-point)
                       (user-error "No Atom name or template literal at point"))))
         (spec (unless literal (magic-mode--declaration-at symbol)))
         (template (or literal (plist-get spec :template)))
         (root (magic-mode--template-path)))
    (unless template
      (user-error "%s is not a declared Magic Atom" symbol))
    (unless root (user-error "No Magic template path is configured"))
    (let ((dir (expand-file-name (concat "templates/t_" template) root)))
      (unless (file-directory-p dir)
        (user-error "Template store not found: %s" dir))
      (find-file (expand-file-name "structure.jsonl" dir)))))

(defvar-keymap magic-mode-map
  "M-." #'magic-mode-find-declaration
  "C-c C-t" #'magic-mode-find-template)

;;;###autoload
(define-minor-mode magic-mode
  "Minor mode for Atom-aware Emacs Lisp editing."
  :lighter " Magic"
  :keymap magic-mode-map
  (if magic-mode
      (progn
        (require 'eldoc)
        (font-lock-add-keywords nil magic-mode-font-lock-keywords 'append)
        (add-hook 'eldoc-documentation-functions #'magic-mode-eldoc nil t)
        (add-hook 'completion-at-point-functions #'magic-mode-completion-at-point nil t)
        (unless (assoc "Magic Atoms" imenu-generic-expression)
          (setq-local imenu-generic-expression
                      (cons '("Magic Atoms"
                              "^\\s-*(magic-defatom[ \t]+\\([^ \t\n()]+\\)" 1)
                            imenu-generic-expression)))
        (font-lock-flush))
    (font-lock-remove-keywords nil magic-mode-font-lock-keywords)
    (remove-hook 'eldoc-documentation-functions #'magic-mode-eldoc t)
    (remove-hook 'completion-at-point-functions #'magic-mode-completion-at-point t)
    (font-lock-flush)))

;;;###autoload
(defalias 'magic-elisp-mode #'magic-mode
  "Compatibility alias for `magic-mode'.")

(provide 'magic-mode)
;;; magic-mode.el ends here
