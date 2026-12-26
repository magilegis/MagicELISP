;;; magic-shelf.el --- Browse Magic Library in Emacs -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; The catalog supplies declarations.  Expansion reads the current stores
;; or the actual Lisp definition.  Browsing never invokes an operation.
;; Inclusive wall and Emacs CPU timings go to magic-studio-events.
;;; Code:
(require 'magic-library)
(require 'magic-studio-keys)
(require 'magic-shelf-guide)
(require 'magic-studio-index)
(require 'magic-studio-text)
(autoload 'magic-repl-use-entry "magic-repl")

(declare-function magic-repl--session-input "magic-repl" (session))
(declare-function magic-repl--input-name "magic-repl" (input))
(declare-function magic-repl--input-slot "magic-repl" (input))
(declare-function magic-repl--input-objects "magic-repl" (input))

(defvar-local magic-shelf--origin nil)
(defvar-local magic-shelf--callback nil)
(defvar-local magic-shelf--expanded nil)
(defvar-local magic-shelf--filter "")
(defvar-local magic-shelf--filters-open nil)
(defvar-local magic-shelf--rows nil)
(defvar-local magic-shelf--catalog nil)

(defconst magic-shelf--kinds
  '((atom . "Atoms") (procedure . "Atoms with computed inputs") (molecule . "Molecules")
    (action . "Acting Atoms · one call") (acting-molecule . "Acting Molecules")))

(defun magic-shelf--context ()
  "Describe the caller without reading or projecting its source."
  (let ((session (bound-and-true-p magic-repl--session)))
    (cond
     (session
      (let* ((input (magic-repl--session-input session))
             (objects (magic-repl--input-objects input))
             (name (magic-repl--input-name input))
             (kinds (delete-dups
                     (mapcar (lambda (item) (if (magic-object-p item) (magic-object-kind item)
                                              (type-of item))) objects))))
        (cons name
              (format "%s  ·  %s  ·  %d captured%s"
                      name (magic-repl--input-slot input) (length objects)
                      (if kinds (concat "  ·  " (mapconcat #'symbol-name kinds ", ")) "")))))
     ((derived-mode-p 'dired-mode) '(nil . "Dired  ·  mark files or jump to one entry"))
     ((derived-mode-p 'magit-section-mode) '(nil . "Magit  ·  focus hunks or review a change"))
     ((derived-mode-p 'org-mode) '(nil . "Org  ·  tag headings or update commitments"))
     ((use-region-p) '(nil . "Active region  ·  available for capture in the REPL")))))

(defun magic-shelf--totals (entries)
  "Count acting Molecules once in ENTRIES and show the acting subset."
  (let ((counts (make-hash-table)))
    (dolist (entry entries)
      (cl-incf (gethash (plist-get entry :kind) counts 0)))
    (let ((acting (gethash 'acting-molecule counts 0)))
      (cl-incf (gethash 'molecule counts 0) acting)
      (mapconcat
       #'identity
       (cl-loop for (kind . label) in '((atom . "Atom declaration") (procedure . "computed Atom")
                                        (action . "acting Atom") (molecule . "Molecule"))
                for n = (gethash kind counts 0) when (> n 0)
                collect (concat (if (eq kind 'atom) (format "%d Atom%s declared" n (if (= n 1) "" "s")) (format "%d %s%s" n label (if (= n 1) "" "s")))
                                (when (and (eq kind 'molecule) (> acting 0))
                                  (format " (%d acting)" acting))))
       "   "))))

(defun magic-shelf--path-label (guide)
  (concat (magic-shelf-guide-path guide)
          (pcase (plist-get guide :format)
            ('json " · JSON") ('prose " · prose") ('lisp " · Lisp") ('native " · native") (_ ""))))

(defun magic-shelf--filter-button (label key)
  (insert-text-button label 'follow-link t 'help-echo "Filter this library"
                      'action (lambda (_) (magic-shelf-filter key)))
  (insert "   "))

(defun magic-shelf-toggle-filters ()
  "Toggle the family and path controls."
  (interactive)
  (setq magic-shelf--filters-open (not magic-shelf--filters-open))
  (magic-shelf-refresh t)
  (goto-char 1))

(defun magic-shelf--overview (entries families)
  (insert (propertize "Magic Library" 'face '(:inherit font-lock-function-name-face :weight bold :height 1.2))
          (propertize (format "    %d of %d entries" (length entries) (length magic-shelf--catalog))
                      'face 'shadow))
  (unless (string-empty-p magic-shelf--filter) (insert "   / " magic-shelf--filter))
  (insert "\n")
  (when entries (insert (magic-shelf--totals entries) "\n"))
  (when magic-shelf--origin
    (insert (propertize (concat "From   " (cdr magic-shelf--origin) "\n") 'face 'shadow)))
  (insert "\n")
  (insert-text-button (if magic-shelf--filters-open "▾  Filters" "▸  Filters")
                      'follow-link t 'action (lambda (_) (magic-shelf-toggle-filters)))
  (insert (propertize "     / search    f family    F all filters" 'face 'shadow) "\n")
  (when magic-shelf--filters-open
    (magic-shelf--filter-button "All" "")
  (dolist (family families)
    (magic-shelf--filter-button (capitalize (symbol-name family)) (format "family:%s" family)))
  (insert "\n")
  (magic-shelf--filter-button "G prose" "prose")
  (magic-shelf--filter-button "G JSON" "json")
  (magic-shelf--filter-button "G Lisp" "lisp")
  (magic-shelf--filter-button "D native" "native")
  (let (seen)
    (dolist (entry magic-shelf--catalog)
      (let* ((guide (magic-shelf-guide entry)) (path (plist-get guide :path)))
        (when (and (> (length path) 1) (not (member path seen)))
          (push path seen)
          (magic-shelf--filter-button (magic-shelf-guide-path guide) path)))))
  (insert "\n" (propertize "G generation   D Decision group   + independent branches   ↻ repeat"
                            'face 'shadow) "\n")))

(defun magic-shelf--entry ()
  (or (get-text-property (point) 'magic-shelf-entry)
      (user-error "Move to a library entry with n or p")))

(defun magic-shelf--directory (template)
  (expand-file-name (concat "templates/t_" template) (magic-library-root)))

(defun magic-shelf--role (role template)
  (magic-studio--timed "library template"
    (let* ((start (point))
           (source (magic-template-load (magic-shelf--directory template)))
           (chunks (magic-template-chunks source))
           (holes (magic-template-holes source)))
      (insert "\n" (propertize role 'face 'bold) "  "
              (propertize template 'face 'shadow) "\n" (aref chunks 0))
      (dotimes (i (length holes))
        (insert (propertize (format "⟨%s⟩" (aref holes i))
                            'face 'font-lock-variable-name-face
                            'magic-shelf-hole (aref holes i))
                (aref chunks (1+ i))))
      (insert "\n")
      (put-text-property start (point) 'magic-shelf-template template))))

(defun magic-shelf--source-file (name)
  (let ((file (symbol-file name 'defun)))
    (unless file (user-error "No source location for %s" name))
    (if (string-suffix-p ".elc" file) (substring file 0 -1) file)))

(defun magic-shelf--locate (name)
  (goto-char (point-min))
  (unless (re-search-forward
           (concat "^(\\(?:magic-defatom\\|defun\\|cl-defun\\)\\s-+"
                   (regexp-quote (symbol-name name)) "\\_>") nil t)
    (user-error "Cannot find definition of %s" name))
  (beginning-of-line))

(defun magic-shelf--definition (name)
  (magic-studio--timed "library read definition"
    (with-temp-buffer
      (insert-file-contents (magic-shelf--source-file name))
      (set-syntax-table emacs-lisp-mode-syntax-table)
      (magic-shelf--locate name)
      (let ((code (buffer-substring-no-properties (point) (scan-sexps (point) 1))))
        (erase-buffer)
        (insert code)
        (delay-mode-hooks (emacs-lisp-mode))
        (font-lock-ensure)
        (buffer-string)))))

(defun magic-shelf--details (entry)
  (let* ((name (plist-get entry :name)) (guide (magic-shelf-guide entry)))
    (dolist (part '(("Calls" . :flow) ("Returns" . :output) ("Stops" . :stop)))
      (insert (propertize (format "    %-9s" (car part)) 'face 'bold)
              (if (eq (cdr part) :output)
                  (if (eq (plist-get entry :kind) 'atom) "Raw Text · " "Plist · ") "")
              (plist-get guide (cdr part)) "\n"))
    (insert "\n")
    (if (eq (plist-get entry :kind) 'atom)
        (let ((holes (plist-get entry :holes)))
          (insert "    Inputs  " (if holes (string-join holes ", ") "none") "\n"
                  "    (" (symbol-name name))
          (dolist (hole holes) (insert " :" hole " " hole))
          (insert ")\n")
          (when-let* ((system (plist-get entry :system)))
            (magic-shelf--role "System" system))
          (magic-shelf--role "User" (plist-get entry :template)))
      (insert "    Arguments  " (plist-get entry :arguments) "\n\n"
              (magic-shelf--definition name) "\n"))))

(defun magic-shelf--insert (entry)
  (let* ((start (point))
         (name (plist-get entry :name))
         (guide (magic-shelf-guide entry))
         (open (memq name magic-shelf--expanded)))
    (insert (if open "  ▾ " "  ▸ ")
            (propertize (symbol-name name) 'face 'font-lock-function-name-face))
    (insert (propertize (concat "    " (magic-shelf--path-label guide)) 'face 'font-lock-keyword-face))
    (when-let* ((tier (plist-get entry :tier)))
      (insert "  " (propertize tier 'face 'shadow)))
    (when (eq name (car magic-shelf--origin))
      (insert (propertize "   current" 'face 'success)))
    (when (memq (plist-get entry :kind) '(action acting-molecule))
      (insert (propertize "  changes Emacs" 'face 'warning)))
    (insert "\n    " (plist-get entry :description) "\n")
    (when open (magic-shelf--details entry) (insert "\n"))
    (put-text-property start (point) 'magic-shelf-entry entry)
    (cons name start)))

(defun magic-shelf--matches (entry)
  (let* ((filter magic-shelf--filter) (case-fold-search t)
         (guide (magic-shelf-guide entry))
         (route (replace-regexp-in-string "[ ()+→>–-]" "" (upcase filter))))
    (cond
     ((string-empty-p filter) t)
     ((string-prefix-p "family:" filter t)
      (equal (downcase (substring filter 7)) (symbol-name (plist-get entry :family))))
     ((member (downcase filter) '("prose" "json" "native" "lisp"))
      (equal (downcase filter) (symbol-name (plist-get guide :format))))
     ((member route '("G" "D" "DD" "DG" "GD" "GG" "GDD" "GGD" "DGD" "GDG" "G*" "G↻" "GD*" "GD↻"))
      (equal (subst-char-in-string ?↻ ?* route) (plist-get guide :path)))
     (t (string-match-p
         (regexp-quote filter)
         (format "%s %s %s %s %s %s %s %s %s %s"
                 (plist-get entry :family) (plist-get entry :name) (plist-get entry :kind)
                 (plist-get entry :tier) (plist-get entry :description)
                 (plist-get entry :holes) (plist-get entry :arguments)
                 (plist-get guide :flow) (plist-get guide :output) (plist-get guide :stop)))))))

(defun magic-shelf-refresh (&optional cached)
  "Reread the catalog and any expanded source."
  (interactive)
  (magic-studio--timed "library render"
    (let* ((name (plist-get (get-text-property (point) 'magic-shelf-entry) :name))
           (entries (magic-studio--timed "library catalog"
                      (when (or (not cached) (null magic-shelf--catalog))
                        (setq magic-shelf--catalog (magic-library-catalog)))
                      (cl-remove-if-not #'magic-shelf--matches magic-shelf--catalog)))
           (inhibit-read-only t)
           rows)
      (atomic-change-group
        (erase-buffer)
        (let ((families (delete-dups (mapcar (lambda (item) (plist-get item :family))
                                             magic-shelf--catalog))))
          (magic-shelf--overview entries families)
          (dolist (family families)
            (dolist (kind magic-shelf--kinds)
              (when-let ((group (cl-remove-if-not
                                 (lambda (item) (and (eq family (plist-get item :family))
                                                     (eq (car kind) (plist-get item :kind)))) entries)))
                (insert "\n" (propertize (format "%s    %s" (capitalize (symbol-name family))
                                                  (cdr kind)) 'face 'bold)
                        (format "  %d\n" (length group)))
                (dolist (entry group) (push (magic-shelf--insert entry) rows))))))
        (unless rows (insert "\nNo matches.  Press / and clear the filter.\n"))
        (setq magic-shelf--rows (nreverse rows))
        (goto-char (or (alist-get name magic-shelf--rows)
                       (alist-get (car magic-shelf--origin) magic-shelf--rows)
                       (cdar magic-shelf--rows)
                       (point-min)))))))

(defun magic-shelf-filter (text)
  "Filter by TEXT, an exact path code or an Atom format.  Empty clears."
  (interactive (list (read-string "Filter library: " magic-shelf--filter)))
  (setq magic-shelf--filter text)
  (magic-shelf-refresh t))

(defun magic-shelf-clear ()
  "Show all families and paths."
  (interactive)
  (magic-shelf-filter ""))

(defun magic-shelf-family (family)
  "Show entries registered in exactly one FAMILY."
  (interactive (list (completing-read
                      "Family: " (delete-dups
                                  (mapcar (lambda (e) (symbol-name (plist-get e :family)))
                                          magic-shelf--catalog))
                      nil t nil 'no-history)))
  (magic-shelf-filter (concat "family:" family)))

(defun magic-shelf-next (&optional backwards)
  "Move to the next entry, or previous with BACKWARDS."
  (interactive)
  (magic-studio--timed "library move"
    (let* ((rows (if backwards (reverse magic-shelf--rows) magic-shelf--rows))
           (here (plist-get (get-text-property (point) 'magic-shelf-entry) :name))
           (row (cl-find-if (lambda (row)
                              (and (not (eq here (car row)))
                                   (if backwards (< (cdr row) (point)) (> (cdr row) (point)))))
                            rows)))
      (when rows (goto-char (cdr (or row (car rows))))))))

(defun magic-shelf-previous ()
  "Move to the previous entry."
  (interactive)
  (magic-shelf-next t))

(defun magic-shelf-toggle ()
  "Expand or collapse this operation in place."
  (interactive)
  (let ((name (plist-get (magic-shelf--entry) :name)))
    (if (memq name magic-shelf--expanded)
        (setq magic-shelf--expanded (delq name magic-shelf--expanded))
      (push name magic-shelf--expanded))
    (magic-shelf-refresh t)))

(defun magic-shelf-select ()
  "Pass this operation to the caller, normally the Magic REPL."
  (interactive)
  (magic-studio--timed "library select"
    (if (button-at (point)) (push-button)
      (funcall magic-shelf--callback (magic-shelf--entry)))))

(defun magic-shelf-source ()
  "Visit this operation's Lisp definition without evaluating it."
  (interactive)
  (magic-studio--timed "library source"
    (let* ((name (plist-get (magic-shelf--entry) :name))
           (enable-local-variables nil) (enable-local-eval nil)
           (file (magic-shelf--source-file name)))
      (unless (file-readable-p file) (user-error "Cannot read %s" file))
      (find-file-other-window file)
      (magic-shelf--locate name))))

(defun magic-shelf-edit ()
  "Open the role at point in Magic Text.  Default to the user template."
  (interactive)
  (magic-studio--timed "library editor"
    (let ((template (or (get-text-property (point) 'magic-shelf-template)
                        (plist-get (magic-shelf--entry) :template))))
      (unless template (user-error "Use s to visit the Molecule's Lisp source"))
      (magic-studio-text-open (magic-shelf--directory template)))))

(defvar-keymap magic-shelf-mode-map
  :parent special-mode-map
  "n" #'magic-shelf-next "p" #'magic-shelf-previous
  "RET" #'magic-shelf-select "TAB" #'magic-shelf-toggle
  "s" #'magic-shelf-source "e" #'magic-shelf-edit
  "F" #'magic-shelf-toggle-filters
  "/" #'magic-shelf-filter "g" #'magic-shelf-refresh
  "a" #'magic-shelf-clear "f" #'magic-shelf-family)

(define-derived-mode magic-shelf-mode special-mode "Magic Library"
  "Read authored paths and stop conditions without running any calls.
G is a generation. D is one native Decision group. A plus sign marks
independent branches. Filter by DD, DG, GD, GG, GDG, GDD, G* or GD*.
\\{magic-shelf-mode-map}"
  (visual-line-mode 1)
  (hl-line-mode 1)
  (setq-local header-line-format
              '(:eval (magic-studio-hints
                       '(("use" magic-shelf-select "RET") ("path" magic-shelf-toggle "TAB")
                         ("search" magic-shelf-filter "/") ("family" magic-shelf-family "f")
                         ("source" magic-shelf-source "gd" "s") ("edit" magic-shelf-edit "e")
                         ("actions" magic-studio-actions "?") ("back" quit-window "q"))))))

;;;###autoload
(defun magic-shelf (&optional callback)
  "Browse Magic Library.  RET passes an entry plist to CALLBACK.
With no callback, open the selected operation in the Magic REPL."
  (interactive)
  (magic-studio--timed "library open"
    (let ((buffer (get-buffer-create "*Magic Library*"))
          (origin (magic-shelf--context)))
      (with-current-buffer buffer
        (magic-shelf-mode)
        (setq magic-shelf--origin origin
              magic-shelf--callback (or callback #'magic-repl-use-entry))
        (magic-shelf-refresh))
      (pop-to-buffer-same-window buffer))))

(provide 'magic-shelf)
;;; magic-shelf.el ends here
