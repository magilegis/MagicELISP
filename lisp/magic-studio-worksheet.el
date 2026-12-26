;;; magic-studio-worksheet.el --- Turn a concrete prompt into a Magic Atom -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Author ordinary Text.  A Hole occupies one protected character, identified
;; by a property, never by its spelling.  Examples live only in this buffer.
;;; Code:
(require 'cl-lib)
(require 'subr-x)
(require 'magic-studio-value)
(require 'magic-studio-prepared)

(defvar magic-studio-worksheet-events nil
  "Local [stage wall-seconds Emacs-CPU-seconds success], newest first.
Outer stages include substeps.  These timings never include dispatch.")

(defmacro magic-studio-worksheet--time (name &rest body)
  (declare (indent 1))
  (let ((wall (gensym)) (cpu (gensym)) (ok (gensym)))
    `(let ((,wall (current-time)) (,cpu (current-cpu-time)) ,ok)
       (unwind-protect (prog1 (progn ,@body) (setq ,ok t))
         (push (vector ,name (float-time (time-since ,wall))
                       (float-time (time-subtract (current-cpu-time) ,cpu))
                       (or ,ok :false))
               magic-studio-worksheet-events)))))

(defvar-local magic-studio-worksheet--name "worksheet")
(autoload 'magic-studio-compose--callback "magic-studio-compose")
(autoload 'magic-studio-compose-check "magic-studio-compose")
(autoload 'magic-studio-compose-link "magic-studio-compose" nil t)
(autoload 'magic-studio-compose-unlink "magic-studio-compose" nil t)
(autoload 'magic-studio-compose-inspect "magic-studio-compose" nil t)
(autoload 'magic-studio-compose-associate "magic-studio-compose" nil t)
(autoload 'magic-studio-compose-export "magic-studio-compose" nil t)
(defvar-local magic-studio-worksheet--record nil)
(defvar-local magic-studio-compose--link nil)
(defvar-local magic-studio-worksheet--tier "generation")
(defvar-local magic-studio-worksheet--examples nil)
(defvar-local magic-studio-worksheet--values nil)
(defvar-local magic-studio-worksheet--responses nil)
(defvar-local magic-studio-worksheet--source nil)
(defvar-local magic-studio-worksheet--target nil)

(defun magic-studio-worksheet--check (name tier)
  (let ((case-fold-search nil))
    (unless (and (stringp name) (string-match-p "\\`[a-z_][a-z0-9_-]\\{0,63\\}\\'" name)
                 (not (member name '("nil" "t"))))
      (user-error "Use a lowercase Atom identifier up to 64 characters"))
    (unless (and (stringp tier) (not (string-blank-p tier))
                 (not (string-match-p "[[:cntrl:]]" tier)))
      (user-error "Specify a nonempty tier without control characters"))))

(defun magic-studio-worksheet-settings (name tier)
  "Set this worksheet's Atom NAME and TIER.  No provider is selected."
  (interactive (list (read-string "Atom name: " magic-studio-worksheet--name nil nil)
                     (read-string "Tier: " magic-studio-worksheet--tier nil nil)))
  (magic-studio-worksheet--check name tier)
  (setq magic-studio-worksheet--name (substring-no-properties name)
        magic-studio-worksheet--tier (substring-no-properties tier))
  (force-mode-line-update))

(defun magic-studio-worksheet--marker (key)
  (insert (propertize "\ufffc" 'magic-sheet key 'read-only t 'rear-nonsticky t
                      'display (if (eq key 'user) "\n──── User ────\n" (format "⟨%s⟩" key))
                      'face (if (eq key 'user) 'bold 'highlight)
                      'help-echo (if (eq key 'user) "System above, user below"
                                   "C-c v inspect · C-c b change input · C-c - remove"))))

(defun magic-studio-worksheet--divider ()
  (text-property-any (point-min) (point-max) 'magic-sheet 'user))

(defun magic-studio-worksheet-system (&optional remove)
  "Add a system component, or move between system and user.
With prefix REMOVE an empty system component."
  (interactive "P")
  (save-restriction
    (widen)
    (let ((pos (magic-studio-worksheet--divider)))
      (cond
       (remove
        (unless (equal pos (point-min)) (user-error "Only an empty system can be removed"))
        (let ((inhibit-read-only t)) (delete-region pos (1+ pos))))
       (pos (goto-char (if (<= (point) pos) (1+ pos) (point-min))))
       (t (goto-char (point-min)) (magic-studio-worksheet--marker 'user) (backward-char))))))

(defun magic-studio-worksheet-extract (beg end name)
  "Turn exactly BEG to END into a Hole NAME.  Keep the original as an example."
  (interactive (progn
                 (unless (use-region-p) (user-error "Select the example Text first"))
                 (list (region-beginning) (region-end) (read-string "Hole name: "))))
  (magic-studio-worksheet--time "extract"
    (let ((case-fold-search nil) (example (buffer-substring-no-properties beg end)))
      (unless (and (< beg end) (not (text-property-not-all beg end 'magic-sheet nil)))
        (user-error "Select nonempty literal Text within one component"))
      (unless (string-match-p "\\`[A-Za-z_][A-Za-z0-9_]*\\'" name)
        (user-error "Use a Hole name such as source_text"))
      (when-let* ((old (gethash name magic-studio-worksheet--examples)))
        (unless (equal old example) (user-error "Different example for %s. Choose another name" name)))
      (atomic-change-group
        (goto-char beg)
        (delete-region beg end)
        (magic-studio-worksheet--marker name))
      (unless (gethash name magic-studio-worksheet--examples)
        (puthash name example magic-studio-worksheet--examples)
        (puthash name example magic-studio-worksheet--values))
      (deactivate-mark)
      (message "⟨%s⟩   %d chars retained   C-c b change   C-c p preview" name (length example)))))

(defun magic-studio-worksheet--at ()
  (cl-loop for pos in (list (point) (1- (point)))
           when (and (>= pos (point-min)) (stringp (get-text-property pos 'magic-sheet)))
           return pos))

(defun magic-studio-worksheet-previous () (interactive) (magic-studio-worksheet-next t))

(defun magic-studio-worksheet-next (&optional backward)
  "Visit the next Hole, including repeated uses of the same name."
  (interactive)
  (let ((pos (point)) holes)
    (save-excursion
      (goto-char (point-min))
      (while (< (point) (point-max))
        (if-let* ((key (get-text-property (point) 'magic-sheet)))
            (progn (when (stringp key) (push (point) holes)) (forward-char))
          (goto-char (next-single-property-change (point) 'magic-sheet nil (point-max))))))
    (unless holes (user-error "Select Text and press C-c h to extract a Hole"))
    (unless backward (setq holes (nreverse holes)))
    (goto-char (or (cl-find-if (lambda (h) (if backward (< h pos) (> h pos))) holes)
                   (car holes)))
    (let* ((key (get-text-property (point) 'magic-sheet))
           (value (gethash key magic-studio-worksheet--values)))
      (let ((message-log-max nil))
        (message "⟨%s⟩   %s   ·   %s"
                 key (if (string-empty-p value) "empty"
                       (truncate-string-to-width
                        (string-clean-whitespace (substring value 0 (min 300 (length value)))) 64 nil nil "…"))
                 (if (equal value (gethash key magic-studio-worksheet--examples))
                     "original" "changed"))))))

(defun magic-studio-worksheet-remove ()
  "Remove just this Hole occurrence, leaving its private example in memory."
  (interactive)
  (let ((pos (magic-studio-worksheet--at)) (inhibit-read-only t))
    (unless pos (user-error "Move to a Hole first"))
    (delete-region pos (1+ pos))))

(defun magic-studio-worksheet--nodes (start end)
  (let (nodes)
    (while (< start end)
      (let ((key (get-text-property start 'magic-sheet)))
        (if key
            (progn
              (unless (and (stringp key) (gethash key magic-studio-worksheet--values))
                (user-error "Unknown structural node"))
              (push `((hole . ,key)) nodes)
              (cl-incf start))
          (let ((next (next-single-property-change start 'magic-sheet nil end)))
            (push `((text . ,(buffer-substring-no-properties start next))) nodes)
            (setq start next)))))
    (nreverse nodes)))

(defun magic-studio-worksheet--parts ()
  "Return (ROLE . NODES) pairs in dispatch order, even while narrowed."
  (magic-studio-worksheet--time "read-structure"
    (save-restriction
      (widen)
      (let ((split (magic-studio-worksheet--divider)))
        (append (when split (list (cons 'system (magic-studio-worksheet--nodes (point-min) split))))
                (list (cons 'user (magic-studio-worksheet--nodes
                                   (if split (1+ split) (point-min)) (point-max)))))))))

(defun magic-studio-worksheet--bindings (parts)
  (let (values)
    (dolist (part parts)
      (dolist (node (cdr part))
        (when-let* ((name (alist-get 'hole node)))
          (unless (assoc name values)
            (push (cons name (gethash name magic-studio-worksheet--values)) values)))))
    (nreverse values)))

(defun magic-studio-worksheet--key ()
  (let ((pos (magic-studio-worksheet--at)))
    (if pos (get-text-property pos 'magic-sheet)
      (let ((values (magic-studio-worksheet--bindings (magic-studio-worksheet--parts))))
        (unless values (user-error "Select example Text and type C-c h first"))
        (if (cdr values) (completing-read "Hole: " values nil t nil 'no-history)
          (caar values))))))

(defun magic-studio-worksheet-repeat (key)
  "Insert another occurrence of a previously extracted Hole KEY."
  (interactive
   (list (if (zerop (hash-table-count magic-studio-worksheet--values))
             (user-error "Extract a Hole first")
           (completing-read "Repeat Hole: " (hash-table-keys magic-studio-worksheet--values)
                            nil t nil 'no-history))))
  (unless (gethash key magic-studio-worksheet--values) (user-error "No such Hole"))
  (magic-studio-worksheet--marker key))

(defun magic-studio-worksheet-bind (key text)
  "Replace KEY's value with a detached snapshot of TEXT."
  (magic-studio-worksheet--time "bind"
    (unless (and (gethash key magic-studio-worksheet--values) (stringp text))
      (user-error "Expected an existing Hole and a Text value"))
    (puthash key (substring-no-properties text) magic-studio-worksheet--values)
    (message "⟨%s⟩   %d chars   C-c p preview" key (length text))))

(defun magic-studio-worksheet-value (key)
  "Inspect the current binding for KEY."
  (interactive (list (magic-studio-worksheet--key)))
  (magic-studio-value-open key (gethash key magic-studio-worksheet--values)))

(defun magic-studio-worksheet--file (path)
  (when (or (file-remote-p path) (not (file-regular-p path)))
    (user-error "Choose a regular local UTF-8 file"))
  (magic-studio-worksheet--time "read-utf8"
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert-file-contents-literally path)
      (let* ((raw (buffer-string)) (text (decode-coding-string raw 'utf-8-unix)))
        (when (or (string-match-p "[\uD800-\uDFFF\x110000-\x3fffff]" text)
                  (not (equal raw (encode-coding-string text 'utf-8-unix))))
          (user-error "Invalid UTF-8"))
        text))))

(defun magic-studio-worksheet-result (buffer record)
  "Retain RECORD's response as a possible input in live worksheet BUFFER."
  (when (and (buffer-live-p buffer) (stringp (plist-get record :text)))
    (with-current-buffer buffer
      (when (derived-mode-p 'magic-studio-worksheet-mode)
        (push (cons (format "%s  %s" (plist-get record :id) (plist-get record :atom))
                    (substring-no-properties (plist-get record :text)))
              magic-studio-worksheet--responses)))))

(defun magic-studio-worksheet--answer ()
  (let ((items magic-studio-worksheet--responses))
    (unless items (user-error "No response retained in this worksheet"))
    (if (cdr items)
        (assoc (completing-read "Response: " items nil t nil 'no-history) items)
      (car items))))

(defun magic-studio-worksheet-answer ()
  "Read a previous answer without changing the worksheet."
  (interactive)
  (let ((entry (magic-studio-worksheet--answer)))
    (magic-studio-value-open (car entry) (cdr entry))))

(defun magic-studio-worksheet--commit ()
  (interactive)
  (pcase-let ((`(,sheet . ,name) magic-studio-worksheet--target)
              (text (save-restriction
                      (widen) (buffer-substring-no-properties (point-min) (point-max)))))
    (unless (buffer-live-p sheet) (user-error "The worksheet has closed"))
    (with-current-buffer sheet (magic-studio-worksheet-bind name text))
    (kill-buffer (current-buffer))
    (pop-to-buffer-same-window sheet)))

(defvar-keymap magic-studio-hole-mode-map
  :parent text-mode-map
  "TAB" #'magic-studio-hole-next "<backtab>" #'magic-studio-hole-previous
  "C-c C-c" #'magic-studio-worksheet--commit "C-<return>" #'magic-studio-worksheet--commit
  "C-x C-s" #'magic-studio-worksheet--commit "C-c C-k" #'magic-studio-hole-discard
  "C-c ?" #'magic-studio-actions)

(define-derived-mode magic-studio-hole-mode text-mode "Magic Hole"
  "Edit one worksheet input. Tab saves this value and visits the next."
  (auto-save-mode -1)
  (setq-local buffer-offer-save nil buffer-auto-save-file-name nil
              header-line-format '(:eval
                (format "  ⟨%s⟩    Tab next   ⇧Tab previous   Ctrl-Return finish   C-c C-k discard this edit"
                        (cdr magic-studio-worksheet--target))))
  (visual-line-mode 1))

(defun magic-studio-hole-discard ()
  "Discard this unsaved input and return to the owning worksheet."
  (interactive)
  (let ((sheet (car magic-studio-worksheet--target)))
    (kill-buffer (current-buffer))
    (when (buffer-live-p sheet) (pop-to-buffer-same-window sheet))))

(defun magic-studio-hole--move (backward)
  (pcase-let* ((`(,sheet . ,name) magic-studio-worksheet--target)
               (input (buffer-substring-no-properties (point-min) (point-max))))
    (unless (buffer-live-p sheet) (user-error "The worksheet has closed"))
    (let ((next (with-current-buffer sheet
                  (magic-studio-worksheet-bind name input)
                  (magic-studio-worksheet-next backward)
                  (let ((key (get-text-property (point) 'magic-sheet)))
                    (cons key (gethash key magic-studio-worksheet--values))))))
      (setq magic-studio-worksheet--target (cons sheet (car next)))
      (let ((buffer-undo-list t)) (erase-buffer) (insert (cdr next)))
      (setq buffer-undo-list nil)
      (goto-char (point-min)) (set-buffer-modified-p nil)
      (force-mode-line-update))))

(defun magic-studio-hole-next () (interactive) (magic-studio-hole--move nil))
(defun magic-studio-hole-previous () (interactive) (magic-studio-hole--move t))

(defun magic-studio-worksheet-edit-here ()
  "Edit the current Hole or visit the first one ahead of point."
  (interactive)
  (unless (magic-studio-worksheet--at) (magic-studio-worksheet-next))
  (magic-studio-worksheet--edit (magic-studio-worksheet--key)))

(defun magic-studio-worksheet--edit (key)
  (let ((source (current-buffer)) (text (gethash key magic-studio-worksheet--values)))
    (pop-to-buffer-same-window (generate-new-buffer "*Magic Hole*"))
    (magic-studio-hole-mode)
    (setq magic-studio-worksheet--target (cons source key))
    (insert text)
    (goto-char (point-min))
    (set-buffer-modified-p nil)
    (when (and (bound-and-true-p magic-doom-mode) (bound-and-true-p evil-local-mode)
               (fboundp 'evil-insert-state))
      (evil-insert-state))))


(defun magic-studio-worksheet-input (key source)
  "Change KEY from SOURCE, without modifying its original example."
  (interactive
   (list (magic-studio-worksheet--key)
         (read-char-choice "Input: [e]dit  [b]uffer  [r]egion  [f]ile  [a]nswer  [o]riginal "
                           '(?e ?b ?r ?f ?a ?o))))
  (if (= source ?e) (magic-studio-worksheet--edit key)
    (magic-studio-worksheet-bind
     key
     (pcase source
       (?o (gethash key magic-studio-worksheet--examples))
       (?a (cdr (magic-studio-worksheet--answer)))
       (?f (magic-studio-worksheet--file (read-file-name "UTF-8 input: " nil nil t)))
       ((or ?b ?r)
        (let ((buf (read-buffer "Input buffer: " (other-buffer) t)))
          (with-current-buffer buf
            (if (= source ?b) (buffer-substring-no-properties (point-min) (point-max))
              (unless (mark t) (user-error "Set point and mark in the input buffer"))
              (buffer-substring-no-properties (min (point) (mark t))
                                              (max (point) (mark t)))))))))))

(defun magic-studio-worksheet--render ()
  "Return (SYSTEM USER BINDINGS) from one snapshot."
  (magic-studio-worksheet--time "materialize"
    (when magic-studio-compose--link (magic-studio-compose-check))
    (let* ((parts (magic-studio-worksheet--parts))
           (values (magic-studio-worksheet--bindings parts))
           (texts (mapcar (lambda (p)
                            (cons (car p) (magic-template-render
                                           (magic-template-normalize (cdr p)) values)))
                          parts)))
      (list (alist-get 'system texts) (alist-get 'user texts) values))))

(defun magic-studio-worksheet-preview ()
  "Read the current materialization, without preparing or sending a request."
  (interactive)
  (magic-studio-worksheet--time "preview"
    (pcase-let ((`(,system ,user ,_) (magic-studio-worksheet--render))
                (buf (generate-new-buffer "*Magic worksheet preview*")))
      (with-current-buffer buf
        (when system (insert (propertize "System\n" 'face 'bold) system "\n\n"))
        (insert (propertize "User\n" 'face 'bold) user)
        (goto-char (point-min))
        (special-mode)
        (setq-local header-line-format "  Rendered locally    q return to worksheet"))
      (pop-to-buffer-same-window buf)
      buf)))

(defun magic-studio-worksheet-prepare ()
  "Freeze the worksheet in the native unsent request inspector."
  (interactive)
  (magic-studio-worksheet--time "prepare"
    (let ((sheet (current-buffer))
          (item (apply #'magic-studio-prepare-components
                       magic-studio-worksheet--name magic-studio-worksheet--tier
                       (magic-studio-worksheet--render))))
      (magic-studio-inspect-prepared item (magic-studio-compose--callback sheet item))
      item)))

(defun magic-studio-worksheet--write (path text)
  (magic-studio-worksheet--time "write-new-file"
    (let ((coding-system-for-write 'utf-8-unix)
          (write-region-annotate-functions nil)
          (write-region-post-annotation-function nil))
      (write-region text nil path nil 'silent nil 'excl))))

(defun magic-studio-worksheet--store (root name nodes)
  "Emit the standard ledger and independent, exact UTF-8 payloads."
  (magic-studio-worksheet--time "store"
    (let* ((dir (expand-file-name (concat "templates/t_" name) root))
           (payloads (expand-file-name "text" dir))
           (rows (list "{\"schema\":\"magic.template/1\"}"))
           (seen (make-hash-table :test 'equal)))
      (make-directory dir)
      (make-directory payloads)
      (dolist (node nodes)
        (let (id)
          (while (or (not id) (gethash id seen))
            (setq id (mapconcat (lambda (_) (format "%08x" (random #x100000000)))
                                '(1 2 3 4) "")))
          (puthash id t seen)
          (if-let* ((hole (alist-get 'hole node)))
              (push (magic--json-string `((id . ,id) (hole . ,hole))) rows)
            (let* ((value (alist-get 'text node))
                   (b64 (string-match-p "[\0-\10\13-\37\177]" value))
                   (path (concat "text/" id (if b64 ".b64" ".txt")))
                   (body (if b64 (concat (base64-encode-string
                                          (encode-coding-string value 'utf-8-unix) t) "\n")
                           value)))
              (magic-studio-worksheet--write (expand-file-name path dir) body)
              (push (magic--json-string
                     `((id . ,id) (text . ,path)
                       (encoding . ,(if b64 "utf8-b64" "utf8-raw")))) rows)))))
      (magic-studio-worksheet--write (expand-file-name "structure.jsonl" dir)
                                     (concat (string-join (nreverse rows) "\n") "\n"))
      (magic-studio-worksheet--time "verify-store"
        (unless (equal (magic-template-normalize nodes) (magic-template-load dir))
          (user-error "Export verification failed in %s" dir))))))

(defun magic-studio-worksheet-export (directory)
  "Create a NEW program DIRECTORY.  Write literal Text and Hole names only.
Review all remaining literal Text first, especially after importing a call."
  (interactive
   (list (read-directory-name "New directory (all literal Text will be written): "
                              nil nil nil magic-studio-worksheet--name)))
  (magic-studio-worksheet--time "export"
    (when magic-studio-compose--link
      (user-error "C-c C-e exports the linked pair. C-c u detaches the answer first"))
    (let* ((root (directory-file-name (expand-file-name directory)))
           (parts (magic-studio-worksheet--parts))
           (name magic-studio-worksheet--name)
           (sys (and (assq 'system parts) (concat name "-system")))
           (declaration (format "(require 'magic)\n\n(magic-defatom %s\n  :template %S%s\n  :tier %S)\n"
                                name name (if sys (format "\n  :system %S" sys) "")
                                magic-studio-worksheet--tier)))
      (when (file-remote-p root) (user-error "Select a local directory"))
      (when (or (file-exists-p root) (file-symlink-p root))
        (user-error "Choose a new directory. Existing paths are never replaced"))
      (when (and sys (> (length sys) 64)) (user-error "Use up to 57 characters with a system role"))
      (let ((file-name-handler-alist nil))
        (with-file-modes #o700
          (make-directory root)
          (make-directory (expand-file-name "templates" root))
          (dolist (part parts)
            (magic-studio-worksheet--store root (if (eq (car part) 'system) sys name) (cdr part)))
          (magic-studio-worksheet--write (expand-file-name (concat name ".el") root) declaration)))
      (message "Created %s. Example bindings were omitted" root)
      root)))

(defvar-keymap magic-studio-worksheet-mode-map
  :parent text-mode-map
  "TAB" #'magic-studio-worksheet-next "<backtab>" #'magic-studio-worksheet-previous
  "C-c e" #'magic-studio-worksheet-edit-here
  "C-c a" #'magic-studio-worksheet-answer
  "C-c l" #'magic-studio-compose-link
  "C-c u" #'magic-studio-compose-unlink
  "C-c i" #'magic-studio-compose-inspect
  "C-c C-a" #'magic-studio-compose-associate
  "C-c C-e" #'magic-studio-compose-export
  "C-c h" #'magic-studio-worksheet-extract
  "C-c +" #'magic-studio-worksheet-repeat
  "C-c -" #'magic-studio-worksheet-remove
  "C-c b" #'magic-studio-worksheet-input
  "C-c v" #'magic-studio-worksheet-value
  "C-c s" #'magic-studio-worksheet-system
  "C-c p" #'magic-studio-worksheet-preview
  "C-c t" #'magic-studio-worksheet-settings
  "C-c C-c" #'magic-studio-worksheet-prepare
  "C-c C-w" #'magic-studio-worksheet-export
  "C-c ?" #'describe-mode
  "C-x C-s" #'magic-studio-worksheet-export)

(define-derived-mode magic-studio-worksheet-mode text-mode "Magic Worksheet"
  "Write Text, select an example, then C-c h extracts a named Hole.
C-c b changes its private value. Use C-c v to inspect it. C-c + repeats
a Hole, C-c - removes one occurrence. TAB visits the next Hole.
C-c a reads a retained answer. C-c s adds system Text or switches
roles. C-c t sets Atom name and tier. C-c p previews. C-c C-c prepares
without sending. C-c C-w exports to a new directory, including all
literal Text. No recorded variants or provider settings are imported.
C-c l links a Hole to another sheet's successful answer. C-c i inspects
the source, C-c u unlinks, C-c C-e exports the two steps. C-c C-a
checks a reconstructed worksheet against its imported recording."
  (auto-save-mode -1)
  (visual-line-mode 1)
  (setq-local left-margin-width 2 right-margin-width 2
              magic-studio-worksheet--examples (make-hash-table :test 'equal)
              magic-studio-worksheet--values (make-hash-table :test 'equal)
              bidi-paragraph-direction 'left-to-right
              yank-excluded-properties t
              header-line-format
              '(:eval (if (and (bound-and-true-p magic-doom-mode) (bound-and-true-p evil-local-mode))
                          "  Worksheet    TAB move    RET edit input    p preview    SPC m actions    ? help"
                        "  Worksheet    TAB move    C-c e edit    C-c b bind    C-c p preview    C-c ? actions"))
              mode-line-process
              '(:eval (format "  %s · %s · %s%s%s" magic-studio-worksheet--name
                              magic-studio-worksheet--tier
                              (if (magic-studio-worksheet--divider) "System + User" "User")
                              (if magic-studio-worksheet--source
                                  (concat " · from " magic-studio-worksheet--source) "")
                              (if magic-studio-compose--link
                                  (format " · linked ⟨%s⟩ C-c i / C-c C-e"
                                          (plist-get magic-studio-compose--link :key)) "")))))

;;;###autoload
(defun magic-studio-worksheet-open (text &optional system name tier)
  "Open an editable private snapshot of user TEXT and optional SYSTEM Text.
Return the buffer.  NAME and TIER are authored options for a new base call."
  (magic-studio-worksheet--time "open"
    (unless (and (stringp text) (or (not system) (stringp system)))
      (user-error "Supply Text components"))
    (magic-studio-worksheet--check (or name "worksheet") (or tier "generation"))
    (let ((buf (generate-new-buffer "*Magic Worksheet*")))
      (with-current-buffer buf
        (magic-studio-worksheet-mode)
        (magic-studio-worksheet-settings (or name "worksheet") (or tier "generation"))
        (let ((buffer-undo-list t))
          (when system
            (insert (substring-no-properties system))
            (magic-studio-worksheet--marker 'user))
          (insert (substring-no-properties text)))
        (goto-char (point-min))
        (set-buffer-modified-p nil))
      (pop-to-buffer-same-window buf)
      buf)))

;;;###autoload
(defun magic-studio-worksheet (&optional blank)
  "Copy the region or accessible buffer.  Prefix BLANK starts empty."
  (interactive "P")
  (magic-studio-worksheet-open
   (cond (blank "")
         ((use-region-p) (buffer-substring-no-properties (region-beginning) (region-end)))
         (t (buffer-substring-no-properties (point-min) (point-max))))))

(defun magic-studio-worksheet-from-record (record)
  "Import RECORD's base components as concrete Text, with no inferred Holes."
  (let* ((parts (plist-get record :components))
         (roles (mapcar (lambda (p) (plist-get p :role)) parts)))
    (unless (and (member roles '(("user") ("system" "user")))
                 (cl-every (lambda (p) (stringp (plist-get p :text))) parts))
      (user-error "Need retained base components: one user, optionally preceded by system"))
    (let ((buf (magic-studio-worksheet-open
                (plist-get (car (last parts)) :text)
                (and (cdr parts) (plist-get (car parts) :text))
                (plist-get record :atom) (plist-get record :tier))))
      (setq magic-studio-worksheet--source (plist-get record :id)
            magic-studio-worksheet--record record)
      (magic-studio-worksheet-result buf record)
      (message "Concrete base Text only. Extract private examples before exporting. No variants or model pin")
      buf)))

(provide 'magic-studio-worksheet)
;;; magic-studio-worksheet.el ends here
