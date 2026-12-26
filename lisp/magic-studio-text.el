;;; magic-studio-text.el --- Edit physical Magic Text nodes in context -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

;; A projection over the store, never a second template syntax.  Only the
;; contents of Text overlays can become source.  Hole values live in display
;; strings, outside both the buffer text and the undo history.

(require 'magic-template)
(require 'subr-x)

(defvar magic-studio-text-after-save-hook nil
  "Normal hook run in the template editor after a changed, verified save.
The snapshot has been refreshed and the buffer marked clean.  No-op or
rejected saves do not call this hook.  Prefer buffer-local registrations.")

(defvar magic-studio-text-events nil
  "Newest first.  Vectors of stage, wall seconds, Emacs CPU seconds, success.
Outer timings include their substeps.  This editor performs no inference.")

(defmacro magic-studio-text--time (stage &rest body)
  (declare (indent 1))
  (let ((wall (gensym)) (cpu (gensym)) (ok (gensym)))
    `(let ((,wall (current-time)) (,cpu (current-cpu-time)) ,ok)
       (unwind-protect (prog1 (progn ,@body) (setq ,ok t))
         (push (vector ,stage (float-time (time-since ,wall))
                       (float-time (time-subtract (current-cpu-time) ,cpu))
                       (or ,ok :false))
               magic-studio-text-events)))))

(defun magic-studio-text--local (path)
  (when (file-remote-p path) (user-error "Magic requires a local template"))
  (let* ((file-name-handler-alist nil)
         (absolute (directory-file-name (expand-file-name path))))
    (unless (equal absolute (file-truename absolute))
      (user-error "Refusing symbolic link in %s" absolute))
    absolute))

(defun magic-studio-text--file (path)
  "Return a byte and file identity snapshot of the local regular file PATH."
  (magic-studio-text--time "read-file"
    (let* ((file (magic-studio-text--local path))
           (file-name-handler-alist nil)
           (attributes (file-attributes file 'integer)))
      (unless (and attributes (file-regular-p file)
                   (= 1 (file-attribute-link-number attributes)))
        (user-error "Expected an unshared regular file at %s" file))
      (let ((bytes (with-temp-buffer
                     (set-buffer-multibyte nil)
                     (insert-file-contents-literally file)
                     (buffer-string))))
        ;; Reading can change atime.  Compare everything except atime.
        (setf (nth 4 attributes) nil)
        (let ((after (file-attributes file 'integer)))
          (when after (setf (nth 4 after) nil))
          (unless (equal attributes after) (user-error "Changed while reading %s" file)))
        (list :bytes bytes :attributes attributes :revision (secure-hash 'sha256 bytes))))))

(defun magic-studio-text--utf8 (bytes)
  (let ((text (decode-coding-string bytes 'utf-8-unix)))
    (when (or (string-match-p "[\uD800-\uDFFF\x110000-\x3fffff]" text)
              (not (equal bytes (encode-coding-string text 'utf-8-unix))))
      (user-error "Invalid UTF-8 in Magic source"))
    text))

(defun magic-studio-text--decode (bytes encoding)
  (magic-studio-text--time "decode-payload"
    (magic-studio-text--utf8
     (if (equal encoding "utf8-b64")
         (let* ((body (string-remove-suffix "\n" bytes))
                (raw (base64-decode-string body)))
           (unless (equal body (base64-encode-string raw t))
             (user-error "Noncanonical base64 in Magic source"))
           raw)
       bytes))))

(defun magic-studio-text--snapshot (dir)
  (magic-studio-text--time "snapshot"
    (let* ((root (magic-studio-text--local dir))
           (ledger (expand-file-name "structure.jsonl" root))
           (source (magic-studio-text--file ledger))
           (files (list (cons ledger source)))
           (ids (make-hash-table :test 'equal))
           (case-fold-search nil)
           (line 0) nodes)
      (magic-studio-text--time "parse-ledger"
        (dolist (row (split-string (magic-studio-text--utf8 (plist-get source :bytes)) "\n"))
          (cl-incf line)
          (unless (and (> line 1) (string-empty-p row))
            (let* ((record (magic--ledger-record row))
                   (id (alist-get 'id record))
                   (hole (alist-get 'hole record))
                   (encoding (alist-get 'encoding record))
                   (text (alist-get 'text record))
                   (file ledger)
                   (physical source))
              (if (= line 1)
                  (unless (equal (alist-get 'schema record) "magic.template/1")
                    (user-error "Missing magic.template/1 header"))
                ;; Legacy Hole IDs can be noncanonical.  Only external
                ;; Text IDs become path components.  All must be unique.
                (unless (and (stringp id) (not (string-empty-p id))
                             (or (not (assq 'encoding record))
                                 (string-match-p "\\`[a-f0-9]\\{32\\}\\'" id))
                             (not (gethash id ids)))
                  (user-error "Missing, invalid or duplicate ID at ledger line %d" line))
                (puthash id t ids)
                (when (listp hole) (setq hole (alist-get 'name hole)))
                (cond
                 (hole
                  (unless (and (not (assq 'encoding record))
                               (string-match-p "\\`[A-Za-z_][A-Za-z0-9_]*\\'" hole))
                    (user-error "Invalid Hole at ledger line %d" line)))
                 ((not (stringp text)) (user-error "Expected Text at ledger line %d" line))
                 ((assq 'encoding record)
                  (unless (and (member encoding '("utf8-raw" "raw" "utf8-b64"))
                               (equal text (concat "text/" id
                                                   (if (equal encoding "utf8-b64")
                                                       ".b64" ".txt"))))
                    (user-error "Invalid payload at ledger line %d" line))
                  (setq file (expand-file-name text root)
                        physical (magic-studio-text--file file)
                        text (magic-studio-text--decode (plist-get physical :bytes) encoding))
                  (push (cons file physical) files)))
                (push (list :kind (if hole 'hole 'text) :value (or hole text) :id id
                            :file file :line (if encoding 1 line) :encoding encoding
                            :ledger ledger :ledger-line line
                            :revision (plist-get physical :revision)
                            :ledger-revision (plist-get source :revision))
                      nodes))))))
      (cons (nreverse nodes) files))))

(defun magic-studio-text-read (dir)
  "Read DIR without evaluating project code or folding adjacent nodes.
Return plists in physical order, excluding the schema.  Each has :kind
(text or hole), :value (literal Text or Hole name), :id, :encoding,
absolute :file, one-based :line, :ledger, :ledger-line, :revision and
:ledger-revision.  Revisions are SHA-256 hashes of the physical bytes."
  (car (magic-studio-text--snapshot dir)))

(defvar-local magic-studio-text--dir nil)
(defvar-local magic-studio-text--files nil)
(defvar-local magic-studio-text--values nil)
(defvar-local magic-studio-text--spans nil)

(defun magic-studio-text--node (span) (overlay-get span 'magic-node))

(defun magic-studio-text--layout (nodes)
  "Install a separate overlay for each node, including empty Text."
  (magic-studio-text--time "layout"
    (let ((inhibit-read-only t) positions previous-text)
      (dolist (node nodes)
        (let* ((text (eq 'text (plist-get node :kind)))
               (value (plist-get node :value)))
          ;; This is the only ambiguous insertion point.  A protected seam
          ;; gives the author one cursor position on each side.
          (when (and text previous-text)
            (push (list (point) (1+ (point)) nil) positions)
            (insert "│"))
          (let ((start (point)))
            (insert (if text value (format "⟨%s⟩" value)))
            (push (list start (point) node) positions))
          (setq previous-text text)))
      (let (next-text)
        (while positions
          (pcase-let* ((`(,start ,end ,node) (pop positions))
                       (text (eq 'text (plist-get node :kind)))
                       (span (make-overlay start end nil (not text) text)))
            (overlay-put span 'magic-node node)
            (unless text
              (overlay-put span 'magic-label (buffer-substring-no-properties start end))
              (overlay-put span 'face (if node 'font-lock-variable-name-face 'shadow))
              (overlay-put span 'help-echo
                           (if node (format "Hole %s · TAB shows the supplied value"
                                            (plist-get node :value))
                             "Text boundary · insert on either side"))
              ;; The adjacent cursor position is editable only if there is
              ;; a real Text node on that side.  This also works for empty
              ;; Text, and does not rely on a hook that unsets itself on error.
              (let ((prior (nth 2 (car positions))))
                (add-text-properties
                 start end
                 (list 'read-only t
                       'front-sticky (unless (eq (plist-get prior :kind) 'text) '(read-only))
                       'rear-nonsticky next-text))))
            (setq next-text text)
            (push span magic-studio-text--spans)))))))

(defun magic-studio-text--at ()
  (or (cl-find-if (lambda (s) (and (magic-studio-text--node s)
                                   (<= (overlay-start s) (point))
                                   (< (point) (overlay-end s))))
                  magic-studio-text--spans)
      (cl-find-if (lambda (s) (and (magic-studio-text--node s)
                                   (= (point) (overlay-end s))))
                  (reverse magic-studio-text--spans))
      (user-error "No template node here")))

(defun magic-studio-text-draft ()
  "Return the current editor's physical node plists, including unsaved edits.
The shape and order match `magic-studio-text-read'.  Each Text :value is
the draft literal.  A Hole :value is its name, never a supplied binding.
IDs, locations and revisions describe the last saved snapshot.  Reject a
damaged projection before returning any nodes."
  (unless (and (derived-mode-p 'magic-studio-text-mode) magic-studio-text--files)
    (user-error "Open a Magic template editor first"))
  (magic-studio-text--time "collect-draft"
    (save-restriction
      (widen)
      (let ((pos (point-min)) draft)
        (dolist (span magic-studio-text--spans)
          (unless (and (eq (current-buffer) (overlay-buffer span))
                       (= pos (overlay-start span)))
            (user-error "Damaged template boundary.  Undo before saving"))
          (let* ((node (mapcar (lambda (item)
                                 (if (stringp item) (copy-sequence item) item))
                               (magic-studio-text--node span)))
                 (value (buffer-substring-no-properties pos (overlay-end span))))
            (if (eq 'text (plist-get node :kind))
                (setf (plist-get node :value) value)
              (unless (equal value (overlay-get span 'magic-label))
                (user-error "Protected template content changed.  Undo before saving")))
            (when node (push node draft)))
          (setq pos (overlay-end span)))
        (unless (= pos (point-max)) (user-error "Text outside template nodes"))
        (nreverse draft)))))

(defun magic-studio-text--value (node)
  (let* ((name (plist-get node :value))
         (value (and magic-studio-text--values (gethash name magic-studio-text--values))))
    (unless (stringp value) (user-error "No Text supplied for Hole %s" name))
    (substring-no-properties value)))

(defun magic-studio-text-toggle ()
  "Show or hide the supplied Text for this Hole without changing source."
  (interactive)
  (magic-studio-text--time "toggle-hole"
    (let* ((span (magic-studio-text--at)) (node (magic-studio-text--node span)))
      (unless (eq 'hole (plist-get node :kind))
        (user-error "Move to a Hole with C-c C-n"))
      (overlay-put span 'after-string
                   (unless (overlay-get span 'after-string)
                     (let ((value (magic-studio-text--value node)))
                       (concat (propertize (format "  supplied · %d chars\n" (length value))
                                           'face 'shadow)
                               (propertize value 'face 'font-lock-string-face)
                               (propertize "\n⟨end value⟩" 'face 'shadow))))))))

(defun magic-studio-text-next-hole (&optional backward)
  "Visit the next Hole, wrapping around.  With BACKWARD, move backwards."
  (interactive "P")
  (let ((holes (cl-remove-if-not
                (lambda (s) (eq 'hole (plist-get (magic-studio-text--node s) :kind)))
                magic-studio-text--spans)))
    (unless holes (user-error "No Holes in this template"))
    (when backward (setq holes (reverse holes)))
    (goto-char (overlay-start (or (cl-find-if
                                   (lambda (s)
                                     (funcall (if backward #'< #'>) (overlay-start s) (point)))
                                   holes)
                                  (car holes))))))

(define-derived-mode magic-studio-text-view-mode special-mode "Magic Inspect"
  "Search a read-only snapshot.  Press q to close and return to the editor."
  (setq-local buffer-auto-save-file-name nil)
  (local-set-key (kbd "q") #'magic-studio-text-quit))

(defun magic-studio-text--view (title heading contents pos)
  (let ((buffer (generate-new-buffer (format "*Magic %s*" title))))
    (with-current-buffer buffer
      (insert contents)
      (goto-char pos)
      (magic-studio-text-view-mode)
      (setq-local header-line-format (list (propertize heading 'face 'bold) "   q  back"))
      (visual-line-mode 1)
      (set-buffer-modified-p nil))
    (pop-to-buffer-same-window buffer)))

(defun magic-studio-text-inspect-value ()
  "Search the supplied Text for this Hole in a separate read-only view."
  (interactive)
  (magic-studio-text--time "inspect-value"
    (let ((node (magic-studio-text--node (magic-studio-text--at))))
      (unless (eq 'hole (plist-get node :kind))
        (user-error "Move to a Hole with C-c C-n"))
      (magic-studio-text--view
       "value" (format "Supplied Text · %s" (plist-get node :value))
       (magic-studio-text--value node) 1))))

(defun magic-studio-text-preview ()
  "Preview draft literals with supplied values, without dispatching."
  (interactive)
  (magic-studio-text--time "preview"
    (let (records bindings)
      (dolist (node (magic-studio-text-draft))
        (let ((value (plist-get node :value)))
          (if (eq 'text (plist-get node :kind))
              (push (list (cons 'text value)) records)
            (push (list (cons 'hole value)) records)
            (push (cons value (propertize (magic-studio-text--value node)
                                          'face 'font-lock-string-face
                                          'help-echo (concat "Supplied for " value)))
                  bindings))))
      (magic-studio-text--view
       "preview" "Draft preview · supplied values in string face · no provider call"
       (magic-template-render (magic-template-normalize (nreverse records)) bindings) 1))))

(defun magic-studio-text-source (&optional ledger)
  "Read the saved physical source for this node.  With LEDGER, show its row."
  (interactive "P")
  (magic-studio-text--time "inspect-source"
    (let* ((node (magic-studio-text--node (magic-studio-text--at)))
           (file (plist-get node (if ledger :ledger :file)))
           (line (plist-get node (if ledger :ledger-line :line)))
           (physical (cdr (assoc file magic-studio-text--files)))
           (contents (magic-studio-text--utf8 (plist-get physical :bytes)))
           (pos (if (and (not ledger)
                         (member (plist-get node :encoding) '("utf8-raw" "raw")))
                    (1+ (min (length contents)
                             (- (point) (overlay-start (magic-studio-text--at)))))
                  (with-temp-buffer (insert contents) (goto-char 1)
                                    (forward-line (1- line)) (point)))))
      (magic-studio-text--view
       (file-name-nondirectory file)
       (format "Saved %s · %s:%d" (substring (plist-get physical :revision) 0 10) file line)
       contents pos))))

(defun magic-studio-text-ledger ()
  "Show the saved ledger at this node."
  (interactive)
  (magic-studio-text-source t))

(defun magic-studio-text--inline (line old value)
  "Replace only the top-level text token in the validated JSON LINE."
  (goto-char (point-min))
  (forward-line (1- line))
  (save-restriction
    (narrow-to-region (point) (line-end-position))
    (skip-chars-forward " \t{")
    (catch 'found
      (while (eq (char-after) ?\")
        (let ((key (json-read)))
          (skip-chars-forward " \t:")
          (let* ((start (point)) (current (json-read)))
            (when (equal key "text")
              (unless (equal current old) (user-error "Ambiguous inline Text"))
              (delete-region start (point))
              (insert (json-serialize value))
              (unless (equal (alist-get 'text (magic--ledger-record (buffer-string))) value)
                (user-error "Cannot round-trip inline Text at ledger row %d" line))
              (throw 'found t))))
        (skip-chars-forward " \t,"))
      (user-error "Missing inline Text at ledger row %d" line))))

(defun magic-studio-text--changes (draft)
  "Return (FILE . NEW-BYTES) changes without touching the store."
  (magic-studio-text--time "encode-changes"
    (let ((spans (cl-remove-if-not #'magic-studio-text--node magic-studio-text--spans))
          (files magic-studio-text--files) changes ledger)
      (with-temp-buffer
        (cl-mapc
         (lambda (node span)
           (let* ((old (plist-get (magic-studio-text--node span) :value))
                  (value (plist-get node :value))
                  (file (plist-get node :file))
                  (bytes (plist-get (cdr (assoc file files)) :bytes))
                  (encoding (plist-get node :encoding)))
             (unless (equal value old)
               (let ((raw (encode-coding-string value 'utf-8-unix)))
                 (unless (equal value (magic-studio-text--utf8 raw))
                   (user-error "Text cannot be saved as UTF-8"))
                 (if encoding
                     (push (cons file (if (equal encoding "utf8-b64")
                                          (concat (base64-encode-string raw t)
                                                  (if (string-suffix-p "\n" bytes) "\n" ""))
                                        raw))
                           changes)
                   (unless ledger
                     (setq ledger file)
                     (insert (magic-studio-text--utf8 bytes)))
                   (magic-studio-text--inline (plist-get node :line) old value))))))
         draft spans)
        (when ledger
          (push (cons ledger (encode-coding-string (buffer-string) 'utf-8-unix)) changes)))
      changes)))

(defun magic-studio-text--unchanged (file original)
  (let ((visitor (find-buffer-visiting file)))
    (when (and visitor (buffer-modified-p visitor))
      (user-error "Unsaved source edits in %s" (buffer-name visitor))))
  (unless (equal original (magic-studio-text--file file))
    (user-error "Source changed outside this editor.  Review %s" file)))

(defun magic-studio-text--stage (file bytes mode)
  (let ((temp (make-temp-file (expand-file-name ".magic-edit-" (file-name-directory file))))
        (coding-system-for-write 'no-conversion)
        (write-region-annotate-functions nil)
        (write-region-post-annotation-function nil)
        (write-region-inhibit-fsync nil)
        ok)
    (unwind-protect
        (progn
          (write-region bytes nil temp nil 'silent)
          (set-file-modes temp mode)
          (let ((attrs (file-extended-attributes file)))
            (unless (equal attrs (file-extended-attributes temp))
              (set-file-extended-attributes temp attrs))
            (unless (and (equal attrs (file-extended-attributes temp))
                         (= (file-attribute-group-id (file-attributes temp 'integer))
                            (file-attribute-group-id (file-attributes file 'integer))))
              (user-error "Cannot preserve file permissions for %s" file)))
          (unless (equal (plist-get (magic-studio-text--file temp) :bytes) bytes)
            (user-error "Failed staging verification for %s" file))
          (setq ok t)
          temp)
      (unless ok (delete-file temp)))))

(defun magic-studio-text--commit (changes draft)
  "Stage changed files beside their originals, then replace one at a time.
Check the full snapshot before committing.  On ordinary errors roll back
our replacements, respecting concurrent changes.  No cross-file crash
atomicity is implied."
  (let ((file-name-handler-alist nil)
        temps staged written done)
    (unwind-protect
        (progn
          (magic-studio-text--time "preflight"
            (dolist (entry magic-studio-text--files)
              (magic-studio-text--unchanged (car entry) (cdr entry))))
          (magic-studio-text--time "stage"
            (pcase-dolist (`(,file . ,new) changes)
              (let* ((old (cdr (assoc file magic-studio-text--files)))
                     (attrs (plist-get old :attributes))
                     (mode (file-modes file)))
                (unless (and (= (user-uid) (file-attribute-user-id attrs))
                             (/= 0 (logand mode #o200)) (= 0 (logand mode #o7000)))
                  (user-error "Unsafe ownership or permissions for %s" file))
                (let ((temp (magic-studio-text--stage file new mode)))
                  (push temp temps)
                  (push (list file old temp new mode) staged)))))
          (let ((inhibit-quit t))
            (magic-studio-text--time "replace"
              (pcase-dolist (`(,file ,old ,temp ,_new ,_mode) staged)
                (magic-studio-text--unchanged file old)
                (rename-file temp file t)
                (push (assoc file staged) written)))
            (magic-studio-text--time "verify"
              (let ((fresh (magic-studio-text--snapshot magic-studio-text--dir)))
                (dolist (entry magic-studio-text--files)
                  (let* ((file (car entry)) (new (assoc file changes))
                         (saved (cdr (assoc file (cdr fresh)))))
                    (unless (if new (equal (cdr new) (plist-get saved :bytes))
                              (equal saved (cdr entry)))
                      (user-error "Source changed while saving %s" file))))
                (unless (equal (mapcar (lambda (n) (plist-get n :value)) draft)
                               (mapcar (lambda (n) (plist-get n :value)) (car fresh)))
                  (user-error "Saved literals differ from draft"))
                (setq magic-studio-text--files (cdr fresh))
                (let ((nodes (car fresh)))
                  (dolist (s magic-studio-text--spans)
                    (when (magic-studio-text--node s)
                      (overlay-put s 'magic-node (pop nodes)))))
                (setq done t)))))
      (let ((inhibit-quit t) conflicts)
        (unless done
          (magic-studio-text--time "rollback"
            (pcase-dolist (`(,file ,old ,_temp ,new ,mode) written)
              (condition-case nil
                  (if (equal new (plist-get (magic-studio-text--file file) :bytes))
                      (let ((temp (magic-studio-text--stage file (plist-get old :bytes) mode)))
                        (push temp temps)
                        (rename-file temp file t))
                    (push file conflicts))
                (error (push file conflicts))))))
        (dolist (temp temps)
          (when (file-exists-p temp) (delete-file temp)))
        (when conflicts (error "Partial save.  Inspect %S before retrying" conflicts))))))

(defun magic-studio-text-save ()
  "Persist changed Text nodes to their original physical sources."
  (interactive)
  (magic-studio-text--time "save"
    (let* ((draft (magic-studio-text-draft))
           (changes (magic-studio-text--changes draft)))
      (when changes
        (magic-studio-text--commit changes draft)
        ;; Emacs undo compares recorded modtimes when restoring the clean
        ;; flag.  A non-file buffer otherwise keeps the same zero forever.
        (set-visited-file-modtime (current-time)))
      (set-buffer-modified-p nil)
      (message "Magic saved %d changed source file(s)" (length changes))
      (when changes
        ;; A view refresh cannot roll back a verified save.  Let edits
        ;; made from a hook count as a new draft.
        (condition-case err
            (magic-studio-text--time "after-save"
              (save-current-buffer (run-hooks 'magic-studio-text-after-save-hook)))
          (error (display-warning 'magic-studio-text
                                  (format "Source saved.  Refresh failed.  %s"
                                          (error-message-string err))))))
      t)))

(defun magic-studio-text--can-kill ()
  (or (not (buffer-modified-p))
      (yes-or-no-p "Discard unsaved Magic template edits? ")))

(defun magic-studio-text-quit ()
  "Leave the editor, confirming before discarding unsaved literals."
  (interactive)
  (when (magic-studio-text--can-kill)
    (set-buffer-modified-p nil)
    (quit-window t)))

(defun magic-studio-text--header ()
  "Describe the physical node under point."
  (let* ((path (replace-regexp-in-string
                "%" "%%" (abbreviate-file-name (or magic-studio-text--dir "")) t t))
         (node (and magic-studio-text--spans
                    (magic-studio-text--node (magic-studio-text--at))))
         (hole (eq (plist-get node :kind) 'hole))
         (value (and hole magic-studio-text--values
                     (gethash (plist-get node :value) magic-studio-text--values))))
    (if node
        (format " %s   %s · row %d · %s   " path
                (if hole
                    (format "Hole %s · %s" (plist-get node :value)
                            (if (stringp value) (format "%d chars" (length value)) "unbound"))
                  (format "Text · %s" (or (plist-get node :encoding) "inline")))
                (plist-get node :ledger-line)
                (truncate-string-to-width (plist-get node :id) 8))
      (format " %s   Empty template   " path))))

(defvar magic-studio-text-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map [remap save-buffer] #'magic-studio-text-save)
    (define-key map (kbd "C-x C-s") #'magic-studio-text-save)
    (define-key map (kbd "C-c C-q") #'magic-studio-text-quit)
    (define-key map (kbd "C-c C-n") #'magic-studio-text-next-hole)
    (define-key map (kbd "C-c C-v") #'magic-studio-text-inspect-value)
    (define-key map (kbd "C-c C-p") #'magic-studio-text-preview)
    (define-key map (kbd "C-c C-l") #'magic-studio-text-ledger)
    (define-key map (kbd "C-c C-s") #'magic-studio-text-source)
    (define-key map (kbd "TAB") #'magic-studio-text-toggle)
    map))

(define-derived-mode magic-studio-text-mode text-mode "Magic Text"
  "Edit literals directly.  Protected Hole names expand with TAB.
Preview uses no provider and includes unsaved edits.  Source and ledger views
show the saved snapshot.  Writes check every physical file for conflicts.
\\{magic-studio-text-mode-map}"
  (visual-line-mode 1)
  (setq-local require-final-newline nil
              buffer-offer-save t
              buffer-auto-save-file-name nil
              header-line-format
              '((:eval (magic-studio-text--header))
                (:eval (if (and (bound-and-true-p magic-doom-mode) (bound-and-true-p evil-local-mode))
                           "J next Hole    TAB value    p preview    gd source    q back    ? actions"
                         "C-c C-n Hole   TAB value   C-c C-p preview   C-c C-q back   C-h m keys"))))
  (add-hook 'write-contents-functions #'magic-studio-text-save nil t)
  (add-hook 'kill-buffer-query-functions #'magic-studio-text--can-kill nil t))

;;;###autoload
(defun magic-studio-text-open (dir &optional values node-index offset)
  "Open DIR as an editable template.  Return its displayed buffer.
VALUES is an equal hash table mapping Hole names to supplied Text.
NODE-INDEX counts nodes from zero without the schema.  OFFSET is a
zero-based character offset in the specified node.  No dispatch occurs."
  (interactive "DTemplate directory: ")
  (magic-studio-text--time "open"
    (let* ((root (magic-studio-text--local dir))
           (snapshot (magic-studio-text--snapshot root))
           (nodes (car snapshot))
           (node (nth (or node-index 0) nodes))
           (name (format "*Magic Text %s*" (file-name-nondirectory root))))
      (when (and node-index (or (< node-index 0) (not node)))
        (user-error "Unknown template node %s" node-index))
      (let ((buffer (generate-new-buffer name)))
        (with-current-buffer buffer
          (magic-studio-text-mode)
          (setq magic-studio-text--dir root
                magic-studio-text--values values
                magic-studio-text--files (cdr snapshot))
          (buffer-disable-undo)
          (magic-studio-text--layout nodes)
          (set-buffer-modified-p nil)
          (buffer-enable-undo)
          (unless nodes (setq buffer-read-only t))
          (when node
            (let ((span (cl-find node magic-studio-text--spans :key #'magic-studio-text--node)))
              (goto-char (min (overlay-end span)
                              (+ (overlay-start span) (max 0 (or offset 0))))))))
        (pop-to-buffer-same-window buffer)))))

(provide 'magic-studio-text)
;;; magic-studio-text.el ends here
