;;; magic-studio-compose.el --- Link two worksheets and export ordinary Lisp -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; One explicit edge.  Link an entire successful answer to a Hole by
;; identity.  No inference, prompt matching, implicit graph or runtime.
;;; Code:
(require 'magic-studio-worksheet)
(require 'pp)

(defvar-local magic-studio-compose--answers nil
  "Confirmed responses indexed by actual call ID, private to this sheet.")

(defun magic-studio-compose--state ()
  "Snapshot both the authored boundaries and the current active bindings."
  (unless (derived-mode-p 'magic-studio-worksheet-mode) (user-error "Expected a live worksheet"))
  (magic-studio-worksheet--check magic-studio-worksheet--name magic-studio-worksheet--tier)
  (let* ((parts (magic-studio-worksheet--parts))
         (values (magic-studio-worksheet--bindings parts)))
    (dolist (pair values)
      (unless (and (string-match-p "\\`[A-Za-z_][A-Za-z0-9_]*\\'" (car pair))
                   (stringp (cdr pair)))
        (user-error "Invalid worksheet Hole")))
    (list :name (copy-sequence magic-studio-worksheet--name)
          :tier (copy-sequence magic-studio-worksheet--tier)
          :parts parts :values (mapcar (lambda (pair) (cons (car pair) (copy-sequence (cdr pair))))
                                       values))))

(defun magic-studio-compose--json (value)
  "Compare decoded JSON objects independent of key order, preserving arrays."
  (cond ((hash-table-p value)
         (cons 'object
               (cl-loop for key in (sort (hash-table-keys value) #'string<)
                        collect (cons key (magic-studio-compose--json (gethash key value))))))
        ((vectorp value) (vconcat (mapcar #'magic-studio-compose--json value)))
        (t value)))

(defun magic-studio-compose--remember (item state record origin)
  "Verify RECORD against the exact ITEM and the associated authored STATE."
  (magic-studio-worksheet--time "verify source call"
    (magic-studio-prepared--read item)
    (let* ((expected (json-parse-string (magic-studio-prepared-json item)))
           (actual (plist-get record :bundle))
           (id (plist-get record :id)) (text (plist-get record :text))
           (result (magic-studio-history--get (plist-get record :raw) "result")))
      (unless (and (stringp id) (not (string-empty-p id)) (stringp text)
                   (equal (plist-get record :status) "ok")
                   (hash-table-p actual) (equal (gethash "call_id" actual) id)
                   (hash-table-p result) (eq t (gethash "ok" result))
                   (equal (gethash "text" result) text))
        (user-error "Need a successful native call, its dispatch, call ID and original answer"))
      ;; Execution assigns the only request field allowed to change.
      (puthash "call_id" id expected)
      (unless (equal (magic-studio-compose--json expected) (magic-studio-compose--json actual))
        (user-error "Dispatch differs. Check the Atom, tier, roles, Hole names, values and settings"))
      (let ((prior (cdr (assoc id magic-studio-compose--answers))))
        (when (and prior (not (and (equal (plist-get prior :state) state)
                                   (equal (plist-get prior :text) text))))
          (user-error "Conflicting association for call %s" id))
        (unless prior
          (push (cons (copy-sequence id)
                      (list :state state :prepared item :origin origin
                            :text (substring-no-properties text)))
                magic-studio-compose--answers))
        id))))

(defun magic-studio-compose--callback (sheet item)
  "Capture the state at preparation, before a later edit or execution."
  (let ((state (with-current-buffer sheet (magic-studio-compose--state))))
    (lambda (record)
      (magic-studio-worksheet-result sheet record)
      (when (and (buffer-live-p sheet) (equal (plist-get record :status) "ok"))
        (with-current-buffer sheet
          (when (derived-mode-p 'magic-studio-worksheet-mode)
            (magic-studio-compose--remember item state record 'prepared)))))))

(defun magic-studio-compose-associate (record)
  "Explicitly verify current worksheet boundaries against retained RECORD.
Interactively use the original recording imported into this sheet.  This
checks the dispatch against a local reconstruction, without sending it."
  (interactive (list magic-studio-worksheet--record))
  (unless record (user-error "Import a successful call and extract its original named inputs first"))
  (magic-studio-worksheet--time "associate retained call"
    (let* ((state (magic-studio-compose--state))
           (item (apply #'magic-studio-prepare-components
                        (plist-get state :name) (plist-get state :tier)
                        (magic-studio-worksheet--render)))
           (id (magic-studio-compose--remember item state record 'reconstructed)))
      (message "Verified %s against the reconstructed worksheet" id)
      id)))

(defun magic-studio-compose--answer (source id)
  (unless (and (buffer-live-p source) (not (eq (current-buffer) source)))
    (user-error "Select another live worksheet"))
  (with-current-buffer source
    (let ((entry (cdr (assoc id magic-studio-compose--answers))))
      (unless (and entry (not magic-studio-compose--link)
                   (equal (plist-get entry :state) (magic-studio-compose--state)))
        (user-error "No matching answer for this source revision. Check the source sheet"))
      (magic-studio-prepared--read (plist-get entry :prepared))
      entry)))

(defun magic-studio-compose--choose ()
  (let ((key (magic-studio-worksheet--key)) (target (current-buffer)) options)
    (dolist (sheet (buffer-list))
      (unless (eq sheet target)
        (with-current-buffer sheet
          (when (and (derived-mode-p 'magic-studio-worksheet-mode) (not magic-studio-compose--link))
            (dolist (entry magic-studio-compose--answers)
              (push (list (format "%s   %s   %s" (buffer-name) magic-studio-worksheet--name
                                  (car entry))
                          sheet (car entry)) options))))))
    (unless options (user-error "First run another worksheet, or verify its imported call with C-c C-a"))
    (cons key (cdr (assoc (completing-read "Use answer from: " options nil t nil 'no-history)
                          options)))))

(defun magic-studio-compose-link (key source call-id)
  "Feed the actual CALL-ID answer of SOURCE into this worksheet's Hole KEY.
All occurrences share the new value.  The original example stays private."
  (interactive (magic-studio-compose--choose))
  (magic-studio-worksheet--time "link answer"
    (let* ((entry (magic-studio-compose--answer source call-id))
           (state (magic-studio-compose--state))
           (name (plist-get (plist-get entry :state) :name)))
      (unless (assoc key (plist-get state :values)) (user-error "Choose an active Hole"))
      (when (equal name (plist-get state :name)) (user-error "Give the two Atoms different names"))
      (when (and magic-studio-compose--link (not (equal key (plist-get magic-studio-compose--link :key))))
        (user-error "C-c u detaches the existing link first"))
      (magic-studio-worksheet-bind key (plist-get entry :text))
      (setq magic-studio-compose--link
            (list :key (copy-sequence key) :source source :id (copy-sequence call-id)
                  :answer entry :target (magic-studio-compose--state)))
      (force-mode-line-update)
      (message "%s → ⟨%s⟩   C-c i inspect   C-c C-e export" name key)
      magic-studio-compose--link)))

(defun magic-studio-compose-unlink ()
  "Detach the source and keep the current input as ordinary private Text."
  (interactive)
  (unless magic-studio-compose--link (user-error "No link in this worksheet"))
  (setq magic-studio-compose--link nil)
  (force-mode-line-update)
  (message "Detached the link. C-c b o restores the original example"))

(defun magic-studio-compose-check ()
  "Return this sheet's link only while both exact snapshots are current."
  (magic-studio-worksheet--time "check linked sheets"
    (let ((link magic-studio-compose--link))
      (unless link (user-error "Use C-c l on a Hole to link a successful answer first"))
      (unless (and (eq (plist-get link :answer)
                       (magic-studio-compose--answer (plist-get link :source) (plist-get link :id)))
                   (equal (plist-get link :target) (magic-studio-compose--state))
                   (equal (gethash (plist-get link :key) magic-studio-worksheet--values)
                          (plist-get (plist-get link :answer) :text)))
        (user-error "Linked inputs or structure changed. C-c l relinks, C-c u detaches"))
      link)))

(defun magic-studio-compose-inspect ()
  "Show this link's exact source preparation and original response."
  (interactive)
  (let* ((link (magic-studio-compose-check))
         (entry (plist-get link :answer))
         (item (plist-get entry :prepared))
         (buffer (generate-new-buffer "*Magic worksheet link*")))
    (with-current-buffer buffer
      (insert (format "%s   →   ⟨%s⟩\nCall  %s\nPreparation  %s\nSHA-256  %s\n\n"
                      (buffer-name (plist-get link :source)) (plist-get link :key)
                      (plist-get link :id) (plist-get entry :origin) (magic-studio-prepared-digest item))
              (magic-studio-prepared-json item) "\n\nAnswer\n" (plist-get entry :text))
      (goto-char (point-min))
      (special-mode)
      (buffer-disable-undo))
    (pop-to-buffer-same-window buffer)
    buffer))

(defun magic-studio-compose--declaration (state function)
  (let ((name (plist-get state :name)))
    (format "(magic-defatom %s\n  :template %S%s\n  :tier %S)\n"
            function name (if (assq 'system (plist-get state :parts))
                          (format "\n  :system %S" (concat name "-system")) "")
            (plist-get state :tier))))

(defun magic-studio-compose--call (state function prefix &optional linked)
  (cons function
        (cl-loop for (key . _) in (plist-get state :values)
                 append (list (intern (concat ":" key))
                              (if (equal key linked) 'answer (intern (concat prefix key)))))))

(defun magic-studio-compose--program (name a b key)
  "Generate plain Elisp from identifiers and declarations only."
  (let* ((first (magic-studio-compose--call a (intern (concat name "--first")) "first-"))
         (second (magic-studio-compose--call b (intern (concat name "--second")) "second-" key))
         (args (cl-loop for call in (list first second)
                        append (cl-loop for (_ arg) on (cdr call) by #'cddr
                                        unless (eq arg 'answer) collect arg)))
         (root (intern (concat name "--template-root")))
         (print-length nil) (print-level nil))
    (concat ";;; -*- lexical-binding: t; -*-\n(require 'magic)\n\n"
            (format "(defconst %s (file-name-directory (or load-file-name buffer-file-name)))\n\n" root)
            (magic-studio-compose--declaration a (car first)) "\n"
            (magic-studio-compose--declaration b (car second)) "\n"
            (pp-to-string
             `(defun ,(intern name) ,args
                ,(format "Run %s, then fill the %s input.\nThe destination Hole is %s."
                         (car first) (car second) key)
                ,@(when args
                    (list `(unless (and ,@(mapcar (lambda (arg) `(stringp ,arg)) args))
                             (user-error "Supply Text for every external Hole"))))
                (let* ((magic-env (cons :template-path (cons ,root magic-env)))
                       (magic-current-arm nil)
                       (answer ,first))
                  ,second))))))

(defun magic-studio-compose--stores (state)
  (let ((name (plist-get state :name)))
    (mapcar (lambda (part)
              (cons (if (eq (car part) 'system) (concat name "-system") name) (cdr part)))
            (plist-get state :parts))))

(defun magic-studio-compose--check-literals (source stores)
  "Catch known example or answer copies left as literal Text in STORES."
  (magic-studio-worksheet--time "check exported literals"
    (let (private)
      (dolist (sheet (list source (current-buffer)))
        (with-current-buffer sheet
          (dolist (table (list magic-studio-worksheet--examples magic-studio-worksheet--values
                               (plist-get magic-studio-worksheet--record :values)))
            (when (hash-table-p table)
              (maphash (lambda (_ value) (push value private)) table)))
          (dolist (reply magic-studio-worksheet--responses) (push (cdr reply) private))))
      (setq private (delete-dups (delq nil private)))
      (dolist (store stores)
        (dolist (node (cdr store))
          (when-let ((literal (alist-get 'text node)))
            (when (seq-some (lambda (value)
                              (and (not (string-empty-p value)) (string-search value literal)))
                            private)
              (user-error "An input or answer also occurs in literal Text of %s. Extract it first"
                          (car store)))))))))

(defun magic-studio-compose-export (directory name)
  "Export this checked pair as a standalone NAME.el in new local DIRECTORY.
All literal Text is exported.  Extract every private occurrence first."
  (interactive
   (list (read-directory-name "New directory (writes all literal Text): ")
         (read-string "Molecule name: ")))
  (magic-studio-worksheet--time "export linked pair"
    (magic-studio-worksheet--check name "generation")
    (let* ((link (magic-studio-compose-check))
           (a (plist-get (plist-get link :answer) :state))
           (b (plist-get link :target))
           (stores (append (magic-studio-compose--stores a) (magic-studio-compose--stores b)))
           (names (cons name (mapcar #'car stores)))
           (root (directory-file-name (expand-file-name directory))))
      (unless (and (cl-every (lambda (n) (<= (length n) 64)) names)
                   (= (length names) (length (delete-dups (copy-sequence names)))))
        (user-error "Use distinct Atom, system template and Molecule names of at most 64 characters"))
      (when (or (file-remote-p root) (file-exists-p root) (file-symlink-p root))
        (user-error "Choose a new local directory. Existing paths are never replaced"))
      (magic-studio-compose--check-literals (plist-get link :source) stores)
      (let ((program (magic-studio-compose--program name a b (plist-get link :key)))
            (file-name-handler-alist nil))
        (with-file-modes #o700
          (make-directory root)
          (make-directory (expand-file-name "templates" root))
          (dolist (store stores)
            (magic-studio-worksheet--store root (car store) (cdr store)))
          (magic-studio-worksheet--write (expand-file-name (concat name ".el") root) program)))
      (message "Exported %s to %s. No calls made" name root)
      root)))

(provide 'magic-studio-compose)
;;; magic-studio-compose.el ends here
