;;; magic-composition.el --- Design reusable prompt procedures -*- lexical-binding:t -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

(require 'magic-repl)
(require 'json)

(require 'xdg)
(require 'magic-studio-actions)
(defconst magic-composition-default-directory
  (expand-file-name "magic-elisp/personal/" (xdg-data-home))
  "Durable default, independent of Doom's cache and Emacs runtime directory.")

(defcustom magic-composition-directory magic-composition-default-directory
  "Writable personal source library. Use a permanent local directory."
  :type 'directory :group 'editing)

(defcustom magic-composition-libraries nil
  "Additional explicitly selected local libraries, in search order."
  :type '(repeat directory) :group 'editing)

(defvar magic-composition--resolving nil)
(defvar magic-composition--parent-directory nil)
(defvar-local magic-composition--file nil)
(defvar-local magic-composition--changes nil)

(defun magic-composition--legacy ()
  (when (equal (expand-file-name magic-composition-directory)
               (expand-file-name magic-composition-default-directory))
    (list (locate-user-emacs-file "magic/personal/"))))

(defun magic-composition-directories ()
  (delete-dups (mapcar (lambda (dir)
                         (when (file-remote-p dir) (user-error "Use local Magic libraries"))
                         (file-name-as-directory (expand-file-name dir)))
                       (delq nil (append (list magic-composition--parent-directory magic-composition-directory)
                                         magic-composition-libraries (magic-composition--legacy))))))

(defun magic-composition-add-library (directory)
  "Make a project library available for this session, without executing files."
  (interactive "DAdd local Magic library: ")
  (when (or (file-remote-p directory) (not (file-directory-p directory)))
    (user-error "Choose a local directory"))
  (cl-pushnew (file-name-as-directory (expand-file-name directory)) magic-composition-libraries :test #'equal))

(defun magic-composition-migrate ()
  "Copy older personal programs and review profiles. Never remove or overwrite."
  (interactive)
  (let ((count 0) (skipped 0))
    (dolist (root (delete-dups (magic-composition--legacy)))
      (dolist (sub '("" "reviews/"))
        (let ((dir (expand-file-name sub root)) (dest (expand-file-name sub magic-composition-directory)))
          (when (file-directory-p dir)
            (dolist (filename (directory-files dir nil "\\.json\\'"))
              (let ((from (expand-file-name filename dir)) (to (expand-file-name filename dest)))
                (if (or (file-exists-p to) (file-symlink-p from) (not (file-regular-p from)))
                    (cl-incf skipped)
                  (unless (file-directory-p dest) (make-directory dest t) (set-file-modes dest #o700))
                  (copy-file from to nil)
                  (set-file-modes to #o600)
                  (cl-incf count))))))))
    (message "Copied %d · left %d existing or nonregular files alone" count skipped)
    count))


(defvar-local magic-composition--steps nil)
(defvar-local magic-composition--name nil)
(defvar-local magic-composition--origin nil)
(defvar-local magic-composition--expanded nil)
(defvar magic-composition--shortcuts (make-sparse-keymap))

(defun magic-composition--identifier (name)
  (unless (and (stringp name) (string-match-p "\\`[a-zA-Z][a-zA-Z0-9-]*\\'" name)
               (not (member name '("nil" "t" "prompt"))) (not (string-prefix-p "step-" name)))
    (user-error "Use a name starting with a letter, then letters, digits or hyphens"))
  name)

(defun magic-composition--path (name)
  (expand-file-name (concat (magic-composition--identifier name) ".json") magic-composition-directory))

(defun magic-composition--active (steps)
  "Trace explicit producer IDs backwards from the selected output."
  (let ((wanted (list (plist-get (car (last steps)) :id))) active)
    (dolist (step (reverse steps))
      (when (memq (plist-get step :id) wanted)
        (push step active)
        (dolist (field (plist-get step :fields))
          (when-let* ((id (plist-get field :from))) (cl-pushnew id wanted)))))
    active))

(defun magic-composition--arguments (steps)
  (delete-dups (cl-loop for step in steps append
                        (cl-loop for field in (plist-get step :fields)
                                 when (plist-get field :argument) collect (plist-get field :argument)))))

(defun magic-composition--check (steps)
  "Resolve and check ordered plans without evaluating generated Lisp."
  (let ((catalog (magic-library-catalog)) previous resolved)
    (unless steps (user-error "No steps"))
    (dolist (step steps)
      (let* ((id (plist-get step :id)) (op (plist-get step :operation))
             (ref (eq t (plist-get step :reference)))
             (entry (if ref (magic-composition--entry op)
                      (seq-find (lambda (item) (equal (symbol-name (plist-get item :name)) op)) catalog)))
             (fields (plist-get step :fields)))
        (unless (and (memq (plist-get step :reference) '(nil t)) (integerp id) (> id (or (car previous) 0)) (eq (plist-get entry :kind) (if ref 'personal 'atom))
                     (equal (plist-get entry :holes) (mapcar (lambda (f) (plist-get f :hole)) fields)))
          (user-error "Revisit step %s · %s needs a known definition with matching inputs" id op))
        (dolist (f fields)
          (unless (and (= 1 (cl-count-if (lambda (k) (plist-get f k)) '(:from :argument :literal)))
                       (cond ((plist-get f :from)
                              (and (memq (plist-get f :from) previous)
                                   (stringp (plist-get f :before)) (stringp (plist-get f :after))))
                             ((plist-get f :argument) (magic-composition--identifier (plist-get f :argument)))
                             (t (stringp (plist-get f :literal)))))
            (user-error "Resolve step %s ⟨%s⟩ with a, f or b" id (plist-get f :hole))))
        (push (if ref (plist-put (copy-sequence step) :children (plist-get entry :steps)) step) resolved)
        (push id previous)))
    (nreverse resolved)))

(defun magic-composition--find (name)
  (let ((base (concat (magic-composition--identifier name) ".json")))
    (or (cl-loop for directory in (magic-composition-directories)
                 for path = (expand-file-name base directory)
                 when (file-regular-p path) return path)
        (user-error "No saved personal operation %s" name))))

(defun magic-composition--entry (name &optional file)
  (when (member name magic-composition--resolving)
    (user-error "Circular personal operation · %s"
                (string-join (reverse (cons name magic-composition--resolving)) " → ")))
  (let* ((magic-composition--resolving (cons name magic-composition--resolving))
         (path (or file (magic-composition--find name)))
         (magic-composition--parent-directory (file-name-directory path)))
    (when (file-remote-p path) (user-error "Open a local program file"))
    (with-temp-buffer
      (insert-file-contents path)
      (let* ((doc (json-parse-buffer :object-type 'plist :array-type 'list))
             (steps (magic-composition--check (plist-get doc :steps)))
             (args (magic-composition--arguments steps)))
        (unless (and (memq (plist-get doc :version) '(1 2)) args
                     (equal steps (magic-composition--active steps)))
          (user-error "Incompatible personal operation %s" name))
        (list :name (intern (magic-composition--identifier name)) :kind 'personal :family 'personal
              :file path :holes args :steps steps
              :description (format "Personal · %s" (mapconcat (lambda (s) (plist-get s :operation))
                                                               steps " → ")))))))

(defun magic-composition-entries ()
  "List personal operations without running or loading any generated code."
  (let (seen result)
    (dolist (directory (magic-composition-directories))
      (when (file-directory-p directory)
        (dolist (file (directory-files directory t "^[^.].*\\.json\\'"))
          (let ((name (file-name-base file)))
            (unless (member name seen)
              (push name seen)
              (condition-case err (push (magic-composition--entry name file) result)
                (error (message "Skipping %s · %s" file (error-message-string err)))))))))
    (nreverse result)))

(defun magic-composition--flatten (steps)
  "Inline checked references. Remap local step IDs, arguments and wrapped links."
  (if (not (seq-some (lambda (s) (plist-get s :reference)) steps)) steps
    (let ((number 0) output)
      (cl-labels
          ((walk (program bindings path)
             (let (ids)
               (dolist (step program)
                 (let* ((name (plist-get step :operation))
                        (fields
                         (cl-loop for field in (plist-get step :fields)
                                  for hole = (plist-get field :hole)
                                  for arg = (plist-get field :argument)
                                  for source = (plist-get field :from)
                                  collect
                                  (cond (source (list :hole hole :from (cdr (assq source ids))
                                                      :before (plist-get field :before) :after (plist-get field :after)))
                                        ((and arg bindings)
                                         (let ((provider (seq-find (lambda (f) (equal (plist-get f :hole) arg)) bindings)))
                                           (unless provider (user-error "Unknown argument %s in %s" arg name))
                                           (plist-put (copy-sequence provider) :hole hole)))
                                        (t (copy-sequence field)))))
                        (id (if (plist-get step :reference)
                                (walk (plist-get step :children) fields (append path (list name)))
                              (push (list :id (cl-incf number) :operation name :fields fields :path path) output)
                              number)))
                   (push (cons (plist-get step :id) id) ids)))
               (cdar ids))))
        (walk steps nil nil)
        (nreverse output)))))

(defun magic-composition--arguments-for (step arguments results)
  "Resolve one step using external ARGUMENTS and completed RESULTS only."
  (cl-loop for f in (plist-get step :fields) for source = (plist-get f :from)
           for arg = (plist-get f :argument)
           for value = (cond (source
                              (let ((prior (cdr (assq source results))))
                                (unless (stringp prior) (user-error "Step %s is incomplete" source))
                                (concat (plist-get f :before) prior (plist-get f :after))))
                             (arg (cdr (assoc arg arguments)))
                             (t (plist-get f :literal)))
           unless (stringp value) do (user-error "Missing ⟨%s⟩" (or arg (plist-get f :hole)))
           collect (cons (plist-get f :hole) (substring-no-properties value))))

(defun magic-composition--call (steps arguments &optional preview)
  "Resolve all signatures up front. PREVIEW stops before the first call."
  (let ((plan (magic-composition--flatten (magic-composition--check steps))) results)
    (dolist (arg (magic-composition--arguments plan))
      (unless (stringp (cdr (assoc arg arguments))) (user-error "Missing ⟨%s⟩" arg)))
    (catch 'prepared
      (dolist (step plan)
        (let ((op (intern-soft (plist-get step :operation)))
              (values (magic-composition--arguments-for step arguments results)))
          (when preview (throw 'prepared (magic-library-prepare op values)))
          (push (cons (plist-get step :id) (magic-library-call op values)) results)))
      (cdar results))))


(defun magic-composition-call (name arguments &optional preview)
  "Run the saved NAME with an alist of Text ARGUMENTS, or PREVIEW its first call."
  (let* ((entry (magic-composition--entry name))
         (magic-composition--parent-directory (file-name-directory (plist-get entry :file))))
    (magic-composition--call (plist-get entry :steps) arguments preview)))

(defun magic-composition--form (name steps)
  "Produce an editable Lisp projection of exactly the active STEPS."
  (setq steps (magic-composition--flatten (magic-composition--check steps)))
  (let ((var (lambda (id) (intern (format "step-%d" id)))))
    `(defun ,(intern (magic-composition--identifier name))
         ,(mapcar #'intern (magic-composition--arguments steps))
       (let* ,(cl-loop for step in steps collect
                       (list (funcall var (plist-get step :id))
                             `(magic-library-call
                               ',(intern (plist-get step :operation))
                               (list ,@(cl-loop for f in (plist-get step :fields)
                                                collect
                                                `(cons ,(plist-get f :hole)
                                                       ,(cond ((plist-get f :from)
                                                               (magic-repl--wrap
                                                                (funcall var (plist-get f :from))
                                                                (cons (plist-get f :before) (plist-get f :after))))
                                                              ((plist-get f :argument) (intern (plist-get f :argument)))
                                                              (t (plist-get f :literal)))))))))
         ,(funcall var (plist-get (car (last steps)) :id))))))

(defun magic-composition--capture (input)
  (let ((n (magic-repl--input-step input)))
    (list :id n :operation (symbol-name (magic-repl--input-name input))
          :reference (and (magic-repl--personal input) t)
          :children (magic-repl--personal input)
          :fields
          (cl-loop for hole in (magic-repl--slots input)
                   for value = (cdr (assoc hole (magic-repl--context input)))
                   for parent = (assoc hole (magic-repl--input-parents input))
                   for wrap = (and parent (magic-repl--affixes (cddr parent) value))
                   collect
                   (append (list :hole hole :sample value)
                           (cond ((or (eq (cadr parent) :literal) (magic-repl--detached parent value))
                                  (list :literal (substring-no-properties value)))
                                 ((and parent wrap)
                                  (list :from (cadr parent) :before (car wrap) :after (cdr wrap)))
                                 (parent (list :unresolved (cadr parent)))
                                 (t (list :argument (format "input-%d-%s" n hole)))))))))

(defun magic-composition--redraw ()
  (let* ((inhibit-read-only t) (active (magic-composition--active magic-composition--steps))
         (args (magic-composition--arguments active))
         (calls (length (magic-composition--flatten active)))
         (selected (get-text-property (point) 'magic-field)) target first)
    (erase-buffer)
    (insert "\n  " (propertize (or magic-composition--name "New Molecule") 'face 'magic-invocation-title)
            (propertize (format "     %d step%s   ·   %d Atom call%s   ·   %d argument%s\n"
                                 (length active) (if (cdr active) "s" "") calls (if (= calls 1) "" "s")
                                 (length args) (if (= (length args) 1) "" "s")) 'face 'shadow))
    (when magic-composition--file
      (insert (propertize (concat "  " (abbreviate-file-name magic-composition--file) "\n") 'face 'shadow)))
    (insert "  " (if args (string-join args "   ") "Expose a Hole with a to save") "\n\n")
    (dolist (step magic-composition--steps)
      (let ((id (plist-get step :id)) (used (memq step active)))
        (insert (propertize (format "  %02d    %s%s\n" id (plist-get step :operation)
                                    (cond ((not used) "    · excluded")
                                          ((plist-get step :reference) "    · reference    E expand") (t "")))
                            'face (if used 'bold 'shadow)))
        (when used
          (dolist (f (plist-get step :fields))
            (let* ((pos (point)) (src (plist-get f :from))
                   (sample (or (plist-get f :literal) (plist-get f :sample)))
                   (around (and src (concat (plist-get f :before) (plist-get f :after)))))
              (unless first (setq first pos))
              (when (eq selected f) (setq target pos))
              (insert "        " (propertize (format "%-18s" (format "⟨%s⟩" (plist-get f :hole)))
                                            'face 'magic-invocation-field)
                      (cond (src (propertize (format "← %02d%s" src (if (string-empty-p around) "" " + text"))
                                             'face 'success))
                            ((plist-get f :literal) (propertize "Fixed" 'face 'warning))
                            ((plist-get f :argument) (concat "Argument   " (plist-get f :argument)))
                            (t (propertize "Edited · choose a binding" 'face 'error))) "\n")
              (when sample
                (insert "        " (propertize (if (memq f magic-composition--expanded) sample
                                                  (magic-repl--short sample)) 'face 'shadow) "\n"))
              (when (and src (not (string-empty-p around)))
                (insert "        " (format "%S  +  result  +  %S\n" (plist-get f :before) (plist-get f :after))))
              (add-text-properties pos (point) (list 'magic-field f 'magic-owner step)))) )
        (insert "\n")))
    (insert (propertize "  Only fixed text and text surrounding links are saved with the plan.\n" 'face 'shadow))
    (goto-char (or target first (point-min)))
    (set-buffer-modified-p nil)))

(defun magic-composition--field ()
  (or (get-text-property (point) 'magic-field) (user-error "Move to a Hole first")))

(defun magic-composition-next (&optional reverse)
  "Move between binding rows, skipping excluded attempts and samples."
  (interactive)
  (let ((pos (point-min)) (here (get-text-property (point) 'magic-field)) rows)
    (while (< pos (point-max))
      (let ((field (get-text-property pos 'magic-field)))
        (when field (push (cons field pos) rows)))
      (setq pos (next-single-property-change pos 'magic-field nil (point-max))))
    (unless rows (user-error "No editable bindings"))
    (unless reverse (setq rows (nreverse rows)))
    (goto-char (cdr (or (cadr (memq (assq here rows) rows)) (car rows))))))

(defun magic-composition-change (kind &optional value)
  "Change the selected binding to KIND. Supply VALUE for a noninteractive edit."
  (let* ((field (magic-composition--field)) (step (get-text-property (point) 'magic-owner))
         (sample (or (plist-get field :literal) (plist-get field :sample)))
         (binding
          (pcase kind
            ('argument (list :argument (magic-composition--identifier
                                       (or value (read-string "Argument: " (or (plist-get field :argument)
                                                                               (plist-get field :hole)) 'no-history)))))
            ('fixed (list :literal (or value sample (read-string "Fixed Text: " nil 'no-history))))
            ('edit (list :literal (or value (read-string "Fixed Text: " sample 'no-history))))
            ('answer
             (let ((earlier (cl-loop for s in magic-composition--steps until (eq s step)
                                     collect (number-to-string (plist-get s :id)))))
               (unless earlier (user-error "No earlier submission"))
               (list :from (or value (string-to-number (completing-read "Use answer: " earlier nil t)))
                     :before "" :after ""))))))
    (push (copy-tree magic-composition--steps) magic-composition--changes)
    (setcdr field (append (list (plist-get field :hole) :sample sample) binding))
    (magic-composition--redraw)))

(defun magic-composition-toggle ()
  (interactive)
  (let ((f (magic-composition--field)))
    (if (memq f magic-composition--expanded) (setq magic-composition--expanded (delq f magic-composition--expanded))
      (push f magic-composition--expanded)))
  (magic-composition--redraw))

(defun magic-composition-source ()
  "Inspect generated Lisp without evaluating it."
  (interactive)
  (let* ((magic-composition--parent-directory (and magic-composition--file (file-name-directory magic-composition--file)))
         (form (magic-composition--form (or magic-composition--name "my-operation")
                                       (magic-composition--active magic-composition--steps))))
    (pop-to-buffer-same-window (generate-new-buffer "*Magic composition source*"))
    (emacs-lisp-mode)
    (setq-local buffer-auto-save-file-name nil header-line-format "  Lisp draft · may include private fixed text")
    (let ((print-length nil) (print-level nil)) (insert (pp-to-string form)))
    (goto-char 1)))

(defun magic-composition--portable (steps)
  "Serialize only the chosen bindings. Never serialize demonstration values."
  (vconcat
   (cl-loop for s in steps collect
            (append (when (plist-get s :reference) '(:reference t))
                    (list :id (plist-get s :id) :operation (plist-get s :operation)
                  :fields
                  (vconcat
                   (cl-loop for f in (plist-get s :fields)
                            collect (append (list :hole (plist-get f :hole))
                                            (cond ((plist-get f :from)
                                                   (list :from (plist-get f :from)
                                                         :before (plist-get f :before) :after (plist-get f :after)))
                                                  ((plist-get f :argument) (list :argument (plist-get f :argument)))
                                                  (t (list :literal (plist-get f :literal))))))))))))

(defun magic-composition-write (name data)
  "Store JSON DATA under NAME in the selected personal directory."
  (let ((path (magic-composition--path name)) (coding-system-for-write 'utf-8-unix))
    (when (file-remote-p path) (user-error "Use a local source directory"))
    (when (seq-find (lambda (item) (equal (symbol-name (plist-get item :name)) name)) (magic-library-catalog))
      (user-error "A library entry already uses that name"))
    (when (and (file-exists-p path) (not (yes-or-no-p (format "Replace personal %s? " name))))
      (user-error "Kept existing operation"))
    (unless (file-directory-p magic-composition-directory)
      (make-directory magic-composition-directory t)
      (set-file-modes magic-composition-directory #o700))
    (let ((tmp (make-temp-file (expand-file-name ".saving-" magic-composition-directory))))
      (unwind-protect
          (progn (write-region data nil tmp nil 'silent) (rename-file tmp path t))
        (when (file-exists-p tmp) (delete-file tmp))))))

(defun magic-composition-save (name)
  "Save active steps in a private data file, excluding sample arguments."
  (interactive (list (or magic-composition--name (read-string "Save personal Molecule: " nil 'no-history))))
  (let* ((magic-composition-directory
          (if (and magic-composition--file (equal name magic-composition--name)
                   (not magic-composition--parent-directory)
                   (not (member (file-name-directory magic-composition--file) (magic-composition--legacy))))
              (file-name-directory magic-composition--file) magic-composition-directory))
         (magic-composition--resolving (list name))
         (magic-composition--parent-directory magic-composition-directory)
         (steps (magic-composition--check (magic-composition--active magic-composition--steps)))
         (version (if (seq-some (lambda (s) (plist-get s :reference)) steps) 2 1))
         (data (json-serialize (list :version version :steps (magic-composition--portable steps)))))
    (unless (magic-composition--arguments steps) (user-error "Expose at least one argument with a"))
    (magic-composition-write name data)
    (setq magic-composition--name name magic-composition--file (magic-composition--path name))
    (magic-composition--redraw)
    (message "Saved %s · r opens the invocation" name)))

(defun magic-composition-open (name)
  "Open saved NAME in a prompt without dispatching."
  (interactive (list (completing-read "Personal operation: "
                                      (mapcar (lambda (e) (symbol-name (plist-get e :name)))
                                              (magic-composition-entries)) nil t)))
  (magic-repl-use-entry (magic-composition--entry name) (or magic-composition--origin
                                                            (magic-repl--available))))

(defun magic-composition--bind-key (key file)
  (when (and (stringp file) (file-name-absolute-p file) (not (file-remote-p file))
             (not (lookup-key magic-composition--shortcuts key)))
    (define-key magic-composition--shortcuts key
                (lambda ()
                  (interactive)
                  (magic-repl-use-entry (magic-composition--entry (file-name-base file) file))))))

(defun magic-composition-load-shortcuts ()
  "Restore free keys from the personal source library without loading programs."
  (let ((dir (expand-file-name "shortcuts/" magic-composition-directory)))
    (when (and (not (file-remote-p dir)) (file-directory-p dir))
      (dolist (file (directory-files dir t "\\.json\\'"))
        (condition-case err
            (with-temp-buffer
              (insert-file-contents file)
              (let* ((d (json-parse-buffer :object-type 'plist))
                     (key (kbd (plist-get d :key))))
                (when (= (length key) 1) (magic-composition--bind-key key (plist-get d :file)))))
          (error (message "Skipped shortcut %s · %s" file (error-message-string err))))))))

(defun magic-composition-shortcut (key &optional temporary)
  "Save a key under the Magic launcher u prefix. Prefix means session only."
  (interactive "kPersonal shortcut under Magic u: \nP")
  (let ((file (or magic-composition--file (user-error "Save first")))
        (description (key-description key)))
    (unless (and (= (length key) 1) (not (lookup-key magic-composition--shortcuts key)))
      (user-error "Choose a single free key"))
    (unless temporary
      (let ((magic-composition-directory (expand-file-name "shortcuts/" magic-composition-directory)))
        (magic-composition-write (concat "key-" (secure-hash 'sha256 description))
                                 (json-serialize (list :key description :file file)))))
    (magic-composition--bind-key key file)
    (message "Magic → u %s opens %s%s" description magic-composition--name (if temporary " this session" ""))))

(defun magic-composition-argument () (interactive) (magic-composition-change 'argument))
(defun magic-composition-fixed () (interactive) (magic-composition-change 'fixed))
(defun magic-composition-link () (interactive) (magic-composition-change 'answer))
(defun magic-composition-edit-value () (interactive) (magic-composition-change 'edit))

(defun magic-composition-expand ()
  "Inline all active nested references into this design, leaving their files alone."
  (interactive)
  (let* ((magic-composition--parent-directory (and magic-composition--file (file-name-directory magic-composition--file)))
         (steps (magic-composition--check (magic-composition--active magic-composition--steps))))
    (unless (seq-some (lambda (s) (plist-get s :reference)) steps)
      (user-error "No nested references to expand"))
    (push (copy-tree magic-composition--steps) magic-composition--changes)
    (setq magic-composition--steps (magic-composition--flatten steps))
    (magic-composition--redraw)))

(defun magic-composition-undo ()
  "Restore the last binding edit or expansion in this design."
  (interactive)
  (unless magic-composition--changes (user-error "No earlier design here"))
  (setq magic-composition--steps (pop magic-composition--changes))
  (magic-composition--redraw))

(defun magic-composition-locate ()
  "Visit the program source in a normal file buffer."
  (interactive)
  (let ((file (if (derived-mode-p 'magic-studio-composition-mode) magic-composition--file
                (plist-get (magic-repl--input-entry (magic-repl--target-input)) :file))))
    (unless file (user-error "No saved source here"))
    (find-file-other-window file)))

(defun magic-composition-open-file (file)
  "Validate a local JSON program and open its editable design."
  (interactive "fOpen Magic source: ")
  (setq file (expand-file-name file))
  (let ((entry (magic-composition--entry (file-name-base file) file)))
    (magic-composition--design entry (magic-repl--available))))

(defun magic-composition--design (entry session)
  (pop-to-buffer-same-window (generate-new-buffer "*Magic composition*"))
  (magic-studio-composition-mode)
  (setq magic-composition--steps (copy-tree (plist-get entry :steps))
        magic-composition--origin session magic-composition--file (plist-get entry :file)
        magic-composition--name (when (plist-get entry :name) (symbol-name (plist-get entry :name))))
  (magic-composition--redraw))

(defun magic-composition-save-as (file)
  "Save an independent local copy at FILE, leaving the original source intact."
  (interactive (list (read-file-name "Save Molecule as: " magic-composition-directory)))
  (when (file-remote-p file) (user-error "Use a local source file"))
  (setq file (expand-file-name file))
  (unless (file-name-extension file) (setq file (concat file ".json")))
  (unless (equal (file-name-extension file) "json") (user-error "Use a .json file"))
  (let ((magic-composition-directory (file-name-directory file))
        (magic-composition--parent-directory (file-name-directory file)))
    (magic-composition-save (file-name-base file))))

(defun magic-composition--reopen ()
  (interactive)
  (unless magic-composition--file (user-error "Save first"))
  (magic-repl-use-entry (magic-composition--entry magic-composition--name magic-composition--file)
                        (or magic-composition--origin (magic-repl--available))))

(defun magic-composition--header ()
  (concat "  Molecule    "
          (mapconcat (lambda (item)
                       (let ((key (apply #'magic-studio-effective-key (cadr item) (cddr item))))
                         (when key (concat key " " (car item)))))
                     '(("argument" magic-composition-argument "a") ("fix" magic-composition-fixed "f")
                       ("edit" magic-composition-edit-value "e") ("link" magic-composition-link "b")
                       ("save" magic-composition-save "s" "SPC m s" "C-x C-s")
                       ("open" magic-composition--reopen "r") ("actions" magic-studio-actions "?"))
                     "   ")))

(defvar-keymap magic-studio-composition-mode-map
  "a" #'magic-composition-argument "f" #'magic-composition-fixed
  "b" #'magic-composition-link "e" #'magic-composition-edit-value
  "E" #'magic-composition-expand "u" #'magic-composition-undo
  "?" #'magic-studio-actions
  "TAB" #'magic-composition-next "<backtab>" (lambda () (interactive) (magic-composition-next t))
  "RET" #'magic-composition-toggle "p" #'magic-composition-source
  "s" #'magic-composition-save "C-x C-s" #'magic-composition-save
  "C-x C-w" #'magic-composition-save-as "S" #'magic-composition-save-as
  "o" #'magic-composition-open-file "L" #'magic-composition-locate
  "K" #'magic-composition-shortcut "r" #'magic-composition--reopen)

(define-derived-mode magic-studio-composition-mode special-mode "Magic Molecule"
  "Design the inputs and dependencies of a reusable operation.
TAB moves. RET shows the sample. E expands references and u undoes an edit."
  (hl-line-mode 1)
  (setq-local header-line-format '(:eval (magic-composition--header))
              buffer-auto-save-file-name nil))

(defun magic-composition-edit (&optional name)
  "Design a Molecule from the answer at point, or edit the current saved NAME."
  (interactive)
  (let* ((s (magic-repl--session))
         (entry (magic-repl--input-entry (magic-repl--session-input s)))
         (picked (get-text-property (point) 'magic-input))
         (saved (cond (name (magic-composition--entry name))
                      ((and (not picked) (plist-get entry :steps)) entry)))
         (items (reverse (ring-elements (magic-repl--session-history s))))
         (steps (or (plist-get saved :steps)
                    (cl-loop for item in items
                             while (or (not picked) (<= (magic-repl--input-step item)
                                                         (magic-repl--input-step picked)))
                             collect (magic-composition--capture item)))))
    (unless steps (user-error "Select a submission first"))
    (magic-composition--design (or saved (list :steps steps)) s)))


(provide 'magic-composition)
;;; magic-composition.el ends here
