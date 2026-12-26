;;; magic-inputs.el --- Inspect the evidence supplied to a call -*- lexical-binding:t -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

(require 'magic-execution)

(defvar-local magic-inputs--report nil)
(defvar-local magic-inputs--expanded nil)

(defun magic-inputs--sources (input key text)
  (when input
    (let ((items (cdr (assoc key (magic-repl--input-provenance input)))))
      (when (and items (equal text (magic-repl--inventory-text items))) (copy-tree items)))))

(defun magic-inputs--item (key text input arg field row)
  (let* ((override (and row (assoc key (plist-get row :edits))))
         (from (and (not override) (plist-get field :from)))
         (parent (and input (assoc arg (magic-repl--input-parents input))))
         (sources (if override (copy-tree (cdr (assoc key (plist-get row :sources))))
                    (magic-inputs--sources input arg text)))
         (kind (cond (override "execution edit")
                     (from (format "answer %02d" from))
                     (sources (format "%d candidates" (length sources)))
                     ((and (integerp (cadr parent)) (magic-repl--affixes (cddr parent) text))
                      (format "prompt answer %02d" (cadr parent)))
                     ((plist-get field :literal) "fixed text")
                     ((and field arg) (concat "argument " arg))
                     ((and input (assoc arg (magic-repl--input-provenance input))) "edited after capture")
                     (t "supplied text"))))
    (list :key key :value text :kind kind :from from :sources sources :before (copy-tree sources)
          :prompt-step (when (and (integerp (cadr parent)) (magic-repl--affixes (cddr parent) text))
                         (cadr parent)))))

(defun magic-inputs-report (input &optional run row record)
  "Describe materialized inputs without inferring origins from similar text.
For an execution give RUN and ROW. RECORD supplies measured usage if present."
  (let* ((fields (and row (plist-get (plist-get row :step) :fields)))
         (values (if row (plist-get row :inputs) (magic-repl--context input)))
         (items (cl-loop for key in (if fields (mapcar (lambda (f) (plist-get f :hole)) fields)
                                      (magic-repl--slots input))
                         for f = (seq-find (lambda (field) (equal (plist-get field :hole) key)) fields)
                         for arg = (if f (plist-get f :argument) key)
                         collect (magic-inputs--item key (cdr (assoc key values)) input arg f row)))
         (seen (make-hash-table :test 'equal)) (duplicate 0) (excluded 0) (chars 0))
    (dolist (item items)
      (cl-incf chars (length (plist-get item :value)))
      (let ((sources (plist-get item :sources)))
        (cl-incf excluded (seq-count (lambda (s) (not (plist-get s :included))) sources))
        (dolist (text (if sources (cl-loop for s in sources when (plist-get s :included)
                                           collect (plist-get s :text))
                        (list (plist-get item :value))))
          (when (and text (not (string-empty-p text)))
            (when (gethash text seen) (cl-incf duplicate (length text)))
            (puthash text t seen)))))
    (list :input input :run run :row row :items items :chars chars :duplicates duplicate :excluded excluded
          :tokens (magic-studio-history--get (plist-get record :usage) "input_tokens")
          :name (if row (plist-get (plist-get row :step) :operation) (symbol-name (magic-repl--input-name input))))))

(defun magic-inputs--value (item)
  (if (plist-get item :sources) (magic-repl--inventory-text (plist-get item :sources))
    (plist-get item :value)))

(defun magic-inputs--changed (report)
  (seq-filter (lambda (item) (not (equal (plist-get item :sources) (plist-get item :before))))
              (plist-get report :items)))

(defun magic-inputs--summary (text)
  (if text (truncate-string-to-width (string-clean-whitespace (substring text 0 (min (length text) 220)))
                                     (max 22 (- (window-width) 13)) nil nil "…")
    "Unbound"))

(defun magic-inputs--draw ()
  (let* ((r magic-inputs--report) (pos (point)) (inhibit-read-only t)
         (focus (get-text-property pos 'magic-source-item)) target
         (changed (magic-inputs--changed r)))
    (erase-buffer)
    (insert "\n  " (propertize (plist-get r :name) 'face 'magic-invocation-title)
            (if (plist-get r :read-only) "    Recorded" "    Inputs")
            (if changed (propertize "    Modified locally" 'face 'warning) "") "\n\n"
            (format "  Original   %d characters    %s    %d repeated characters\n"
                    (plist-get r :chars)
                    (if (plist-get r :rendered) "exclusions unknown"
                      (format "%d recorded exclusions" (plist-get r :excluded)))
                    (plist-get r :duplicates))
            (propertize
             (if (numberp (plist-get r :tokens)) (format "  %d input tokens reported for the whole call" (plist-get r :tokens))
               "  No provider token count for these inputs") 'face 'shadow) "\n\n")
    (dolist (item (plist-get r :items))
      (let ((start (point)) (value (magic-inputs--value item)))
        (insert "  " (propertize (format "⟨%s⟩" (plist-get item :key)) 'face 'magic-invocation-field)
                (format "   %s   ·   %d chars\n" (plist-get item :kind) (length value)))
        (if (plist-get item :sources)
            (dolist (s (plist-get item :sources))
              (let ((at (point)) (on (plist-get s :included)))
                (when (eq focus s) (setq target at))
                (insert (propertize (if on "    ✓  " "    –  ") 'face (if on 'success 'shadow))
                        (propertize (format "%s   %s" (plist-get s :id) (plist-get s :label))
                                    'face (if on 'bold 'shadow))
                        (format "   ·   %s   ·   %dc" (plist-get s :via) (length (plist-get s :text)))
                        (if (plist-get s :role) (format "   %s" (plist-get s :role)) "")
                        (if (numberp (plist-get s :score)) (format "   %.0f%%" (* 100 (plist-get s :score))) "") "\n")
                (when (memq s magic-inputs--expanded) (insert (plist-get s :text) "\n"))
                (put-text-property at (point) 'magic-source-item s)))
          (insert "      " (if (memq item magic-inputs--expanded) (or value "Unbound")
                             (magic-inputs--summary value)) "\n"))
        (put-text-property start (point) 'magic-input-item item)
        (insert "\n")))
    (insert (propertize "  Repeats count exact whole sources or values only. Toggling never sends a request.\n"
                        'face 'shadow))
    (goto-char (or target (min pos (point-max))))
    (set-buffer-modified-p nil)))

(defun magic-inputs-history ()
  "Inspect only the rendered components actually retained for this call."
  (interactive)
  (let* ((record (magic-studio-history-current))
         (parts (or (plist-get record :components) (plist-get record :messages)
                    (user-error "No rendered components retained for this call")))
         (seen (make-hash-table :test 'equal)) (duplicate 0) (total 0)
         (items (cl-loop for part in parts for i from 1
                         for text = (plist-get part :text) do
                         (cl-incf total (length text))
                         (when (gethash text seen) (cl-incf duplicate (length text)))
                         (puthash text t seen)
                         collect (list :key (format "%02d %s" i (plist-get part :role))
                                       :kind "rendered" :value text))))
    (pop-to-buffer-same-window (generate-new-buffer "*Magic recorded context*"))
    (magic-studio-inputs-mode)
    (setq magic-inputs--report
          (list :name (plist-get record :atom) :read-only t :rendered t :items items
                :chars total :duplicates duplicate
                :tokens (magic-studio-history--get (plist-get record :usage) "input_tokens")))
    (magic-inputs--draw)
    (goto-char (or (next-single-property-change 1 'magic-input-item) 1))))



(defun magic-inputs-inspect ()
  "Inspect this draft, the submission under point, or an execution step."
  (interactive)
  (let* ((run (and (derived-mode-p 'magic-studio-execution-mode) (magic-execution--get)))
         (row (and run (magic-execution--selected)))
         (saved (and (not run) (get-text-property (point) 'magic-input)))
         (input (if run (magic-execution-input run) (magic-repl--target-input)))
         (record (if row (and (eq (plist-get row :state) 'done)
                              (magic-execution--record run (car (plist-get row :attempts))))
                   (and saved (not (magic-repl--personal input)) (car (last (get-text-property (point) 'magic-records))))))
         (report (magic-inputs-report input run row record)))
    (when (and row (not (plist-get row :inputs)))
      (user-error "No materialized inputs. Resolve earlier steps or open a current preparation"))
    (setq report (append report (list :buffer (current-buffer) :read-only saved
                                      :version (if run (copy-tree row) (magic-repl--snapshot input)))))
    (pop-to-buffer-same-window (generate-new-buffer "*Magic context*"))
    (magic-studio-inputs-mode)
    (setq magic-inputs--report report)
    (magic-inputs--draw)
    (goto-char (or (next-single-property-change 1 'magic-input-item) 1))))

(defun magic-inputs-toggle ()
  "Temporarily exclude or restore this source in a local alternative."
  (interactive)
  (when (plist-get magic-inputs--report :read-only) (user-error "Recorded inputs are read only"))
  (let ((s (or (get-text-property (point) 'magic-source-item) (user-error "Choose a source row"))))
    (setf (plist-get s :included) (not (plist-get s :included)))
    (magic-inputs--draw)))

(defun magic-inputs-expand ()
  (interactive)
  (let ((s (or (get-text-property (point) 'magic-source-item)
               (get-text-property (point) 'magic-input-item) (user-error "Choose an input"))))
    (if (memq s magic-inputs--expanded) (setq magic-inputs--expanded (delq s magic-inputs--expanded))
      (push s magic-inputs--expanded))
    (magic-inputs--draw)))

(defun magic-inputs--find-producer (step)
  (let ((pos (point-min)))
    (while (and (< pos (point-max)) (not (eq (car-safe (get-text-property pos 'magic-result)) step)))
      (setq pos (next-single-property-change pos 'magic-result nil (point-max))))
    (and (< pos (point-max)) pos)))

(defun magic-inputs-visit ()
  (interactive)
  (let* ((s (get-text-property (point) 'magic-source-item))
         (item (get-text-property (point) 'magic-input-item))
         (run (plist-get magic-inputs--report :run)))
    (cond ((magic-object-p (plist-get s :object)) (magic-object-visit (plist-get s :object)))
          ((plist-get item :from)
           (let ((row (cl-find (plist-get item :from) (magic-execution-rows run)
                               :key (lambda (r) (plist-get r :id)))))
             (magic-execution-show run)
             (goto-char (or (text-property-any 1 (point-max) 'magic-execution-row row) 1))))
          ((plist-get item :prompt-step)
           (let* ((step (plist-get item :prompt-step))
                  (buffer (if run (magic-repl--session-prompt (magic-execution-session run))
                            (plist-get magic-inputs--report :buffer))))
             (unless (buffer-live-p buffer) (user-error "Source prompt closed"))
             (let ((pos (with-current-buffer buffer
                          (magic-inputs--find-producer step))))
               (unless pos (user-error "No visible producer for this captured answer"))
               (pop-to-buffer buffer) (goto-char pos))))
          (t (magic-inputs-expand)))))

(defun magic-inputs--rendered (report alternative)
  (let* ((row (plist-get report :row)) (input (plist-get report :version))
         (values (cl-loop for item in (plist-get report :items)
                          collect (cons (plist-get item :key) (if alternative (magic-inputs--value item)
                                                               (plist-get item :value)))))
         (prep (cond (row (if alternative (magic-library-prepare (intern (plist-get report :name)) values)
                            (or (plist-get input :prepared) (user-error "No historical preparation"))))
                     ((magic-repl--personal input)
                      (let* ((file (plist-get (magic-repl--input-entry input) :file))
                             (magic-composition--parent-directory (and file (file-name-directory file))))
                        (magic-composition--call (magic-repl--personal input) values t)))
                     ((eq (plist-get (magic-repl--input-entry input) :kind) 'atom)
                      (magic-library-prepare (magic-repl--input-name input) values))
                     (t (user-error "Compare a declared Atom or personal Molecule")))))
    (mapconcat (lambda (part) (format "%s\n%s" (alist-get 'role part) (alist-get 'text part)))
               (alist-get 'components (magic-studio-prepared--read prep)) "\n\n")))

(defun magic-inputs-compare ()
  "Compare rendered requests. For personal programs this previews the first call."
  (interactive)
  (when (plist-get magic-inputs--report :read-only) (user-error "Inspect the recorded prompt from the transcript"))
  (magic-studio-compare-text (magic-inputs--rendered magic-inputs--report nil)
                             (magic-inputs--rendered magic-inputs--report t) "Original" "Local alternative"))

(defun magic-inputs-apply ()
  "Apply this selection to a matching draft or fork the selected execution."
  (interactive)
  (let* ((r magic-inputs--report) (changes (magic-inputs--changed r))
         (run (plist-get r :run)) (row (plist-get r :row)) (source (plist-get r :buffer)))
    (when (or (null changes) (plist-get r :read-only)) (user-error "No pending changes"))
    (unless (buffer-live-p source) (user-error "Original view closed"))
    (dolist (item changes)
      (dolist (s (plist-get item :sources))
        (when (and (plist-get s :included) (magic-object-p (plist-get s :object)))
          (magic-object-check (plist-get s :object)))))
    (if run
        (progn
          (unless (equal (plist-get r :version) row) (user-error "Step changed since inspection"))
          (let* ((child (magic-execution-fork run row))
                 (target (cl-find (plist-get row :id) (magic-execution-rows child) :key (lambda (x) (plist-get x :id)))))
            (dolist (item changes)
              (let ((key (plist-get item :key)))
                (magic-execution-change child target key (magic-inputs--value item))
                (cl-pushnew key (plist-get target :selection-keys) :test #'equal)
                (setf (alist-get key (plist-get target :sources) nil nil #'equal) (copy-tree (plist-get item :sources)))))
            (magic-execution-show child)))
      (with-current-buffer source
        (unless (equal (plist-get r :version) (magic-repl--sync (magic-repl--session)))
          (user-error "Draft changed since inspection")))
      (pop-to-buffer-same-window source)
      (dolist (item changes)
        (magic-repl-bind (plist-get item :key) (magic-inputs--value item) nil (copy-tree (plist-get item :sources)))))))

(defvar-keymap magic-studio-inputs-mode-map
  "x" #'magic-inputs-toggle "RET" #'magic-inputs-visit "TAB" #'magic-inputs-expand
  "=" #'magic-inputs-compare "a" #'magic-inputs-apply "?" #'magic-studio-actions "q" #'quit-window)

(define-derived-mode magic-studio-inputs-mode special-mode "Magic Inputs"
  "Inspect exact materialized inputs and their recorded sources."
  (setq-local header-line-format
              '(:eval (if (plist-get magic-inputs--report :read-only)
                          "  Recorded context    TAB expand    q back"
                        "  Context    RET source    TAB expand    x exclude/restore    = compare    a apply    q back")))
  (visual-line-mode 1)
  (hl-line-mode 1))

(provide 'magic-inputs)
;;; magic-inputs.el ends here
