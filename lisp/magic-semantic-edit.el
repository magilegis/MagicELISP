;;; magic-semantic-edit.el --- Act on verified passages -*- lexical-binding:t -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

(require 'magic-semantic)
(require 'magic-studio-compare)
(require 'magic-studio-actions)

(defvar-local magic-semantic-program nil "Current exact selection recipe.")
(defvar-local magic-semantic-result nil "The latest original observation for this buffer.")
(defvar-local magic-semantic-units nil "Checked text units in document order.")
(defvar-local magic-semantic-excluded nil "Units hidden by local review.")
(defvar-local magic-semantic--marks nil)
(defvar-local magic-semantic--request nil)
(defvar magic-semantic-roles
  '((action . "The action or command being requested or described.")
    (condition . "A condition limiting when the action applies.")
    (exception . "An explicit exception to that action or rule."))
  "Named roles for `magic-semantic-capture'.")
(defvar magic-semantic-descriptions
  '((argument . "A claim with the premises and qualifications needed to understand it.")
    (example . "An example and its immediate setup.")
    (objection . "An objection and the response to it.")))

(defun magic-define-text-object (name criterion)
  "Name a reusable description for focused and whole-document selection."
  (interactive (list (intern (read-string "Text object name: "))
                     (read-string "Describe the unit: " nil 'no-history)))
  (unless (and name (symbolp name) (not (string-blank-p (symbol-name name)))
               (stringp criterion) (not (string-blank-p criterion)))
    (user-error "Supply a name and a description"))
  (setf (alist-get name magic-semantic-descriptions) criterion))

(defun magic-semantic--criterion ()
  (let* ((key (completing-read "Unit or description: " magic-semantic-descriptions))
         (text (or (cdr (assoc-string key magic-semantic-descriptions)) key)))
    (when (string-blank-p text) (user-error "Describe the unit"))
    text))

(defun magic-semantic--local (unit &optional outer)
  (let ((obj (plist-get (plist-get unit (if outer :outer :inner)) :region)))
    (when (and obj (eq (magic-object-buffer obj) (current-buffer))
               (<= (point-min) (magic-object-start obj) (magic-object-end obj) (point-max)))
      (magic-object-check obj))))

(defun magic-semantic--objects (&optional include-excluded)
  (cl-loop for u in magic-semantic-units
           when (and (or include-excluded (not (memq u magic-semantic-excluded)))
                     (magic-semantic--local u))
           collect u))

(defun magic-semantic--at (&optional outer all)
  (let ((matches (cl-loop for unit in (magic-semantic--objects all)
                          for obj = (magic-semantic--local unit outer)
                          when (and obj (<= (magic-object-start obj) (point))
                                    (< (point) (magic-object-end obj))) collect unit)))
    (car (sort matches (lambda (a b)
                         (< (length (plist-get (plist-get a (if outer :outer :inner)) :quote))
                            (length (plist-get (plist-get b (if outer :outer :inner)) :quote))))))))

(defun magic-semantic-bounds (&optional outer)
  "Return checked (START . END) at point, suitable for ordinary Emacs commands."
  (let ((obj (magic-semantic--local (magic-semantic--at outer) outer)))
    (unless obj (user-error "No current semantic unit here"))
    (cons (magic-object-start obj) (magic-object-end obj))))

(defun magic-semantic-mark (&optional outer)
  "Mark the unit at point. With prefix include its surrounding context."
  (interactive "P")
  (pcase-let ((`(,beg . ,end) (magic-semantic-bounds outer)))
    (goto-char beg) (push-mark end nil t)))

(defun magic-semantic-narrow (&optional outer)
  "Narrow to the verified unit at point. With prefix include context."
  (interactive "P")
  (pcase-let ((`(,beg . ,end) (magic-semantic-bounds outer)))
    (narrow-to-region beg end)))

(defun magic-semantic-next (&optional backwards)
  "Move to the next retained unit, without performing inference."
  (interactive)
  (let* ((positions (mapcar (lambda (u) (magic-object-start (magic-semantic--local u)))
                            (magic-semantic--objects)))
         (next (seq-find (lambda (pos) (if backwards (< pos (point)) (> pos (point))))
                         (if backwards (reverse positions) positions))))
    (goto-char (or next (user-error "End of retained units")))))

(defun magic-semantic-previous () (interactive) (magic-semantic-next t))

(defface magic-semantic-target
  '((t :inherit highlight :underline t))
  "Checked inner range in the original document." :group 'editing)

(defcustom magic-semantic-show-roles t
  "Show a compact label beside each named capture."
  :type 'boolean :group 'editing)

(defun magic-semantic--paint ()
  (mapc #'delete-overlay magic-semantic--marks)
  (setq magic-semantic--marks nil)
  (dolist (unit (magic-semantic--objects))
    (let* ((obj (magic-semantic--local unit))
           (ov (make-overlay (magic-object-start obj) (magic-object-end obj))))
      (overlay-put ov 'face 'magic-semantic-target)
      (when-let* ((role (plist-get unit :name))
                  ((and magic-semantic-show-roles (not (eq role 'match)))))
        (overlay-put ov 'before-string (propertize (format "‹%s› " role)
                                                   'face 'font-lock-keyword-face)))
      (overlay-put ov 'help-echo (format "%s · M-x magic-semantic-mark or embark-act"
                                         (or (plist-get unit :name) "Text unit")))
      (push ov magic-semantic--marks))))

;; Named layers opt into an explicit dependency boundary. A tracked reading
;; retains the observation, never mutates its original snapshot, and creates
;; new region objects only after checking every required slice.
(defvar-local magic-semantic-layers nil)
(defvar-local magic-semantic-active-layers nil)

(defun magic-layer--track (span)
  (let ((obj (magic-semantic-value span)))
    (unless (and (magic-object-p obj) (eq (magic-object-buffer obj) (current-buffer)))
      (user-error "A tracked layer needs live passages in one buffer"))
    (list (copy-marker (magic-object-start obj) t)
          (copy-marker (magic-object-end obj) nil)
          (magic-object-text obj))))

(defun magic-layer--recover (slice)
  (pcase-let ((`(,a ,b ,text) slice))
    (when (and (eq (marker-buffer a) (current-buffer)) (eq (marker-buffer b) (current-buffer))
               (<= (point-min) a b (point-max))
               (= (- b a) (length text))
               (equal text (buffer-substring-no-properties a b)))
      (let ((o (magic-objects--span 'region (marker-position a) (marker-position b))))
        (list :object o :region o :quote text :start 0 :end (length text) :status :exact)))))

;; Locations survive a document edit even when a judgment no longer applies.
(defvar-local magic-semantic--latest nil)
(defvar-local magic-semantic--review-source nil)
(defvar-local magic-semantic--review-buffer nil)

(defun magic-layer--snapshot (scope)
  (list :scope scope :tick (buffer-chars-modified-tick) :result magic-semantic-result
        :items (cl-loop for u in magic-semantic-units
                        collect (list :role (plist-get u :name)
                                      :excluded (and (memq u magic-semantic-excluded) t)
                                      :start (magic-object-start (magic-semantic--local u))
                                      :slices (mapcar #'magic-layer--track
                                                      (append (list (plist-get u :inner) (plist-get u :outer))
                                                              (plist-get u :related)))))))

(defun magic-layer--observation (name layer entry)
  (let* ((slices (plist-get entry :slices)) (inner (car slices))
         (a (marker-position (car inner))) (b (marker-position (cadr inner)))
         (available (and a b (<= (point-min) (min a b) (max a b) (point-max))))
         (same (and available (<= a b) (equal (nth 2 inner) (buffer-substring-no-properties a b))))
         (location (cond ((not available) 'hidden) ((not same) 'edited)
                         ((equal a (plist-get entry :start)) 'unchanged) (t 'relocated)))
         (reason (cond ((not available) 'outside)
                       ((not same) 'text)
                       ((and (eq (plist-get layer :scope) 'document)
                             (not (= (plist-get layer :tick) (buffer-chars-modified-tick)))) 'document)
                       ((not (cl-every #'magic-layer--recover (cdr slices))) 'evidence))))
    (list :layer name :entry entry :location location :reason reason :scope (plist-get layer :scope)
          :excluded (plist-get entry :excluded) :original (nth 2 inner)
          :position (and available (min a b)) :end (and available (max a b)))))

(defun magic-semantic-observations (&optional names)
  "Report positions independently of semantic validity. No inference or edits."
  (let ((names (or names magic-semantic-active-layers)))
    (cl-loop for (name . layer) in (if names
                                      (mapcar (lambda (n) (or (assoc n magic-semantic-layers)
                                                              (user-error "Unknown layer %s" n))) names)
                                    (list (cons "Current" magic-semantic--latest)))
             append (mapcar (lambda (entry) (magic-layer--observation name layer entry))
                            (plist-get layer :items)))))

(defun magic-semantic--review-rows ()
  (unless (buffer-live-p magic-semantic--review-source) (user-error "Source buffer closed"))
  (with-current-buffer magic-semantic--review-source (magic-semantic-observations)))

(defun magic-semantic-review-refresh ()
  (interactive)
  (let* ((current (get-text-property (point) 'magic-observation))
         (rows (magic-semantic--review-rows))
         (review (seq-count (lambda (r) (plist-get r :reason)) rows))
         (moved (seq-count (lambda (r) (and (eq (plist-get r :location) 'relocated)
                                             (not (plist-get r :reason)))) rows))
         (inhibit-read-only t) focus first)
    (erase-buffer)
    (insert "\n  " (propertize (buffer-name magic-semantic--review-source)
                              'face '(:inherit font-lock-function-name-face :weight bold :height 1.2))
            (format "    %d unchanged    %d relocated    " (- (length rows) review moved) moved)
            (propertize (format "%d for review" review) 'face (if (> review 0) 'warning 'success)) "\n\n")
    (cl-loop for row in rows for i from 1
             for entry = (plist-get row :entry)
             for reason = (plist-get row :reason)
             do (let ((start (point)))
                  (unless first (setq first start))
                  (when (eq entry (plist-get current :entry)) (setq focus start))
                  (insert (format "  %02d   " i)
                          (propertize (format "%-12s" (plist-get row :location))
                                      'face (if reason 'warning 'success))
                          (format "%s  ·  %s" (plist-get row :layer) (or (plist-get entry :role) "passage"))
                          (if reason (propertize (format "   Review %s" reason) 'face 'warning)
                            (propertize (format "   %s checked" (plist-get row :scope)) 'face 'shadow))
                          (if (plist-get row :excluded) "   excluded" "") "\n       "
                          (truncate-string-to-width (string-clean-whitespace (plist-get row :original))
                                                    (max 30 (- (window-width) 12)) nil nil "…") "\n\n")
                  (put-text-property start (point) 'magic-observation row)))
    (goto-char (or focus first (point-min)))
    (set-buffer-modified-p nil)))

(defun magic-semantic-review-visit (&optional compare)
  "Visit only a marker, never authorize editing based on stale evidence."
  (interactive)
  (let* ((original (get-text-property (point) 'magic-observation))
         (row (seq-find (lambda (r) (eq (plist-get original :entry) (plist-get r :entry)))
                        (magic-semantic--review-rows)))
         (start (plist-get row :position)))
    (unless start (user-error "Location hidden, unavailable or superseded. Refresh the list"))
    (if compare
        (let* ((slices (plist-get (plist-get row :entry) :slices))
               (fragment (if (eq (plist-get row :reason) 'evidence)
                             (with-current-buffer magic-semantic--review-source
                               (seq-find (lambda (s) (not (magic-layer--recover s))) (cdr slices)))
                           (car slices)))
               (a (marker-position (car fragment))) (b (marker-position (cadr fragment))))
          (unless (and a b) (user-error "Evidence location is unavailable"))
          (magic-studio-compare-text (nth 2 fragment)
                                     (with-current-buffer magic-semantic--review-source
                                       (unless (<= (point-min) (min a b) (max a b) (point-max))
                                         (user-error "Evidence lies outside the current narrowing"))
                                       (buffer-substring-no-properties (min a b) (max a b)))
                                     "Captured" "Current location"))
      (pop-to-buffer magic-semantic--review-source)
      (goto-char start)
      (when (plist-get row :reason) (message "Approximate location · review %s" (plist-get row :reason))))))

(defun magic-semantic-review-diff () (interactive) (magic-semantic-review-visit t))

(defvar-keymap magic-studio-observations-mode-map
  "RET" #'magic-semantic-review-visit "=" #'magic-semantic-review-diff
  "g" #'magic-semantic-review-refresh "q" #'quit-window)

(define-derived-mode magic-studio-observations-mode special-mode "Magic Observations"
  "Inspect previous observations without making them current evidence."
  (setq-local header-line-format "  Observations    RET visit    = compare text    g refresh    q back")
  (hl-line-mode 1))

(defun magic-semantic-review ()
  "Review current and stale positions for this source, including exclusions."
  (interactive)
  (let ((source (current-buffer)))
    (unless (magic-semantic-observations) (user-error "No observed passages here"))
    (unless (buffer-live-p magic-semantic--review-buffer)
      (setq magic-semantic--review-buffer (generate-new-buffer "*Magic observations*")))
    (pop-to-buffer magic-semantic--review-buffer)
    (unless (derived-mode-p 'magic-studio-observations-mode) (magic-studio-observations-mode))
    (setq magic-semantic--review-source source)
    (magic-semantic-review-refresh)))


(defun magic-layer--units (name)
  (let ((layer (or (alist-get name magic-semantic-layers nil nil #'equal)
                   (user-error "Unknown layer %s" name))) items)
    (when (or (eq (plist-get layer :scope) 'anchor)
              (= (buffer-chars-modified-tick) (plist-get layer :tick)))
      (dolist (entry (plist-get layer :items))
        (let ((spans (mapcar #'magic-layer--recover (plist-get entry :slices))))
          (when (cl-every #'identity spans)
            (push (list :name (or (plist-get entry :role) name) :layer name :track entry
                        :inner (car spans) :outer (cadr spans) :related (cddr spans))
                  items)))))
    (nreverse items)))

(defun magic-layer (name)
  "Return fresh checked regions included in NAME. Never rerun inference."
  (cl-loop for u in (magic-layer--units name)
           unless (plist-get (plist-get u :track) :excluded)
           collect (plist-get (plist-get u :inner) :region)))

(defun magic-layer--refresh ()
  (let ((units (cl-loop for name in magic-semantic-active-layers append (magic-layer--units name))))
    (setq magic-semantic-units
          (sort units (lambda (a b) (< (magic-object-start (magic-semantic--local a))
                                      (magic-object-start (magic-semantic--local b)))))
          magic-semantic-excluded (seq-filter (lambda (u) (plist-get (plist-get u :track) :excluded))
                                              magic-semantic-units))
    (magic-semantic--paint)))

(defun magic-semantic--changed (&rest _)
  (if magic-semantic-active-layers (magic-layer--refresh) (magic-semantic-clear))
  (when (and (buffer-live-p magic-semantic--review-buffer) (get-buffer-window magic-semantic--review-buffer))
    (with-current-buffer magic-semantic--review-buffer (magic-semantic-review-refresh))))

(defun magic-semantic-display-layers (names)
  "Activate one or more comma-separated stored interpretations in this buffer."
  (interactive (list (completing-read-multiple "Layers: " magic-semantic-layers nil t)))
  (unless (and names (cl-every (lambda (n) (assoc n magic-semantic-layers)) names))
    (user-error "Choose stored layers first"))
  (setq magic-semantic-active-layers (delete-dups (copy-sequence names)))
  (magic-semantic-mode 1)
  (magic-layer--refresh)
  (let ((total (cl-loop for n in names sum (length (plist-get (cdr (assoc n magic-semantic-layers)) :items)))))
    (message "%d checked · %d excluded · %d stale or outside narrowing"
             (length (magic-semantic--objects)) (length magic-semantic-excluded)
             (- total (length magic-semantic-units)))))

(defun magic-semantic-save-layer (name &optional scope)
  "Keep current units as NAME. By default depend on the exact outer and
related passages. With a prefix depend on the entire document revision."
  (interactive (list (read-string "Layer name: ") (if current-prefix-arg 'document 'anchor)))
  (unless (and name magic-semantic-units (not (string-blank-p (format "%s" name)))
               (memq scope '(nil anchor document)))
    (user-error "Choose a name, active units and a scope"))
  (when (and (called-interactively-p 'interactive) (assoc name magic-semantic-layers)
             (not (yes-or-no-p "Replace this layer? "))) (user-error "Kept layer"))
  (setf (alist-get name magic-semantic-layers nil nil #'equal)
        (magic-layer--snapshot (or scope 'anchor)))
  (magic-semantic-display-layers (list name)))

(defun magic-layer--filter (left right test)
  (mapc #'magic-object-check (append left right))
  (seq-filter (lambda (a)
                (cl-some (lambda (b)
                           (and (eq (magic-object-buffer a) (magic-object-buffer b))
                                (funcall test (magic-object-start a) (magic-object-end a)
                                         (magic-object-start b) (magic-object-end b)))) right)) left))

(defun magic-intersection (left right)
  "Return the original LEFT objects overlapping any RIGHT passage."
  (magic-layer--filter left right (lambda (a b c d) (and (< a d) (< c b)))))

(defun magic-difference (left right)
  "Return LEFT objects that do not overlap any RIGHT passage."
  (let ((common (magic-intersection left right)))
    (seq-remove (lambda (o) (memq o common)) left)))

(defun magic-within (left right)
  "Return LEFT objects fully contained in at least one RIGHT passage."
  (magic-layer--filter left right (lambda (a b c d) (<= c a b d))))


(defun magic-semantic-toggle ()
  "Exclude or restore the occurrence at point locally, keeping the observation."
  (interactive)
  (let ((u (or (magic-semantic--at nil t) (user-error "No retained unit here"))))
    (if (memq u magic-semantic-excluded)
        (setq magic-semantic-excluded (delq u magic-semantic-excluded))
      (push u magic-semantic-excluded))
    (when-let* ((track (plist-get u :track)))
      (setf (plist-get track :excluded) (and (memq u magic-semantic-excluded) t)))
    (magic-semantic--paint)))

(defun magic-semantic-clear (&rest _)
  "Drop live ranges when the document changes. Retain the observation."
  (interactive)
  (mapc #'delete-overlay magic-semantic--marks)
  (setq magic-semantic--marks nil magic-semantic-units nil magic-semantic-excluded nil
        magic-semantic--request nil)
  (setq magic-semantic-active-layers nil)
  (remove-hook 'after-change-functions #'magic-semantic--changed t)
  (when (bound-and-true-p magic-semantic-mode) (magic-semantic-mode -1)))

(defvar-keymap magic-semantic-mode-map
  "C-c M-s n" #'magic-semantic-next "C-c M-s p" #'magic-semantic-previous
  "C-c M-s m" #'magic-semantic-mark "C-c M-s j" #'magic-semantic-jump
  "C-c M-s x" #'magic-semantic-toggle "C-c M-s q" #'magic-semantic-clear)

(define-minor-mode magic-semantic-mode
  "Navigate the active document's checked semantic ranges."
  :lighter " Magic·Text"
  (if magic-semantic-mode
      (add-hook 'after-change-functions #'magic-semantic--changed nil t)
    (magic-semantic-clear)))

(defun magic-semantic-install (result)
  "Make verified matches from RESULT available in the current buffer.
The inner target of a role capture is the quote. Its anchor is the outer target."
  (let* ((units (or (mapcar #'copy-sequence (plist-get result :extents))
                    (cl-loop for m in (plist-get result :matches)
                             for a = (plist-get m :anchor)
                             collect (list :name (plist-get m :role) :inner m
                                           :outer (magic-semantic--span (plist-get m :object)
                                                                         (plist-get a :start) (plist-get a :end))))))
         (here (sort (seq-filter #'magic-semantic--local units)
                     (lambda (a b) (< (magic-object-start (magic-semantic--local a))
                                      (magic-object-start (magic-semantic--local b)))))))
    (unless (or here (null units)) (user-error "No verified regions belong to this buffer"))
    (let ((ticket magic-semantic--request))
      (magic-semantic-clear)
      (setq magic-semantic--request ticket))
    (setq magic-semantic-result result magic-semantic-units here
          magic-semantic-program (plist-get result :program))
    (setq magic-semantic--latest (and here (magic-layer--snapshot 'document)))
    (cl-loop for unit in here for item in (plist-get magic-semantic--latest :items)
             do (nconc unit (list :track item)))
    (when here (magic-semantic-mode 1) (magic-semantic--paint))
    (message "Magic · %d verified here · %d unresolved" (length here) (length (plist-get result :rejected)))
    here))

(declare-function consult--read "consult")
(declare-function consult--lookup-cdr "consult")
(declare-function consult--jump-preview "consult")

(defun magic-semantic--pick (items)
  (unless items (user-error "No retained locations"))
  (let ((rows (cl-loop for (label . object) in items for i from 1
                       for o = (magic-object-check object)
                       for source = (with-current-buffer (magic-object-buffer o)
                                      (format "%s:%d" (buffer-name) (line-number-at-pos (magic-object-start o) t)))
                       collect (cons (format "%03d  %-12s  %s  %s" i label source
                                             (truncate-string-to-width
                                              (string-clean-whitespace (magic-object-text o)) 85 nil nil "…")) o))))
    (if (and (require 'consult nil t) (fboundp 'consult--read) (fboundp 'consult--jump-preview) (fboundp 'consult--lookup-cdr))
        (let ((state (consult--jump-preview)))
          (consult--read rows :prompt "Passage: " :sort nil :require-match t :lookup #'consult--lookup-cdr
                         :state (lambda (action obj)
                                  (funcall state action
                                           (when obj
                                             (magic-object-check obj)
                                             (with-current-buffer (magic-object-buffer obj)
                                               (copy-marker (magic-object-start obj))))))))
      (cdr (assoc (completing-read "Passage: " rows nil t) rows)))))

(defun magic-semantic-jump ()
  "Browse retained passages with Consult previews or ordinary completion."
  (interactive)
  (magic-object-visit
   (magic-semantic--pick
    (cl-loop for u in (magic-semantic--objects)
             collect (cons (or (plist-get u :name) "unit") (magic-semantic--local u))))))

(defun magic-semantic-related ()
  "Visit separately located supporting passages for the current unit."
  (interactive)
  (let ((links (plist-get (magic-semantic--at) :related)))
    (magic-object-visit
     (magic-semantic--pick (mapcar (lambda (s) (cons "related" (magic-semantic-value s))) links)))))

(defun magic-semantic--review (source read)
  "Prepare READ and replay its delivered record against the same SOURCE."
  (let* ((buffer (magic-object-buffer source)) (ticket (list source))
         (item (funcall read t nil)))
    (with-current-buffer buffer (setq magic-semantic--request ticket))
    (magic-studio-inspect-prepared
     item (lambda (record)
            (when (and (buffer-live-p buffer) (equal (plist-get record :status) "ok"))
              (with-current-buffer buffer
                (when (eq ticket magic-semantic--request)
                  (magic-object-check source)
                  (magic-semantic-install (funcall read nil record)))))))
    (setq-local magic-studio-prepared--independent t)))

(defun magic-semantic--source ()
  (if (use-region-p) (magic-objects-region) (magic-objects-buffer)))

(defun magic-semantic-find (criterion)
  "Prepare exact matches for CRITERION in the region or accessible buffer."
  (interactive (list (read-string "Find passages: " nil 'no-history)))
  (when (string-blank-p criterion) (user-error "Describe the passages"))
  (let ((source (magic-semantic--source)))
    (magic-semantic--review source (lambda (preview record)
                                     (magic-find-passages criterion source :preview preview :record record)))))

(defun magic-semantic-objects (&optional outer)
  "Collect currently included original objects for other Emacs operations."
  (delq nil (mapcar (lambda (unit) (magic-semantic--local unit outer)) (magic-semantic--objects))))

(autoload 'magic-repl-from-document "magic-repl" nil t)
(defun magic-semantic-to-prompt (&optional outer)
  "Give a new Ask the included ranges and keep exclusions for local inspection."
  (interactive "P")
  (let* ((inventory
          (cl-loop for u in (magic-semantic--objects t) for i from 1
                   for obj = (magic-semantic--local u outer)
                   when obj collect
                   (list :id (format "s%04d" i) :object obj :label (magic-object-label obj)
                         :text (magic-object-text obj) :via (if outer 'semantic-context 'semantic)
                         :role (plist-get u :name) :included (not (memq u magic-semantic-excluded)))))
         (objects (cl-loop for row in inventory when (plist-get row :included) collect (plist-get row :object))))
    (unless objects (user-error "No checked regions to pass on"))
    (magic-repl-from-document objects inventory)))

(defvar magic-composition-directory)
(declare-function magic-composition-write "magic-composition")
(declare-function magic-composition--path "magic-composition")

(defun magic-semantic-project (projection)
  "Project the included live selection, or the complete original evidence."
  (pcase projection
    ('verified (magic-fields magic-semantic-result))
    ('included (magic-semantic-objects))
    ('context (magic-semantic-objects t))
    ('role (mapcar (lambda (u) (plist-get u :name)) (magic-semantic--objects)))
    ('text (mapcar #'magic-object-text (magic-semantic-objects)))
    ('coordinates (mapcar (lambda (o) (list (magic-object-buffer o) (magic-object-start o)
                                             (magic-object-end o))) (magic-semantic-objects)))
    (_ (user-error "Unknown projection"))))

(defun magic-semantic-plan (replacement &optional verified)
  "Review a literal REPLACEMENT for included matches. Prefix uses all verified.
A saved projection is used by default. Review never commits the plan."
  (interactive (list (read-string "Replace with: " (plist-get magic-semantic-program :replacement)
                                  'no-history)
                     (if current-prefix-arg 'verified (plist-get magic-semantic-program :projection))))
  (unless magic-semantic-program (user-error "Run magic-semantic-select in this buffer first"))
  (when magic-semantic-active-layers (user-error "Revisit the original occurrence search before planning"))
  (let* ((projection (if (or (eq verified 'verified) (consp verified)) 'verified 'included))
         (items (magic-semantic-project projection))
         (literal (plist-get magic-semantic-program :literal)))
    (unless (and items (cl-every (lambda (obj) (and (magic-object-p obj)
                                                    (eq (magic-object-buffer obj) (current-buffer))
                                                    (equal literal (magic-object-text obj)))) items))
      (user-error "No current exact selection for this recipe"))
    (setq magic-semantic-program
          (map-merge 'plist magic-semantic-program (list :replacement replacement :projection projection)))
    (let ((plan (magic-edit-plan items (lambda (_) replacement))))
      (magic-macro-show-plan plan)
      (setq-local header-line-format
                  (format "  %s · %d proposed   RET source    C-c C-c apply    q leave"
                          projection (plist-get plan :count)))
      plan)))

(defun magic-semantic-save-edit (name)
  "Save an occurrence search and its reviewed literal substitution as NAME."
  (interactive (list (read-string "Save edit program: " nil 'no-history)))
  (require 'magic-composition)
  (let* ((program (or magic-semantic-program
                      (and (bound-and-true-p magic-macro--plan)
                           (buffer-local-value 'magic-semantic-program (plist-get magic-macro--plan :buffer)))))
         (magic-composition-directory (expand-file-name "edits/" magic-composition-directory)))
    (unless (stringp (plist-get program :replacement)) (user-error "Review a replacement first"))
    (magic-composition-write
     name (json-serialize (list :version 1 :literal (plist-get program :literal)
                                :criterion (plist-get program :criterion)
                                :replacement (plist-get program :replacement)
                                :projection (symbol-name (plist-get program :projection)))))
    (message "Saved %s · use magic-semantic-run-edit on another region or buffer" name)))

(defun magic-semantic-run-edit (name)
  "Reacquire a region or buffer and prepare a saved selection without editing."
  (interactive
   (progn
     (require 'magic-composition)
     (let ((dir (expand-file-name "edits/" magic-composition-directory)))
       (unless (file-directory-p dir) (user-error "No saved edit programs"))
       (list (completing-read "Edit program: " (mapcar #'file-name-base
                                                        (directory-files dir nil "\\.json\\'")) nil t)))))
  (require 'magic-composition)
  (let* ((magic-composition-directory (expand-file-name "edits/" magic-composition-directory))
         (doc (with-temp-buffer (insert-file-contents (magic-composition--path name))
                                (json-parse-buffer :object-type 'plist))))
    (unless (and (equal (plist-get doc :version) 1) (stringp (plist-get doc :criterion))
                 (stringp (plist-get doc :replacement)) (stringp (plist-get doc :literal))
                 (member (plist-get doc :projection) '("included" "verified")))
      (user-error "Invalid edit program"))
    (setf (plist-get doc :projection) (intern (plist-get doc :projection)))
    (magic-semantic-select (plist-get doc :literal) (plist-get doc :criterion) doc)))

;;;###autoload
(defun magic-try ()
  "Preview a semantic selection in a fresh sample buffer.
No model is called until you explicitly submit the request."
  (interactive)
  (pop-to-buffer-same-window (generate-new-buffer "*Try Magic*"))
  (text-mode)
  (insert "I can send the patch if you need it.\n\n"
          "I will send the patch by Friday.\n")
  (goto-char (point-min))
  (set-buffer-modified-p nil)
  (magic-semantic-select "send" "Select a commitment, not an offer."))

;;;###autoload
(defun magic-semantic-select (literal criterion &optional program)
  "Select exactly LITERAL in the contexts described by CRITERION."
  (interactive (list (read-string "Literal text: " (thing-at-point 'symbol t) 'no-history)
                     (read-string "Select occurrences where: " nil 'no-history)))
  (when (string-blank-p criterion) (user-error "Supply an occurrence criterion"))
  (let ((source (magic-semantic--source)))
    (unless (magic-find-occurrences source literal) (user-error "No literal matches in this selection"))
    (magic-semantic--review
     source (lambda (preview record)
              (let ((result (magic-select-occurrences criterion source literal :preview preview :record record)))
                (if preview result
                  (plist-put result :program (or program (list :literal literal :criterion criterion
                                                               :projection 'included)))))))))


(defun magic-semantic-capture (&optional roles)
  "Prepare named ROLES, defaulting to `magic-semantic-roles'."
  (interactive)
  (let ((source (magic-semantic--source)) (pattern (copy-tree (or roles magic-semantic-roles))))
    (magic-semantic--review source (lambda (preview record)
                                     (magic-capture-roles source pattern :preview preview :record record)))))

(defun magic-semantic-scan (criterion &optional focus)
  "Prepare a scan for CRITERION in the region or accessible document."
  (interactive (list (magic-semantic--criterion)))
  (let ((source (magic-semantic--source)))
    (magic-semantic--review source (lambda (preview record)
                                     (magic-extent criterion source :focus focus :preview preview :record record)))))

(defun magic-semantic-focus (criterion)
  "Find the smallest described unit containing the current line."
  (interactive (list (magic-semantic--criterion)))
  (magic-semantic-scan criterion (point)))

(defvar-local magic-correspondence-last nil
  "Most recently verified correspondence for this document.")

(defun magic-semantic-align (previous criterion)
  "Prepare a global alignment of PREVIOUS against the current document.
Visit the resulting groups using `magic-semantic-correspondences'."
  (interactive (list (get-buffer (read-buffer "Earlier buffer: " (other-buffer) t))
                     (read-string "Align by: " nil 'no-history "Same underlying issue or requirement.")))
  (let* ((current (current-buffer))
         (a (magic-document-units previous)) (b (magic-document-units current))
         (item (magic-correspond criterion a b :preview t))
         (ticket (list a b)))
    (setq magic-semantic--request ticket)
    (magic-studio-inspect-prepared
     item (lambda (record)
            (when (and (buffer-live-p current) (equal (plist-get record :status) "ok")
                       (eq ticket (buffer-local-value 'magic-semantic--request current)))
              (let ((result (magic-correspond criterion a b :record record)))
                (dolist (buffer (list previous current))
                  (with-current-buffer buffer (setq magic-correspondence-last result)))
                (message "%d groups · M-x magic-semantic-correspondences"
                         (length (plist-get result :groups)))))))
    (setq-local magic-studio-prepared--independent t)))

(defun magic-semantic-correspondences (&optional result)
  "Browse both sides of each group, including explicit additions and omissions."
  (interactive)
  (let ((alignment (or result magic-correspondence-last (user-error "Run magic-semantic-align first")))
        items)
    (cl-loop for group in (plist-get alignment :groups) for i from 1 do
             (dolist (side '(:left :right))
               (dolist (row (plist-get group side))
                 (let ((o (plist-get row :object)))
                   (when (magic-object-p o)
                     (push (cons (format "%02d %s %s" i (substring (symbol-name (plist-get group :kind)) 1)
                                         (if (eq side :left) "old" "new")) o) items))))))
    (magic-object-visit (magic-semantic--pick (nreverse items)))))


(defvar-local magic-semantic-references nil
  "Pairs of verified source regions and their retained referent choices.")

(defun magic-semantic--xref-at-point ()
  (seq-find
   (lambda (pair)
     (let ((source (car pair)) (target (magic-chosen-object (cdr pair))))
       (and (<= (magic-object-start source) (point)) (< (point) (magic-object-end source))
            (condition-case nil (and (magic-object-check source) (magic-object-check target))
              (user-error nil)))))
   magic-semantic-references))

(defun magic-semantic-xref-backend ()
  "Offer Xref a definition only at a retained, still valid reference."
  (when (magic-semantic--xref-at-point) 'magic-passage))

(cl-defmethod xref-backend-identifier-at-point ((_backend (eql magic-passage)))
  (when-let* ((pair (magic-semantic--xref-at-point)))
    (magic-object-text (car pair))))

(cl-defmethod xref-backend-definitions ((_backend (eql magic-passage)) identifier)
  (when-let* ((pair (magic-semantic--xref-at-point))
              ((equal identifier (magic-object-text (car pair))))
              (object (magic-chosen-object (cdr pair))))
    (list (xref-make (magic-object-label object)
                     (xref-make-buffer-location (magic-object-buffer object) (magic-object-start object))))))

(defun magic-semantic-link-reference (source choice)
  "Make a retained CHOICE navigable from SOURCE. No files are modified."
  (let ((target (magic-chosen-object choice)))
    (unless (magic-object-p target) (user-error "No live referent selected"))
    (magic-object-check target)
    (with-current-buffer (magic-object-buffer (magic-object-check source))
      (push (cons source choice) magic-semantic-references)
      (add-hook 'xref-backend-functions #'magic-semantic-xref-backend -90 t))))

(defun magic-semantic-reference (buffer)
  "Prepare a choice of referent for the active region among BUFFER's sections."
  (interactive (list (get-buffer (read-buffer "Look for the referent in: " (other-buffer) t))))
  (let* ((source (magic-objects-region)) (candidates (magic-document-units buffer))
         (item (magic-resolve-reference source candidates :preview t)))
    (magic-studio-inspect-prepared
     item (lambda (record)
            (when (equal (plist-get record :status) "ok")
              (let ((choice (magic-resolve-reference source candidates :record record)))
                (if (magic-chosen-object choice)
                    (progn (magic-semantic-link-reference source choice)
                           (message "Referent available through Xref on the selected passage"))
                  (message "No confident referent"))))))
    (setq-local magic-studio-prepared--independent t)))



(defun magic-semantic-embark-target ()
  "Return the exact semantic target with positional bounds for Embark."
  (when-let* (((not (use-region-p))) (unit (magic-semantic--at)) (o (magic-semantic--local unit)))
    (cl-list* 'magic-passage (magic-object-text o) (magic-object-start o) (magic-object-end o))))

(defvar-keymap magic-semantic-action-map
  "e" #'magic-semantic-plan "p" #'magic-semantic-to-prompt "m" #'magic-semantic-mark "n" #'magic-semantic-narrow
  "x" #'magic-semantic-toggle "r" #'magic-semantic-related "j" #'magic-semantic-jump)

(defun magic-semantic-embark-region (text)
  "Offer a semantic query on the exact active region received from Embark."
  (unless (and (use-region-p) (equal text (buffer-substring-no-properties (region-beginning) (region-end))))
    (user-error "Select the original region again"))
  (call-interactively #'magic-semantic-find))

(defvar embark-target-finders)
(defvar embark-keymap-alist)
(defvar embark-region-map)
(defvar magic-semantic--embark nil)

(defun magic-semantic-embark (enable)
  "Enable or remove the Magic target and an unoccupied region action."
  (when (featurep 'embark)
    (if enable
        (progn
          (add-hook 'embark-target-finders #'magic-semantic-embark-target -20)
          (unless (assq 'magic-passage embark-keymap-alist)
            (setq magic-semantic--embark (cons 'magic-passage 'magic-semantic-action-map))
            (push magic-semantic--embark embark-keymap-alist))
          (unless (lookup-key embark-region-map "z")
            (define-key embark-region-map "z" #'magic-semantic-embark-region)))
      (remove-hook 'embark-target-finders #'magic-semantic-embark-target)
      (setq embark-keymap-alist (delq magic-semantic--embark embark-keymap-alist)
            magic-semantic--embark nil)
      (when (eq (lookup-key embark-region-map "z") #'magic-semantic-embark-region)
        (define-key embark-region-map "z" nil)))))

;; Delay expanding Evil's macros until the optional package is present.
;; Only these fixed definitions are evaluated. There is no model-generated code.
(defvar evil-inner-text-objects-map)
(defvar evil-outer-text-objects-map)
(defvar evil-normal-state-map)
(defvar evil-motion-state-map)
(declare-function evil-define-minor-mode-key "evil-core")
(declare-function evil-range "evil-common")

(defun magic-semantic--evil-range (count outer)
  (unless (= count 1) (user-error "Select a single semantic unit"))
  (pcase-let ((`(,start . ,end) (magic-semantic-bounds outer)))
    (evil-range start end 'exclusive)))

(defcustom magic-semantic-evil-key "M"
  "Suffix for i, a, ] and [ on retained semantic results. Nil disables."
  :type '(choice string (const nil)) :group 'editing)

(with-eval-after-load 'evil
  (when magic-semantic-evil-key
    (eval '(progn
             (evil-define-text-object magic-semantic-inner (count &optional _beg _end _type)
               "Select the retained semantic unit here."
               :extend-selection nil
               (magic-semantic--evil-range count nil))
             (evil-define-text-object magic-semantic-outer (count &optional _beg _end _type)
               "Select the retained semantic unit with context."
               :extend-selection nil
               (magic-semantic--evil-range count t))) t)
    (let ((key (kbd magic-semantic-evil-key)))
      (dolist (item '(("i" evil-inner-text-objects-map magic-semantic-inner)
                      ("a" evil-outer-text-objects-map magic-semantic-outer)))
        (unless (lookup-key (symbol-value (cadr item)) key)
          (evil-define-minor-mode-key '(visual operator) 'magic-semantic-mode
            (vconcat (car item) key) (nth 2 item))))
      (dolist (item '(("]" . magic-semantic-next) ("[" . magic-semantic-previous)))
        (let ((seq (vconcat (car item) key)))
          (unless (or (commandp (lookup-key evil-normal-state-map seq))
                      (commandp (lookup-key evil-motion-state-map seq)))
            (evil-define-minor-mode-key 'normal 'magic-semantic-mode seq (cdr item))))))))


(provide 'magic-semantic-edit)
;;; magic-semantic-edit.el ends here
