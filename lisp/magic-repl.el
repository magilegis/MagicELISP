;;; magic-repl.el --- Prompt and Lisp evaluation in one live session -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later
;; Package-Requires: ((emacs "30.1"))

;;; Commentary:
;; M-x magic-repl opens the plain Text loop. C-c C-l switches to real
;; IELM and back. The two buffers share live objects and retained calls.
;; Only the Lisp side evaluates code. Nothing interprets a model reply
;; as a command. An interactive review precedes new calls by default.
;;; Code:
(require 'cl-lib)
(require 'ielm)
(require 'magic-studio-keys)
(defvar magic-composition--parent-directory)
(require 'ring)
(require 'magic-studio)
(require 'magic-studio-decisions)
(require 'magic-studio-worksheet)
(require 'magic-objects)
(require 'magic-library)
(require 'magic-shelf-guide)
(require 'pp)
(require 'magic-print)
(require 'magic-relations)
(require 'magic-scoring)
(autoload 'magic-investigation "magic-investigation" nil t)
(autoload 'magic-values "magic-values" nil t)
(autoload 'magic-values-keep "magic-values" nil t)
(autoload 'magic-keep "magic-values")
(autoload 'magic-recall "magic-values")
(autoload 'magic-keep-live "magic-values")
(autoload 'magic-values-freeze "magic-values" nil t)
(autoload 'magic-shelf "magic-shelf" nil t)
(declare-function magic-shelf "magic-shelf" (&optional callback))

(defvar magic-repl-events (make-ring 256)
  "Recent [stage wall-seconds Emacs-CPU-seconds completed] samples.
Outer stages include substeps. No source or answer is kept here.")

(defmacro magic-repl--time (stage &rest body)
  (declare (indent 1))
  (let ((wall (gensym)) (cpu (gensym)) (ok (gensym)))
    `(let ((,wall (current-time)) (,cpu (current-cpu-time)) ,ok)
       (unwind-protect (prog1 (progn ,@body) (setq ,ok t))
         (ring-insert magic-repl-events
                      (vector ,stage (float-time (time-since ,wall))
                              (float-time (time-subtract (current-cpu-time) ,cpu))
                              ,ok))))))

;; Prompt history stores the binding snapshot too. Ordinary M-p can
;; recover a previous experiment without reading a changed source again.
(cl-defstruct (magic-repl--input (:constructor magic-repl--input-create))
  (name 'prompt) (slot "user") system (tier "generation")
  entry values objects source origin expressions parents step text provenance)

(cl-defstruct (magic-repl--session (:constructor magic-repl--new))
  prompt lisp source
  (input (magic-repl--input-create))
  (values (make-hash-table :test 'equal))
  (drafts (make-hash-table :test 'eq))
  (history (make-ring 80)) (sequence 0) answer-step
  (review t) busy records last-batch prepared result answer result-set focus)

(defvar-local magic-repl--session nil)
(defvar magic-repl--active nil "Most recently visited pair of Magic loops.")
(defvar magic-repl--evaluating nil "Dynamically active Magic session.")
(defvar-local magic-repl--start nil)
(defvar-local magic-repl--position nil)
(defvar-local magic-repl--unsent nil)
(defvar-local magic-repl--prompt-here nil)
(defvar *evidence* nil "Original evidence Text of the focused Decision.")
(defvar *question-id* nil "Focused question ID in the imported call.")
(defvar *question* nil "Native question definition of the focused Decision row.")
(defvar *judgment* nil "Original decoded answer to the focused question.")
(defvar *options* nil "Original probability alist of a choice or ordinal question.")
(defvar *inputs* nil "Named Text values in the focused observation, when retained.")
(defvar *receipt* nil "Receipt of the focused observation, when retained.")
(defvar *selected-ids* nil "IDs included by the imported local selection policy.")
(defvar *answer* nil "Latest successful native answer Text in this Magic evaluation.")
(defvar *objects* nil "Emacs objects bound to the current Magic prompt.")
(defvar *result* nil "Last successful prompt result, including structured Molecule results.")
(defvar *calls* nil "Recorded calls in this Magic session, newest first.")
(defvar *prepared* nil "Most recent unsent or executed native preparation in this session.")
(defvar *source* nil "The Emacs buffer from which the current Magic session was entered.")

(defun magic-repl--session ()
  (or magic-repl--evaluating magic-repl--session
      (user-error "Enter a Magic REPL first")))

(defun magic-repl--input ()
  (magic-repl--session-input (magic-repl--session)))

(defun magic-repl--snapshot (input)
  "Copy mutable binding maps, keeping original host objects by identity."
  (let ((copy (copy-magic-repl--input input)))
    (setf (magic-repl--input-provenance copy) (copy-tree (magic-repl--input-provenance input))
          (magic-repl--input-expressions copy) (copy-tree (magic-repl--input-expressions input))
          (magic-repl--input-parents copy) (copy-tree (magic-repl--input-parents input))
          (magic-repl--input-values copy)
          (copy-tree (magic-repl--input-values input))
          (magic-repl--input-objects copy)
          (copy-sequence (magic-repl--input-objects input)))
    copy))

(autoload 'magic-inputs-inspect "magic-inputs" nil t)
(autoload 'magic-execution-run "magic-execution")
(autoload 'magic-execution-open "magic-execution" nil t)
(autoload 'magic-composition-edit "magic-composition" nil t)
(autoload 'magic-composition-entries "magic-composition")
(autoload 'magic-composition--entry "magic-composition")
(autoload 'magic-composition--call "magic-composition")

(defun magic-repl--entry (name)
  (unless (eq name 'prompt)
    (or (cl-find name (magic-library-catalog) :key (lambda (item) (plist-get item :name)))
        (seq-find (lambda (item) (eq name (plist-get item :name))) (magic-composition-entries))
        (user-error "No library entry %s" name))))

(defun magic-repl--personal (input)
  (plist-get (magic-repl--input-entry input) :steps))

(defun magic-repl--molecule-p (input)
  (memq (plist-get (magic-repl--input-entry input) :kind) '(procedure molecule action acting-molecule)))

(defun magic-repl--slots (input)
  (let ((entry (magic-repl--input-entry input)))
    (cond ((null entry) '("user"))
          ((memq (plist-get entry :kind) '(molecule procedure action acting-molecule))
           (list (plist-get entry :input)))
          (t (plist-get entry :holes)))))

(defun magic-repl-environment (&optional session)
  "Snapshot the evaluation environment without recalling any live value."
  (let* ((s (or session (magic-repl--session)))
         (peer (magic-repl--session-lisp s))
         (input (magic-repl--session-input s)))
    (list :source (magic-repl--session-source s)
          :evaluation (when (buffer-live-p peer) (buffer-local-value 'ielm-working-buffer peer))
          :prompt (magic-repl--session-prompt s) :lisp peer
          :operation (magic-repl--input-name input) :hole (magic-repl--input-slot input)
          :objects (magic-repl--input-objects input)
          :values (sort (hash-table-keys (magic-repl--session-values s)) #'string<)
          :calls (length (magic-repl--session-records s))
          :review (magic-repl--session-review s)
          :provider (cond ((null magic-provider) 'no-provider)
                          ((magic-repl--session-review s) 'review) (t 'direct)))))

(defun magic-repl-show-environment ()
  "Show or refresh the current pair in a side window. No inference."
  (interactive)
  (let* ((s (magic-repl--session)) (state (magic-repl-environment s))
         (peer (or (buffer-name (or (plist-get state :prompt) (plist-get state :lisp))) "closed"))
         (view (get-buffer-create (format "*Magic environment %s*" peer))))
    (with-current-buffer view
      (unless (derived-mode-p 'special-mode) (special-mode))
      (setq-local magic-repl--session s)
      (use-local-map (copy-keymap special-mode-map))
      (local-set-key (kbd "g") #'magic-repl-show-environment)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (propertize "Magic workspace   g refresh\n\n" 'face 'bold))
        (dolist (key '(:source :evaluation :prompt :lisp))
          (let ((value (plist-get state key)))
            (insert (format "%-12s %s\n" (substring (symbol-name key) 1)
                            (if (buffer-live-p value) (buffer-name value) "—")))))
        (insert (format "\n%s / %s\n%s · %d calls\n\nNamed values\n%s\n\n%d objects\n%s"
                        (plist-get state :operation) (plist-get state :hole)
                        (plist-get state :provider) (plist-get state :calls)
                        (string-join (plist-get state :values) "\n")
                        (length (plist-get state :objects))
                        (mapconcat #'magic-object-label (plist-get state :objects) "\n")))
        (goto-char 1)))
    (display-buffer-in-side-window view '((side . right) (window-width . 40)))
    view))


(defun magic-repl--header ()
  (when-let* ((s magic-repl--session))
    (let* ((lisp (derived-mode-p 'inferior-emacs-lisp-mode))
           (source (magic-repl--session-source s))
           (where (if lisp (bound-and-true-p ielm-working-buffer) source))
           (modal (and (bound-and-true-p magic-doom-mode) (bound-and-true-p evil-local-mode))))
      (concat (propertize (if lisp "  MAGIC   Lisp" "  MAGIC   Prompt") 'face 'bold)
              (if (buffer-live-p where)
                  (format "    %s %s" (if lisp "eval" "from")
                          (truncate-string-to-width (buffer-name where) 28 nil nil "…")) "")
              (when-let* ((id (if (get-text-property (point) 'magic-input)
                                 (car (get-text-property (point) 'magic-result))
                               (magic-repl--session-answer-step s))))
                (propertize (format "    Answer %02d" id) 'face 'success))
              "     "
              (magic-studio-hints
               (cond
                (lisp '(("evaluate" magic-repl-lisp-return "RET")
                        ("prompt" magic-repl-sibling "C-c C-l") ("actions" magic-studio-actions "?" "C-c ?")))
                ((get-text-property (point) 'magic-input)
                 '(("inspect" magic-repl-value "o" "C-c v") ("reuse" magic-repl-use-result "R" "C-c >")
                   ("call" magic-repl-history "SPC m h" "C-c h") ("actions" magic-studio-actions "?" "C-c ?")))
                ((and modal (eq (bound-and-true-p evil-state) 'insert))
                 '(("next" magic-repl-next-hole "TAB") ("run" magic-repl-run "C-<return>")
                   ("normal" evil-normal-state "<escape>")))
                (t '(("actions" magic-studio-actions "?" "C-c ?") ("choose" magic-repl-choose "a" "C-c C-o")
                     ("preview" magic-repl-preview "p" "C-c p") ("run" magic-repl-run "SPC m e" "C-<return>")))))))))

(defun magic-repl--sync (s)
  "Read the editable draft in S, including its exact final newlines."
  (when (buffer-live-p (magic-repl--session-prompt s))
    (with-current-buffer (magic-repl--session-prompt s)
      (save-restriction
        (widen)
        (let ((input (magic-repl--session-input s)))
          (let ((text (magic-repl--tracked-text)))
            (setf (magic-repl--input-text input)
                  (and (or (not (string-empty-p text)) (equal (magic-repl--input-text input) ""))
                       text)))))))
  (magic-repl--session-input s))

(defun magic-repl--context (input)
  (cons (cons (magic-repl--input-slot input) (magic-repl--input-text input))
        (cl-remove (magic-repl--input-slot input) (magic-repl--input-values input)
                   :key #'car :test #'equal)))

(defun magic-repl-hole (name)
  "Return the current prompt's Text for NAME, without invoking any Atom."
  (let ((input (magic-repl--sync (magic-repl--session))))
    (or (cdr (assoc name (magic-repl--context input)))
        (when (equal name (magic-repl--input-slot input)) ""))))

(defun magic-repl-bound-p (name)
  "Whether NAME has a value, including explicitly supplied empty Text."
  (stringp (cdr (assoc name (magic-repl--context (magic-repl--sync (magic-repl--session)))))))

;;; Invocation editing. Keep the editable field at the end of the buffer so
;; ordinary insertion, pasting and multiline editing need no special handling.
(defface magic-invocation-title '((t :inherit font-lock-function-name-face :weight bold :height 1.28))
  "Active operation in a prompt." :group 'editing)
(defface magic-invocation-field '((t :inherit font-lock-variable-name-face :weight bold))
  "A named input to the current operation." :group 'editing)
(defface magic-invocation-action
  '((((class color) (background dark)) :foreground "#a9d8ec" :background "#203744" :weight medium)
    (((class color) (background light)) :foreground "#074d67" :background "#e4f0f4" :weight medium)
    (t :inherit link)) "A local action." :group 'editing)
(defface magic-invocation-primary
  '((((class color) (background dark)) :background "#83d0bf" :foreground "#0e2924" :weight bold)
    (((class color) (background light)) :background "#006857" :foreground "#ffffff" :weight bold)
    (t :inherit bold)) "The primary action." :group 'editing)
(defvar-local magic-repl--expanded nil)
(defvar-local magic-repl--level 'compact)
(defvar magic-repl-field-map)
(declare-function evil-insert-state "evil-states")
(declare-function magic-shelf-guide "magic-shelf-guide" (entry))
(declare-function magic-shelf-guide-path "magic-shelf-guide" (guide))

(defun magic-repl--short (value)
  (if (or (not value) (string-empty-p value)) (propertize "empty" 'face 'shadow)
    (truncate-string-to-width
     (string-clean-whitespace (substring-no-properties value 0 (min 256 (length value))))
     (max 25 (min 86 (- (window-width) 24))) nil nil "…")))

(defun magic-repl--action (label command)
  (insert-text-button (concat " " label " ") 'follow-link t
                      'face (if (eq command #'magic-repl-run) 'magic-invocation-primary
                              'magic-invocation-action)
                      'action (lambda (_) (call-interactively command))))

;; Presentation changes operate on overlays, leaving the editable Text,
;; its modification tick, and all positions in ordinary undo records intact.
(defvar-local magic-repl--layers nil)
(defvar-local magic-repl--indicator nil)
(defvar-local magic-repl--draft-position nil)

(defmacro magic-repl--layer (kind slot &rest body)
  (declare (indent 2))
  (let ((beg (gensym)) (ov (gensym)))
    `(let ((,beg (point)))
       ,@body
       (when (> (point) ,beg)
         (let ((,ov (make-overlay ,beg (point))))
           (push (list ,ov ,kind ,slot) magic-repl--layers))))))

(defun magic-repl--visibility ()
  (pcase-dolist (`(,ov ,kind ,slot) magic-repl--layers)
    (let ((expanded (or (eq magic-repl--level 'full) (member slot magic-repl--expanded))))
      (overlay-put ov 'invisible
                   (not (pcase kind
                          ('template (eq magic-repl--level 'template))
                          ('full (eq magic-repl--level 'full))
                          ('brief (not (eq magic-repl--level 'full)))
                          ('open (and expanded (not (eq magic-repl--level 'template))))
                          ('closed (and (not expanded) (not (eq magic-repl--level 'template))))))))))

(defvar-local magic-repl--live-range nil)

(defun magic-repl--token (text)
  (and (stringp text) (> (length text) 0) (get-text-property 0 'magic-producer text)))

(defun magic-repl--tracked-text ()
  "Read inert Text and retain only the identity of the inherited characters."
  (let ((value (buffer-substring-no-properties magic-repl--start (point-max)))
        (pos magic-repl--start))
    (while (< pos (point-max))
      (let ((next (next-single-property-change pos 'magic-producer nil (point-max)))
            (token (get-text-property pos 'magic-producer)))
        (when token
          (put-text-property (- pos magic-repl--start) (- next magic-repl--start)
                             'magic-producer token value))
        (setq pos next)))
    value))

(defun magic-repl--live-bounds (original value)
  (when-let* ((token (magic-repl--token original)) ((stringp value))
              (start (text-property-any 0 (length value) 'magic-producer token value)))
    (cons start (next-single-property-change start 'magic-producer value (length value)))))

(defun magic-repl--detached (parent value)
  (and (integerp (cadr parent)) (magic-repl--token (cddr parent))
       (not (magic-repl--live-bounds (cddr parent) value))))

(defun magic-repl--affixes (original value)
  "Recognize literal text around an intact, explicitly inherited region."
  (when (and (stringp original) (stringp value))
    (if-let* ((token (magic-repl--token original)))
        (when-let* ((range (magic-repl--live-bounds original value))
                    (a (car range)) (b (cdr range))
                    ((equal (substring value a b) original))
                    ((not (text-property-any b (length value) 'magic-producer token value))))
          (cons (substring-no-properties value 0 a) (substring-no-properties value b)))
      ;; Pre-upgrade snapshots have no positional evidence for an edit.
      (and (equal original value) (cons "" "")))))


(defun magic-repl--badge (parent value)
  (cond ((and parent (eq (cadr parent) :literal)) (propertize "   Fixed" 'face 'warning))
        ((magic-repl--detached parent value) (propertize "   Replaced · fixed" 'face 'warning))
        ((and parent (equal value (cddr parent)) (magic-repl--affixes (cddr parent) value))
         (propertize (format "   ← %02d" (cadr parent)) 'face 'success))
        (parent (propertize (format "   ← %02d · edited%s" (cadr parent)
                                    (if (magic-repl--affixes (cddr parent) value) " · linked" " · resolve"))
                            'face 'warning))
        ((null value) (propertize "   Unbound" 'face 'shadow))
        ((equal value "") (propertize "   Empty Text" 'face 'shadow))
        (t "")))

(defun magic-repl--update-badge (&optional beg end _old)
  (when (and (overlayp magic-repl--indicator) (overlay-buffer magic-repl--indicator)
             magic-repl--session magic-repl--start (<= magic-repl--start (point-max)))
    (when (and beg end (< beg end) (not undo-in-progress) (>= beg magic-repl--start))
      (with-silent-modifications (remove-text-properties beg end '(magic-producer nil))))
    (when magic-repl--live-range (delete-overlay magic-repl--live-range))
    (let* ((input (magic-repl--session-input magic-repl--session))
           (parent (assoc (magic-repl--input-slot input) (magic-repl--input-parents input)))
           (value (cond ((= magic-repl--start (point-max))
                         (and (equal (magic-repl--input-text input) "") ""))
                        (parent (magic-repl--tracked-text))
                        (t t))))
      (when-let* (((integerp (cadr parent))) (bounds (magic-repl--live-bounds (cddr parent) value)))
        (setq magic-repl--live-range (make-overlay (+ magic-repl--start (car bounds))
                                                   (+ magic-repl--start (cdr bounds))))
        (overlay-put magic-repl--live-range 'face 'secondary-selection)
        (overlay-put magic-repl--live-range 'help-echo (format "Inherited from answer %02d" (cadr parent))))
      (overlay-put magic-repl--indicator 'after-string (magic-repl--badge parent value)))))

(defun magic-repl--field (input name value)
  (let ((from (assoc name (magic-repl--input-parents input))) (start (point)))
    (dolist (kind '(closed open))
      (magic-repl--layer kind name
        (insert (if (eq kind 'open) "  ▾  " "  ▸  ")
                (propertize (format "⟨%s⟩" name) 'face 'magic-invocation-field)
                (magic-repl--badge from value) "   ")
        (if (eq kind 'open)
            (insert (propertize (if value (format "%d characters" (length value)) "") 'face 'shadow)
                    "\n" (or value "") "\n")
          (insert (if (and value (not (string-empty-p value)))
                      (propertize (magic-repl--short value) 'face 'shadow) "") "\n"))))
    (add-text-properties start (point)
                         (list 'magic-slot name 'mouse-face 'highlight
                               'help-echo "Edit this Hole · TAB expands the value"
                               'keymap magic-repl-field-map))))


(defvar-keymap magic-repl-field-map
  "<mouse-1>" (lambda (event) (interactive "e") (mouse-set-point event) (magic-repl-edit-here))
  "RET" #'magic-repl-edit-here "TAB" #'magic-repl-toggle)

(defun magic-repl--invocation (s input)
  (let* ((entry (magic-repl--input-entry input))
         (slot (magic-repl--input-slot input))
         (name (magic-repl--input-name input))
         (objects (magic-repl--input-objects input))
         (effect (memq (plist-get entry :kind) '(action acting-molecule)))
         (context (magic-repl--context input)))
    (insert "  " (propertize (if (eq name 'prompt) "Free prompt" (symbol-name name))
                            'face 'magic-invocation-title)
            (propertize (format "    %s" (cond ((magic-repl--personal input) "Personal")
                                            (entry (pcase (magic-shelf-guide-path (magic-shelf-guide entry))
                                                     ("D" "Decision") ("G" "Generation") (path path)))
                                            (t (magic-repl--input-tier input)))) 'face 'font-lock-keyword-face)
            (if effect (propertize "    Changes Emacs" 'face 'warning) "")
            (propertize (if magic-provider (if (magic-repl--session-review s) "    Review" "    Direct")
                          "    No provider") 'face (if (and magic-provider (not (magic-repl--session-review s)))
                                                   'warning 'shadow)) "\n")
    (when entry
      (insert "  " (propertize (plist-get entry :description) 'face 'shadow) "\n"))
    (insert "\n  ")
    (magic-repl--action (if magic-provider "Run" "Prepare") #'magic-repl-run)
    (dolist (item '(("Choose" . magic-repl-choose) ("Inputs" . magic-repl-inputs)
                    ("Preview" . magic-repl-preview)))
      (insert "  ") (magic-repl--action (car item) (cdr item)))
    (when (eq (plist-get entry :kind) 'atom)
      (insert "  ") (magic-repl--action "Template" #'magic-repl-template)
      (magic-repl--layer 'template nil
        (insert "  ") (magic-repl--action "Edit" #'magic-repl-edit-template))
      (insert "  ") (magic-repl--action "Lisp" #'magic-repl-code))
    (when (magic-repl--personal input)
      (insert "  ") (magic-repl--action "Design" #'magic-composition-edit))
    (insert "  ") (magic-repl--action "Actions" #'magic-studio-actions)
    (insert "\n\n")
    (when (eq (plist-get entry :kind) 'atom)
      (magic-repl--layer 'template nil (magic-repl--render-template entry)))
    (dolist (pair (magic-repl--input-expressions input))
      (when (null (cdr (assoc (car pair) context)))
        (insert (propertize (format "  ⟨%s⟩  needs a value   %s\n" (car pair)
                                    (magic-repl--short (prin1-to-string (cdr pair)))) 'face 'warning))))
    (when-let* ((system (magic-repl--input-system input)))
      (insert "  ")(magic-repl--action "System" #'magic-repl-system)
      (magic-repl--layer 'brief nil (insert "    " (magic-repl--short system)))
      (magic-repl--layer 'full nil (insert "    " system))
      (insert "\n"))
    (when (or objects (magic-repl--molecule-p input))
      (insert "  ") (magic-repl--action "Sources" #'magic-repl-objects)
      (insert (format "   %d" (length objects)))
      (when objects (insert "   " (magic-repl--short (magic-object-label (car objects)))))
      (insert "\n")
      (magic-repl--layer 'full nil
        (dolist (o objects)
          (let ((obj o))
            (insert "    ")
            (insert-text-button (magic-object-label obj) 'follow-link t
                                'action (lambda (_) (magic-object-visit obj)))
            (insert "\n")
            (unless (assoc "text" context) (insert (magic-object-text obj) "\n"))))))
    (dolist (hole (remove slot (magic-repl--slots input)))
      (magic-repl--field input hole (cdr (assoc hole context))))
    (let ((start (point)))
      (insert "\n  " (propertize (format "⟨%s⟩" slot) 'face 'magic-invocation-field 'magic-active-hole slot))
      (setq magic-repl--indicator (make-overlay start (point)))
      (insert
              (propertize (if (cdr (magic-repl--slots input))
                              (format "    %d / %d     Tab next   ⇧Tab previous"
                                      (1+ (cl-position slot (magic-repl--slots input) :test #'equal))
                                      (length (magic-repl--slots input)))
                            "    Type here")
                          'face 'shadow) "\n"))))

;; Native undo records use absolute offsets. Before undoing an edit in a
;; different Hole, restore its exact layout (including the old wrap width).
;; A navigation entry belongs to the preceding edit, never a separate edit.
(defun magic-repl--edit-state (s)
  (with-current-buffer (magic-repl--session-prompt s)
    (save-restriction
      (widen)
      (let ((input (magic-repl--snapshot (magic-repl--sync s))))
        (list :input input :point (point) :level magic-repl--level
              :expanded (copy-sequence magic-repl--expanded)
              :head (buffer-substring magic-repl--prompt-here magic-repl--start)
              :indicator (cons (overlay-start magic-repl--indicator) (overlay-end magic-repl--indicator))
              :layers (cl-loop for (ov kind slot) in magic-repl--layers
                               collect (list (overlay-start ov) (overlay-end ov) kind slot)))))))

(defun magic-repl--undo-edit (state &optional _navigation)
  (let* ((s (magic-repl--session)) (inverse (magic-repl--edit-state s))
         (input (magic-repl--snapshot (plist-get state :input))))
    (let ((inhibit-read-only t) (inhibit-modification-hooks t) (buffer-undo-list t))
      (mapc (lambda (item) (delete-overlay (car item))) magic-repl--layers)
      (delete-overlay magic-repl--indicator)
      (delete-region magic-repl--prompt-here (point-max))
      (goto-char magic-repl--prompt-here)
      (insert (plist-get state :head))
      (setq magic-repl--start (point))
      (insert (or (magic-repl--input-text input) ""))
      (setf (magic-repl--session-input s) input
            (magic-repl--session-source s) (magic-repl--input-source input))
      (let ((bounds (plist-get state :indicator)))
        (setq magic-repl--layers (cl-loop for (a b kind slot) in (plist-get state :layers)
                                          collect (list (make-overlay a b) kind slot))
              magic-repl--indicator (make-overlay (car bounds) (cdr bounds))
              magic-repl--level (plist-get state :level)
              magic-repl--expanded (plist-get state :expanded)
              magic-repl--draft-position nil))
      (magic-repl--visibility)
      (magic-repl--update-badge)
      (goto-char (plist-get state :point)))
    (push (list 'apply #'magic-repl--undo-edit inverse) buffer-undo-list)))

(defun magic-repl--log-edit (state navigation)
  (cond ((eq buffer-undo-list t) nil)
        ((null state) (setq buffer-undo-list nil))
        (navigation
         (let ((tail buffer-undo-list))
           (while (and tail (null (car tail))) (setq tail (cdr tail)))
           (when (and tail (not (and (eq (car-safe (car tail)) 'apply)
                                     (eq (cadar tail) #'magic-repl--undo-edit)
                                     (nth 3 (car tail)))))
             (setq buffer-undo-list
                   (cons nil (cons (list 'apply #'magic-repl--undo-edit state t) tail))))))
        (t (undo-boundary)
           (push (list 'apply #'magic-repl--undo-edit state) buffer-undo-list)
           (undo-boundary))))


(defun magic-repl--draw (s &optional state navigation)
  "Redraw the active invocation, keeping earlier submissions intact."
  (when (buffer-live-p (magic-repl--session-prompt s))
    (with-current-buffer (magic-repl--session-prompt s)
      (save-restriction
        (widen)
        (let* ((input (magic-repl--session-input s))
               (inhibit-read-only t) (buffer-undo-list t) (inhibit-modification-hooks t))
          (mapc (lambda (item) (delete-overlay (car item))) magic-repl--layers)
          (when magic-repl--indicator (delete-overlay magic-repl--indicator))
          (setq magic-repl--layers nil magic-repl--draft-position nil)
          (goto-char (or magic-repl--prompt-here (point-max)))
          (delete-region (point) (point-max))
          (setq magic-repl--prompt-here (point))
          (magic-repl--invocation s input)
          (add-text-properties magic-repl--prompt-here (point)
                               '(read-only t rear-nonsticky t front-sticky (read-only)))
          (setq magic-repl--start (point))
          (insert (or (magic-repl--input-text input) ""))
          (magic-repl--visibility)
          (magic-repl--update-badge)))
      (magic-repl--log-edit state navigation)
      (set-buffer-modified-p nil)
      (force-mode-line-update))))

(defun magic-repl--here ()
  (or (and (derived-mode-p 'magic-repl-mode)
           (>= (point) magic-repl--prompt-here)
           (get-text-property (point) 'magic-slot))
      (magic-repl--input-slot (magic-repl--input))))

(defun magic-repl--focus (name &optional insert)
  (let ((s (magic-repl--session)))
    (unless (derived-mode-p 'magic-repl-mode) (magic-repl--prompt s))
    (when (memq magic-repl--level '(full template))
      (setq magic-repl--level 'compact)
      (magic-repl--visibility))
    (unless (equal (magic-repl--input-slot (magic-repl--input)) name)
      (magic-repl-slot name))
    (goto-char (point-max))
    (when (and insert (bound-and-true-p magic-doom-mode) (bound-and-true-p evil-local-mode))
      (evil-insert-state))))

(defun magic-repl-edit-here ()
  "Edit the input at point directly."
  (interactive)
  (if (and (derived-mode-p 'magic-repl-mode) (>= (point) magic-repl--start)
           (bound-and-true-p magic-doom-mode) (bound-and-true-p evil-local-mode))
      (evil-insert-state)
    (magic-repl--focus (magic-repl--here) t)))

(defun magic-repl--step-hole (delta)
  (let* ((slots (magic-repl--slots (magic-repl--input)))
         (i (cl-position (magic-repl--here) slots :test #'equal)))
    (magic-repl--focus (nth (mod (+ i delta) (length slots)) slots))))

(defun magic-repl-next-hole () (interactive) (magic-repl--step-hole 1))
(defun magic-repl-previous-hole () (interactive) (magic-repl--step-hole -1))

(defun magic-repl-inputs ()
  "Toggle full bindings in the editable invocation. Keep the current session."
  (interactive)
  (let ((s (magic-repl--session)))
    (magic-repl--sync s)
    (unless (derived-mode-p 'magic-repl-mode) (magic-repl--prompt s))
    (setq magic-repl--level (if (eq magic-repl--level 'full) 'compact 'full)
          magic-repl--expanded nil)
    (magic-repl--change-view)))

(defun magic-repl-toggle ()
  "Inspect a result, toggle an inactive input or advance to the next Hole."
  (interactive)
  (let* ((slot (and (>= (point) magic-repl--prompt-here) (get-text-property (point) 'magic-slot)))
         (s (magic-repl--session)))
    (cond ((get-text-property (point) 'magic-result) (magic-repl-value))
          ((null slot) (magic-repl-next-hole))
          ((eq magic-repl--level 'template) (magic-repl--focus slot t))
          (t
           (magic-repl--sync s)
           (when (eq magic-repl--level 'full)
             (setq magic-repl--level 'compact magic-repl--expanded (magic-repl--slots (magic-repl--input))))
           (if (member slot magic-repl--expanded)
               (setq magic-repl--expanded (remove slot magic-repl--expanded))
             (push slot magic-repl--expanded))
           (magic-repl--visibility)
           (let ((row (seq-find (lambda (item)
                                  (and (equal (nth 2 item) slot)
                                       (not (overlay-get (car item) 'invisible)))) magic-repl--layers)))
             (when row (goto-char (overlay-start (car row)))))))))

(defun magic-repl--change-view ()
  "Preserve the editing position across local inspection."
  (magic-repl--visibility)
  (if (eq magic-repl--level 'compact)
      (progn
        (when magic-repl--draft-position
          (goto-char (min (point-max) (max magic-repl--start magic-repl--draft-position))))
        (setq magic-repl--draft-position nil))
    (unless magic-repl--draft-position (setq magic-repl--draft-position (point)))
    (goto-char magic-repl--prompt-here)
    (when-let* ((win (get-buffer-window))) (set-window-start win magic-repl--prompt-here))))

(defun magic-repl-refresh ()
  "Refresh this view, keeping the draft."
  (interactive)
  (let ((s (magic-repl--session))) (magic-repl--sync s) (magic-repl--draw s (magic-repl--edit-state s) t)))

(defun magic-repl-bind-here ()
  "Choose an alternate source for this Hole. Typing requires no menu."
  (interactive)
  (magic-repl-set-input (magic-repl--here)))

(defun magic-repl-run ()
  "Execute the current draft or focus its first missing input."
  (interactive)
  (let* ((s (magic-repl--session)) (input (magic-repl--sync s))
         (missing (magic-repl--missing input)))
    (cond (missing (magic-repl--focus missing t))
          ((and (magic-repl--molecule-p input) (not (magic-repl--input-objects input)))
           (call-interactively #'magic-repl-objects))
          (t (magic-repl--prompt s) (goto-char (point-max)) (magic-repl-submit)))))

(defun magic-repl-activate ()
  "Activate an action, recall a submission, edit a Hole or run the draft."
  (interactive)
  (cond ((button-at (point)) (push-button))
        ((get-text-property (point) 'magic-input) (magic-repl-submit))
        ((get-text-property (point) 'magic-slot) (magic-repl-edit-here))
        (t (magic-repl-run))))


(defun magic-repl--restore (s snapshot)
  (setf (magic-repl--session-input s) (magic-repl--snapshot snapshot)
        (magic-repl--session-source s) (magic-repl--input-source snapshot))
  (magic-repl--draw s))

(defun magic-repl-history-move (direction)
  "Recall a prompt and its own inputs. DIRECTION is 1 for an older entry."
  (interactive "p")
  (let* ((s (magic-repl--session)) (ring (magic-repl--session-history s))
         (i (+ (or magic-repl--position -1) direction)))
    (unless (<= -1 i (1- (ring-length ring))) (user-error "End of prompt history"))
    (unless magic-repl--position
      (setq magic-repl--unsent (magic-repl--snapshot (magic-repl--sync s))))
    (setq magic-repl--position (when (>= i 0) i))
    (magic-repl--restore s (if (>= i 0) (ring-ref ring i) magic-repl--unsent))))


(defun magic-repl--available (&optional new)
  (if (or new (not (and magic-repl--active
                        (or (buffer-live-p (magic-repl--session-prompt magic-repl--active))
                            (buffer-live-p (magic-repl--session-lisp magic-repl--active))))))
      (setq magic-repl--active
            (magic-repl--new :source (current-buffer)
                             :input (magic-repl--input-create :source (current-buffer))))
    (or magic-repl--session magic-repl--active)))

(defun magic-repl--remember (s batch)
  "Keep BATCH as observed, even if execution stopped early."
  (setf (magic-repl--session-last-batch s) batch)
  (dolist (r batch)
    (push r (magic-repl--session-records s))
    (when (and (equal (plist-get r :status) "ok") (stringp (plist-get r :text)))
      (setf (magic-repl--session-answer-step s) nil
            (magic-repl--session-answer s) (plist-get r :text)))))

(defun magic-repl--run (s thunk)
  "Evaluate THUNK with this session's native Magic bindings and captures."
  (when (magic-repl--session-busy s) (user-error "A form in this session is already running"))
  (let* ((magic-repl--evaluating s)
         (magic-env (if (magic-env :template-path) magic-env
                      (cons :template-path (cons (magic-library-root) magic-env))))
         (magic-studio-capture-records nil)
         (magic-studio-capture-problems nil)
         (magic-studio-capture-events nil)
         (focus (magic-repl--session-focus s))
         (*question-id* (plist-get focus :id))
         (*evidence* (plist-get focus :evidence))
         (*question* (plist-get focus :question))
         (*judgment* (plist-get focus :answer))
         (*options* (plist-get focus :options))
         (*selected-ids* (plist-get focus :selected))
         (*inputs* (plist-get (plist-get focus :record) :values))
         (*receipt* (plist-get (plist-get focus :record) :receipt))
         (*source* (magic-repl--session-source s))
         (*objects* (magic-repl--input-objects (magic-repl--session-input s)))
         (*answer* (magic-repl--session-answer s))
         (*result* (magic-repl--session-result s))
         (*prepared* (magic-repl--session-prepared s))
         (*calls* (copy-sequence (magic-repl--session-records s))))
    (setf (magic-repl--session-busy s) t)
    (unwind-protect
        (magic-repl--time 'evaluate
          (magic-studio-capture
            (if (and magic-provider (magic-repl--session-review s))
                (magic-studio-pause nil (funcall thunk))
              (funcall thunk))))
      (setf (magic-repl--session-busy s) nil)
      (magic-repl--remember s magic-studio-capture-records)
      (when magic-studio-capture-problems
        (message "Capture incomplete (%s)" magic-studio-capture-problems)))))

(defun magic-repl--missing (input)
  (let ((values (magic-repl--context input)))
    (seq-find (lambda (key) (not (stringp (cdr (assoc key values)))))
              (magic-repl--slots input))))

(defun magic-repl--ensure-input (input)
  (when-let* ((missing (magic-repl--missing input)))
    (user-error "Unbound Hole ⟨%s⟩. Supply a value or bind empty Text explicitly" missing))
  (when (and (magic-repl--molecule-p input) (not (magic-repl--input-objects input)))
    (user-error "Use C-c o to capture the objects to compare")))

(defun magic-repl-bind-empty ()
  "Deliberately bind the selected Hole to the empty string."
  (interactive)
  (magic-repl-bind (magic-repl--here) ""))

(defvar magic-repl-environment-probe nil
  "Trusted (VARIABLES . MEASURE) for comparing two captured buffers.
MEASURE runs synchronously even in preview. Set this only from Lisp.")

(defconst magic-repl--adapted-operations
  '(magic-route-multi magic-route-tree magic-select-intervention magic-bisect-environment
    magic-find-omission magic-check-omissions magic-repair-loop
    magic-select-executor magic-adaptive-call magic-sufficient magic-prefer))

(declare-function magic-editor-menu "magic-editor-actions")
(declare-function magic-strategy-repl "magic-strategy")

(defun magic-repl-run-operation (name prompt objects &optional preview)
  "Adapt captured OBJECTS and PROMPT to NAME's Lisp argument contract.
Routing returns operation symbols. Only Lisp supplies the capabilities
and measurements for environment comparisons."
  (when (memq name magic-repl--adapted-operations)
    (magic-library-load)
    (mapc #'magic-object-check objects))
  (pcase name
    ((or 'magic-select-executor 'magic-adaptive-call 'magic-sufficient 'magic-prefer)
     (magic-strategy-repl name prompt objects preview))
    ((or 'magic-route-multi 'magic-route-tree)
     (let* ((kinds (delete-dups (mapcar #'magic-object-kind objects)))
            (menu (magic-editor-menu nil (memq 'dired kinds)))
            (evidence (magic-json `((count . ,(length objects))
                                    (kinds . ,(vconcat (mapcar #'symbol-name kinds)))))))
       (funcall name prompt
                (if (eq name 'magic-route-multi) menu
                  (mapcar (lambda (group) (cons (mapconcat #'car group " ") group))
                          (list (list (nth 0 menu) (nth 1 menu) (nth 3 menu))
                                (list (nth 2 menu) (nth 4 menu)))))
                :preview preview :evidence evidence)))
    ('magic-bisect-environment
     (unless (and (length= objects 2) magic-repl-environment-probe)
       (user-error "Capture reference and target and configure magic-repl-environment-probe"))
     (funcall name prompt (magic-object-buffer (car objects)) (magic-object-buffer (cadr objects))
              (car magic-repl-environment-probe) (cdr magic-repl-environment-probe) :preview preview))
    ('magic-select-intervention
     (funcall name prompt
              (cl-loop for obj in (cdr objects) for i from 1
                       collect (cons (format "v%d" i) (magic-object-text obj)))
              (magic-object-text (car objects)) :preview preview))
    ((or 'magic-find-omission 'magic-check-omissions 'magic-repair-loop)
     (unless (cdr objects) (user-error "Capture original passage(s), then the draft"))
     (let* ((sources (butlast objects)) (quotes (mapcar #'magic-object-text sources))
            (original (if (cdr sources) (string-join quotes "\n") (car sources)))
            (draft (magic-object-text (car (last objects)))))
       (apply name prompt original draft
              (append (when (eq name 'magic-check-omissions) (list quotes))
                      (list :preview preview)))))
    (_ (if preview (funcall name prompt objects :preview t) (funcall name prompt objects)))))

(defun magic-repl--operation-form (name prompt objects)
  (if (memq name magic-repl--adapted-operations)
      `(magic-repl-run-operation ',name ,prompt ,objects)
    `(,name ,prompt ,objects)))

(defun magic-repl--prepare (input)
  "Freeze INPUT or the first native call of a Molecule."
  (magic-repl--time 'prepare
    (magic-repl--ensure-input input)
    (let ((name (magic-repl--input-name input)))
      (cond
       ((eq name 'prompt)
        (magic-studio-prepare-components "prompt" (magic-repl--input-tier input)
                                         (magic-repl--input-system input)
                                         (magic-repl--input-text input)))
       ((magic-repl--personal input)
        (let* ((file (plist-get (magic-repl--input-entry input) :file))
               (magic-composition--parent-directory (and file (file-name-directory file))))
          (magic-composition--call (magic-repl--personal input) (magic-repl--context input) t)))
       ((and (magic-repl--molecule-p input)
             (not (eq (plist-get (magic-repl--input-entry input) :family) 'general)))
        (magic-repl-run-operation name (magic-repl--input-text input) (magic-repl--input-objects input) t))
       ((magic-repl--molecule-p input)
        (let ((group (magic-library-group
                      (if (memq name '(magic-choose magic-locate-then-revise)) 'choose 'assess)
                      (magic-repl--input-text input) (magic-repl--input-objects input))))
          (magic-library-prepare 'magic-decision-atom (plist-get group :context))))
       (t (magic-library-prepare name (magic-repl--context input)))))))

(defun magic-repl--register (session input producer)
  "Keep exactly one frozen submission. PRODUCER means a usable Text result."
  (let ((step (cl-incf (magic-repl--session-sequence session))))
    (setf (magic-repl--input-step input) step)
    (ring-insert (magic-repl--session-history session) input)
    (when producer (setf (magic-repl--session-answer-step session) step))
    step))

(defun magic-repl--preview-input (input item)
  "Snapshot the actual invocation. Never replay a whole procedure from one call."
  (if (not (or (magic-repl--personal input) (magic-repl--molecule-p input))) (magic-repl--snapshot input)
    (let* ((name (intern-soft (magic-studio-prepared-name item)))
           (entry (seq-find (lambda (e) (and (eq name (plist-get e :name))
                                             (eq 'atom (plist-get e :kind))))
                            (magic-library-catalog)))
           (values (alist-get 'values (magic-studio-prepared--read item)))
           (bindings (mapcar (lambda (pair) (cons (symbol-name (car pair)) (cdr pair))) values))
           (slot (car (plist-get entry :holes))))
      (when (and entry slot
                 (cl-every (lambda (key) (stringp (cdr (assoc key bindings)))) (plist-get entry :holes)))
        (magic-repl--input-create :name name :entry entry :slot slot
                                  :text (cdr (assoc slot bindings)) :values (assoc-delete-all slot bindings)
                                  :source (magic-repl--input-source input))))))

(defun magic-repl--prepared-record (session frozen record)
  "Associate successful submitted previews with their captured inputs.
Failures remain in observations. Never replace or reset the current draft."
  (magic-repl--remember session (list record))
  (when (and (equal (plist-get record :status) "ok") (stringp (plist-get record :text)))
    (setf (magic-repl--session-focus session) (list :record record)
          (magic-repl--session-result session) (plist-get record :text)
          (magic-repl--session-result-set session) t)
    (when frozen
      (magic-repl--register session (magic-repl--snapshot frozen) t)
      (when (buffer-live-p (magic-repl--session-prompt session))
        (with-current-buffer (magic-repl--session-prompt session)
          (setq magic-repl--position nil)
          (force-mode-line-update))))))

(defun magic-repl-preview (&optional historical)
  "Prepare the draft. On a transcript row inspect the actual recorded prompt."
  (interactive (list (get-text-property (point) 'magic-input)))
  (if (and historical (get-text-property (point) 'magic-records)) (magic-repl-original-prompt)
    (if historical
        (let ((item (or (get-text-property (point) 'magic-preparation)
                        (user-error "No preparation retained for this entry"))))
          (magic-studio-inspect-prepared item)
          (setq-local magic-studio-prepared--item nil header-line-format "  Prepared without provider · read only"))
      (magic-repl--preview-draft))))

(defun magic-repl--preview-draft ()
  (let* ((s (magic-repl--session)) (input (magic-repl--sync s))
         (item (magic-repl--prepare input))
         (frozen (magic-repl--preview-input input item)))
    (setf (magic-repl--session-prepared s) item)
    (magic-studio-inspect-prepared item (apply-partially #'magic-repl--prepared-record s frozen))
    (setq-local magic-studio-prepared--independent t)
    (when (or (magic-repl--personal input) (magic-repl--molecule-p input))
      (setq-local header-line-format
                  "  First inference only · no effects or continuation    k capacity    q back"))))

(defun magic-repl-previous-preparation ()
  "View the last frozen request, even with an incomplete current draft."
  (interactive)
  (let ((item (or (magic-repl--session-prepared (magic-repl--session))
                  (user-error "No previous preparation"))))
    (magic-studio-inspect-prepared item)
    (setq-local header-line-format "  Previous request · historical inspection only    q back"
                magic-studio-prepared--item nil)))


(defun magic-repl--append (s input title value &optional records)
  "Finish a prompt and retain a restorable copy of the exact entry."
  (magic-repl--time 'transcript
    (with-current-buffer (magic-repl--session-prompt s)
      (let ((inhibit-read-only t) (buffer-undo-list t)
            (start magic-repl--prompt-here)
            (body (if (stringp value) (substring-no-properties value)
                    (magic-print-value value (magic-repl--session-records s)))))
        (save-restriction
          (widen)
          (delete-region start (point-max))
          (goto-char start)
          (insert (propertize (format "  %02d   %s" (1+ (magic-repl--session-sequence s))
                                      (magic-repl--input-name input)) 'face 'bold)
                  (propertize (concat "    " title) 'face 'shadow) "\n"
                  (propertize (concat "  " (magic-repl--short (magic-repl--input-text input))) 'face 'shadow)
                  "\n\n"
                  (if (and magic-provider (not (magic-repl--molecule-p input)) (> (length body) 600))
                      (concat (substring body 0 600) "\n… Open the full answer with o or C-c v")
                    (if (> (length body) 4000) (concat (substring body 0 4000) "\n… See History for the full record") body))
                  "\n\n")
          (add-text-properties start (point)
                               (list 'read-only t 'rear-nonsticky t 'front-sticky '(read-only)
                                     'magic-input input 'magic-records records
                                     'magic-preparation (unless records (magic-repl--session-prepared s))))
          (setq magic-repl--prompt-here (point) magic-repl--position nil
                magic-repl--unsent nil)
          (let ((producer (and records (not (magic-repl--molecule-p input))
                               (stringp (magic-repl--session-result s))
                               (equal (magic-repl--session-result s) (magic-repl--session-answer s))
                               (magic-repl--session-last-batch s))))
            (magic-repl--register s input producer)
            (when producer
              (save-excursion
                (goto-char start) (forward-line 3)
                (put-text-property (point) (point-max) 'magic-answer-body t))
              (put-text-property start (point) 'magic-result
                                 (cons (magic-repl--input-step input) (magic-repl--session-result s)))))
          (let ((next (magic-repl--snapshot input)))
            (magic-repl--set-inventory next (magic-repl--input-slot next) nil)
            (setf (magic-repl--input-step next) nil
                  (magic-repl--input-parents next)
                  (assoc-delete-all (magic-repl--input-slot next) (magic-repl--input-parents next))
                  (magic-repl--input-text next) nil
                  (magic-repl--session-input s) next))))
      (magic-repl--draw s))))

(defun magic-repl--observed-first (s)
  "Recover the actual first handoff of the most recent evaluated form.
No re-rendering. The next execution still receives a fresh identity."
  (when-let ((bundle (plist-get (car (magic-repl--session-last-batch s)) :bundle)))
    (let ((item (magic-studio-prepared--freeze
                 (json-parse-string (json-serialize bundle) :object-type 'alist))))
      (magic-studio-prepared--read item)
      item)))

(defun magic-repl-submit ()
  "Evaluate the active Text or recall a previous turn without executing it.
Without a provider RET prepares a local snapshot. C-j inserts a newline."
  (interactive)
  (let ((s (magic-repl--session)))
    (if (< (point) magic-repl--start)
        (if-let ((saved (get-text-property (point) 'magic-input)))
            (progn
              (setq magic-repl--position nil)
              (magic-repl--restore s saved))
          (goto-char (point-max)))
      (let* ((input (magic-repl--snapshot (magic-repl--sync s)))
             (name (magic-repl--input-name input))
             (molecule (or (magic-repl--molecule-p input) (magic-repl--personal input)))
             (item (if (and molecule magic-provider) (progn (magic-repl--ensure-input input) nil)
                     (magic-repl--prepare input))))
        (when item (setf (magic-repl--session-prepared s) item))
        (if (not magic-provider)
            (let* ((bundle (magic-studio-prepared--read item))
                   (parts (alist-get 'components bundle)))
              (magic-repl--append
               s input (if molecule "No provider · first call prepared" "No provider · prepared locally")
               (if (equal (magic-studio-prepared-name item) "magic-decision-atom")
                   (format "Decision   %d objects   ·   %d characters across %d components   ·   C-c p inspect"
                           (length (magic-repl--input-objects input))
                           (cl-loop for v across parts sum (length (alist-get 'text v))) (length parts))
                 (mapconcat (lambda (v)
                              (let ((text (alist-get 'text v)))
                                (concat (alist-get 'role v) "   " (magic-studio--size text) "\n"
                                        (if (> (length text) 520)
                                            (concat (substring text 0 520) "…    C-c P inspect")
                                          text)))) parts "\n\n"))))
          (let ((result
                 (if (magic-repl--personal input) (magic-execution-run s input)
                   (magic-repl--run
                    s (lambda ()
                        (if molecule
                            (magic-repl-run-operation name (magic-repl--input-text input) (magic-repl--input-objects input))
                          (magic-studio-invoke-prepared item)))))))
            (when molecule
              (setf (magic-repl--session-prepared s)
                    (condition-case nil (magic-repl--observed-first s) (error nil))))
            (setf (magic-repl--session-result s) result (magic-repl--session-result-set s) t
                  (magic-repl--session-focus s) (list :record (car (last (magic-repl--session-last-batch s)))))
            (let* ((batch (magic-repl--session-last-batch s))
                   (last (car (last batch))))
              (magic-repl--append
               s input (format "%d call%s · %s · C-c h history"
                               (length batch) (if (= (length batch) 1) "" "s")
                               (or (plist-get last :resolved-model) (plist-get last :model)
                                   (plist-get last :tier) "provider"))
               (if (and (eq name 'magic-decision-atom) (stringp result))
                   (condition-case nil
                       (magic-decision-replay (cdr (assoc "questions" (magic-repl--context input)))
                                              result (cdr (assoc "evidence" (magic-repl--context input)))
                                              (plist-get last :id))
                     (magic-error result))
                 result) batch))))))))

(defun magic-repl--read-objects (kind buffer)
  "Capture the selected KIND from live BUFFER. Never infer selection from Text."
  (pcase kind
    ('dired (magic-objects-dired buffer))
    ('all-files (magic-dired-files buffer))
    ('sections (magic-buffer-sections buffer))
    ('paragraphs (magic-buffer-paragraphs buffer))
    ('hunks (magic-magit-hunks buffer))
    ('magit (list (magic-objects-magit buffer)))
    ('org (list (magic-objects-org buffer)))
    ('definition (list (magic-objects-defun buffer)))
    ('region (list (magic-objects-region buffer)))
    ('buffer (list (magic-objects-buffer buffer)))
    (_ (user-error "Unknown capture method %s" kind))))

(defun magic-repl--pick-objects ()
  (let* ((s (magic-repl--session))
         (source (magic-repl--session-source s))
         (kind (intern (completing-read "Capture: "
                                        '("buffer" "buffers" "region" "definition" "sections" "paragraphs" "org"
                                          "dired" "all-files" "magit" "hunks")
                                        nil t nil 'no-history))))
    (if (eq kind 'buffers)
        (let ((names (completing-read-multiple
                      "Choose buffers (comma separated): " (mapcar #'buffer-name (buffer-list))
                      nil t nil 'no-history)))
          (unless names (user-error "No buffers selected"))
          (magic-objects-buffers (mapcar #'get-buffer (delete-dups names))))
      (magic-repl--read-objects
       kind (get-buffer (read-buffer "Source buffer: " (and (buffer-live-p source) source) t))))))

;; Source inventories are local to the draft. They never enter a dispatch
;; or personal source file. Resolve them only while their projection matches.
(defun magic-repl--inventory (objects selected via)
  (cl-loop for obj in objects for n from 1
           collect (list :id (format "s%04d" n) :object obj :label (magic-object-label obj)
                         :text (magic-object-text obj) :via via :included (and (memq obj selected) t))))

(defun magic-repl--inventory-text (items)
  (mapconcat (lambda (item) (plist-get item :text))
             (seq-filter (lambda (item) (plist-get item :included)) items) "\n\n"))

(defun magic-repl--set-inventory (input key items)
  (setf (alist-get key (magic-repl--input-provenance input) nil t #'equal) items))

(defun magic-repl-bind-sources (key objects &optional included)
  "Fill KEY with original OBJECTS. Optional INCLUDED is a subset by identity."
  (dolist (o objects) (magic-object-check o))
  (unless (and objects (cl-every (lambda (o) (memq o objects)) included))
    (user-error "Select original objects"))
  (let ((items (magic-repl--inventory objects (or included objects) 'selection)))
    (magic-repl-bind key (magic-repl--inventory-text items) nil items)))

(defun magic-repl-bind-reading (key reading)
  "Bind KEY from READING and retain its considered and omitted rows."
  (let* ((assessed (plist-get (plist-get reading :assessment) :rows))
         (items (cl-loop for row in (plist-get reading :rows)
                         for id = (plist-get row :id)
                         for score = (seq-find (lambda (r) (equal (plist-get r :id) id)) assessed)
                         collect (append (list :included (and (member id (plist-get reading :included)) t)
                                               :via (cond ((member id (plist-get reading :pins)) 'pinned)
                                                          (score 'assessed) (t 'selection))
                                               :score (plist-get score :probability))
                                         (copy-sequence row)))))
    (magic-repl-bind key (magic-reading-text reading) nil items)))



(defun magic-repl--put (input name text)
  (magic-repl--set-inventory input name nil)
  (setf (magic-repl--input-parents input) (assoc-delete-all name (magic-repl--input-parents input)))
  (setf (magic-repl--input-expressions input)
        (assoc-delete-all name (magic-repl--input-expressions input)))
  (if (equal (magic-repl--input-slot input) name)
      (setf (magic-repl--input-text input) text)
    (setf (alist-get name (magic-repl--input-values input) nil nil #'equal) text)))

(defun magic-repl-bind (name value &optional producer inventory)
  "Bind NAME to Text or an original Magic object VALUE in the prompt loop.
For a collection use `magic-repl-set-objects'. No provider is called."
  (let* ((s (magic-repl--session)) (input (magic-repl--sync s)) (state (magic-repl--edit-state s))
         (text (if (magic-object-p value) (magic-object-text value) value)))
    (unless (member name (magic-repl--slots input))
      (user-error "Choose a Hole of this operation"))
    (unless (stringp text) (user-error "Explicitly convert this Lisp value to Text first"))
    (setq text (substring-no-properties text))
    (when producer
      (put-text-property 0 (length text) 'magic-producer (make-symbol "answer") text))
    (magic-repl--put input name text)
    (magic-repl--set-inventory
     input name (or inventory (and (magic-object-p value)
                                   (magic-repl--inventory (list value) (list value) 'capture))))
    (when producer
      (setf (alist-get name (magic-repl--input-parents input) nil nil #'equal)
            (cons producer (copy-sequence text))))
    (magic-repl--draw s state)
    (length text)))

(defun magic-repl-set-objects (objects)
  "Give the active session OBJECTS, a nonempty list of Magic objects.
For a single object, also populate a non-editing text Hole when present."
  (let* ((s (magic-repl--session)) (input (magic-repl--sync s)) (state (magic-repl--edit-state s)))
    (unless (and (consp objects) (proper-list-p objects) (cl-every #'magic-object-p objects))
      (user-error "Supply a nonempty list of Magic objects"))
    (setf (magic-repl--input-objects input) (copy-sequence objects)
          (magic-repl--input-source input) (magic-object-buffer (car objects))
          (magic-repl--session-source s) (magic-object-buffer (car objects)))
    (when (and (member "text" (magic-repl--slots input))
               (not (equal (magic-repl--input-slot input) "text")))
      (if (cdr objects)
          (magic-repl--put input "text" nil)
        (magic-repl--put input "text" (magic-object-text (car objects)))
        (magic-repl--set-inventory input "text" (magic-repl--inventory objects objects 'capture))))
    (magic-repl--draw s state)
    (length objects)))

(autoload 'magic-compose-context "magic-reading" nil t)
(declare-function magic-reading-text "magic-reading" (reading &optional separator))
(declare-function magic-reading-rows "magic-reading" (reading &optional omitted))

(defun magic-repl-compose ()
  "Edit captured context and resume this draft when selection finishes."
  (interactive)
  (let* ((s (magic-repl--session))
         (input (magic-repl--sync s))
         (name (magic-repl--input-name input))
         (many (magic-repl--molecule-p input))
         (slots (magic-repl--slots input))
         (key (unless many
                (if (and (derived-mode-p 'magic-repl-mode) (not current-prefix-arg)) (magic-repl--here)
                  (completing-read "Fill Hole: " slots nil t nil 'no-history
                                   (if (member "text" slots) "text" (car slots))))))
         (objects (or (magic-repl--input-objects input) (magic-repl--pick-objects)))
         (purpose (read-string "Context for: " (magic-repl--input-text input) 'no-history)))
    (magic-compose-context
     purpose objects
     (lambda (selection)
       (let ((magic-repl--evaluating s))
         (unless (and (eq name (magic-repl--input-name (magic-repl--session-input s)))
                      (or (buffer-live-p (magic-repl--session-prompt s))
                          (buffer-live-p (magic-repl--session-lisp s))))
           (user-error "Original operation changed or closed. The selection remains here"))
         (magic-repl--prompt s)
         (if many (magic-repl-set-objects
                   (mapcar (lambda (r) (plist-get r :object)) (magic-reading-rows selection)))
           (magic-repl-bind-reading key selection)))))))

(defun magic-repl-objects ()
  "Choose original Emacs objects for subsequent evaluations."
  (interactive)
  (let ((n (magic-repl-set-objects (magic-repl--pick-objects))))
    (message "%d object%s in *objects* · C-c i inspects the actual binding" n (if (= n 1) "" "s"))))

(defun magic-repl--read-slot (&optional input)
  (let* ((state (or input (magic-repl--input)))
         (keys (magic-repl--slots state)))
    (if (null (cdr keys)) (car keys)
      (completing-read "Hole: " keys nil t nil 'no-history
                       (or (cadr keys) (car keys))))))

(defun magic-repl-slot (name)
  "Change which Hole the prompt edits, retaining all other bindings."
  (interactive (list (magic-repl--read-slot)))
  (let* ((s (magic-repl--session)) (input (magic-repl--sync s)) (state (magic-repl--edit-state s))
         (context (magic-repl--context input)))
    (unless (member name (magic-repl--slots input)) (user-error "Unknown Hole"))
    (setf (magic-repl--input-text input) (cdr (assoc name context))
          (magic-repl--input-slot input) name
          (magic-repl--input-values input) (assoc-delete-all name context))
    (magic-repl--draw s state t)))

(defun magic-repl-set-input (name)
  "Supply a Hole from an Emacs object, file, answer, Lisp value or typed Text."
  (interactive (list (if current-prefix-arg (magic-repl--read-slot) (magic-repl--here))))
  (let* ((s (magic-repl--session))
         (from (read-char-choice
                "Use [o]bject  [f]ile  [a]nswer  [l]ast Lisp value  [t]ype Text: "
                '(?o ?f ?a ?l ?t)))
         (value
          (pcase from
            (?o (let ((objects (magic-repl--pick-objects)))
                  (when (cdr objects) (user-error "Choose one input. C-c o accepts collections"))
                  (car objects)))
            (?f (magic-studio-worksheet--file (read-file-name "UTF-8 file: " nil nil t)))
            (?a (or (magic-repl--session-answer s) (user-error "No answer yet")))
            (?l (let ((peer (magic-repl--session-lisp s)))
                  (unless (buffer-live-p peer) (user-error "Evaluate a Lisp expression first"))
                  (buffer-local-value '* peer)))
            (?t (read-string "Text: " nil 'no-history)))))
    (message "⟨%s⟩ · %d chars" name
             (if (eq from ?a) (magic-repl-bind-answer name) (magic-repl-bind name value)))))

(defun magic-repl-system (text)
  "Set the scratch system instruction to TEXT. Empty input clears it."
  (interactive (list (read-string "System Text (empty to clear): "
                                  (magic-repl--input-system (magic-repl--input)) 'no-history)))
  (let* ((s (magic-repl--session)) (input (magic-repl--sync s)) (state (magic-repl--edit-state s)))
    (unless (eq (magic-repl--input-name input) 'prompt)
      (user-error "This is a library operation. C-c w opens the materialized roles for editing"))
    (setf (magic-repl--input-system input) (unless (string-empty-p text) text))
    (magic-repl--draw s state)))

(defun magic-repl--switch (s name &optional entry)
  "Keep a separate draft for each operation. Transfer only chosen objects."
  (let* ((old (magic-repl--sync s))
         (drafts (magic-repl--session-drafts s)))
    (unless (eq name (magic-repl--input-name old))
      (setf (magic-repl--session-prepared s) nil))
    (puthash (magic-repl--input-name old) old drafts)
    (let* ((existing (gethash name drafts))
           (input (or existing (magic-repl--input-create :name name)))
           (objects (magic-repl--input-objects old)))
      (setf (magic-repl--input-entry input) (or entry (magic-repl--entry name)))
      (unless existing
        (setf (magic-repl--input-slot input) (car (magic-repl--slots input))
              (magic-repl--input-objects input) objects
              (magic-repl--input-source input) (magic-repl--session-source s))
        (when (and (not (magic-repl--personal input)) objects (not (cdr objects))
                   (member "text" (magic-repl--slots input)))
          (magic-repl--put input "text" (magic-object-text (car objects)))
          (magic-repl--set-inventory input "text" (magic-repl--inventory objects objects 'capture))))
      (setf (magic-repl--session-input s) input
            (magic-repl--session-source s) (magic-repl--input-source input))
      (magic-repl--prompt s)
      (setq magic-repl--position nil magic-repl--expanded nil magic-repl--level 'compact)
      (magic-repl--draw s))))

(defun magic-repl-use-entry (entry &optional session)
  "Set the active prompt to catalog ENTRY, retaining its earlier draft."
  (let* ((s (or session (magic-repl--available)))
         (name (plist-get entry :name))
         (current (magic-repl--session-input s))
         (existing (if (eq name (magic-repl--input-name current))
                       current (gethash name (magic-repl--session-drafts s)))))
    (when (and (plist-get entry :steps) existing (not (equal entry (magic-repl--input-entry existing))))
      ;; Do not reinterpret a retained draft against a changed signature.
      (setq s (magic-repl--available t)))
    (magic-repl--switch s name entry)))

(defun magic-repl-free ()
  "Resume this session's plain prompt and optional system Text."
  (interactive)
  (magic-repl--switch (magic-repl--session) 'prompt))

(defun magic-repl--insert-call (s entry)
  "Offer the actual Lisp call for ENTRY without evaluating it."
  (let* ((name (plist-get entry :name))
         (molecule (memq (plist-get entry :kind) '(procedure molecule action acting-molecule)))
         (form (if molecule
                   (prin1-to-string (magic-repl--operation-form name "" '*objects*))
                 (format "(magic-library-call '%s\n  (list %s))" name
                         (mapconcat
                          (lambda (k)
                            (format "(cons %S %s)" k
                                    (if (and (equal k "text")
                                             (magic-repl--input-objects (magic-repl--session-input s)))
                                        "(magic-object-text (car *objects*))" "\"\"")))
                          (plist-get entry :holes) "\n        ")))))
    (magic-repl--lisp s)
    (goto-char (point-max))
    (let ((start (point)))
      (insert form)
      (goto-char start)
      (when (search-forward "\"\"" (+ start (length form)) t) (backward-char)))))

(defun magic-repl-library ()
  "Choose an operation for the prompt, or insert a call in the Lisp loop."
  (interactive)
  (let* ((s (magic-repl--session))
         (lisp (derived-mode-p 'inferior-emacs-lisp-mode)))
    (magic-shelf (lambda (entry)
                   (if lisp (magic-repl--insert-call s entry)
                     (magic-repl-use-entry entry s))))))


(defvar magic-repl-operation-sources nil
  "Trusted functions returning extra picker entries with an :open command.")

;;; Completion is an operation picker. The shelf remains the full reference.
(defun magic-repl--pick-entry (&optional entries)
  (let* ((catalog (or entries (append (magic-composition-entries)
                                             (cl-mapcan #'funcall magic-repl-operation-sources)
                                             (magic-library-catalog))))
         (items (mapcar (lambda (item) (cons (symbol-name (plist-get item :name)) item)) catalog))
         (annotate
          (lambda (key)
            (when-let* ((item (cdr (assoc key items))))
              (let ((effect (memq (plist-get item :kind) '(action acting-molecule))))
                (concat (propertize (format "   %-7s " (if (eq (plist-get item :family) 'personal) "Saved" (magic-shelf-guide-path (magic-shelf-guide item))))
                                    'face 'font-lock-keyword-face)
                        (when effect (propertize "changes Emacs   " 'face 'warning))
                        (propertize (plist-get item :description) 'face 'shadow))))))
         (table (lambda (text predicate action)
                  (if (eq action 'metadata)
                      `(metadata (category . magic-operation)
                                 (annotation-function . ,annotate)
                                 (group-function . ,(lambda (candidate transform)
                                                     (if transform candidate
                                                       (capitalize (symbol-name (plist-get (cdr (assoc candidate items))
                                                                                        :family)))))))
                    (complete-with-action action items text predicate))))
         (key (completing-read "Operation: " table nil t nil 'no-history)))
    (or (cdr (assoc key items)) (user-error "Select a library operation"))))

(defun magic-repl-choose ()
  "Select an operation through the configured completion interface."
  (interactive)
  (let ((entry (magic-repl--pick-entry)))
    (cond ((plist-get entry :open) (funcall (plist-get entry :open)))
          ((and (not (plist-get entry :steps)) (derived-mode-p 'magic-repl-lisp-mode))
           (magic-repl--insert-call (magic-repl--session) entry))
          (t (magic-repl-use-entry entry)))))

(defun magic-repl-definition (&optional candidate)
  "Follow the library operation or the source expression of this prompt."
  (interactive)
  (if (and (not candidate) (markerp (magic-repl--input-origin (magic-repl--target-input)))
           (marker-buffer (magic-repl--input-origin (magic-repl--target-input))))
      (let ((target (magic-repl--input-origin (magic-repl--target-input))))
        (pop-to-buffer (marker-buffer target))
        (goto-char target))
    (let* ((name (if candidate (intern-soft candidate) (magic-repl--input-name (magic-repl--target-input))))
           (file (and name (symbol-file name 'defun))))
      (unless file (user-error "Select a library operation with a source definition"))
      (find-file-other-window (if (string-suffix-p ".elc" file) (substring file 0 -1) file))
      (goto-char (point-min))
      (re-search-forward (concat "^(\\(?:magic-defatom\\|cl-defun\\|defun\\)\\s-+" (regexp-quote (symbol-name name)) "\\_>"))
      (beginning-of-line))))

(defun magic-operation-source (name) (interactive "sOperation: ") (magic-repl-definition name))
(defun magic-operation-template (name)
  (interactive "sOperation: ")
  (let* ((entry (magic-repl--entry (intern-soft name))) (tpl (plist-get entry :template)))
    (unless tpl (user-error "Visit the procedure definition to inspect its individual calls"))
    (magic-studio-text-open (expand-file-name (concat "templates/t_" tpl) (magic-library-root)))))

(defvar-keymap magic-operation-embark-map
  "s" #'magic-operation-source "e" #'magic-operation-template)

(defun magic-repl-use-result (entry &optional hole)
  "Bind the answer at point to ENTRY. Prefer a Text input. Never submit."
  (interactive
   (list (magic-repl--pick-entry
          (append (magic-composition-entries)
                  (seq-filter (lambda (e) (and (eq (plist-get e :kind) 'atom)
                                               (equal (plist-get e :tier) "generation")))
                              (magic-library-catalog))))))
  (let* ((s (magic-repl--session))
         (row (magic-repl--target-answer))
         (text (cdr row)) (step (car row))
         (holes (plist-get entry :holes))
         (target (or hole (car (seq-intersection '("text" "draft" "source" "evidence" "before") holes #'equal))
                     (car (last holes)))))
    (unless (member target holes) (user-error "Choose a Text Hole"))
    (magic-repl-use-entry entry s)
    (magic-repl-bind target text step)
    (let ((next (or (seq-find (lambda (name) (string-blank-p (or (magic-repl-hole name) ""))) holes)
                    (car (remove target holes)) target)))
      (magic-repl-slot next)
      (magic-repl--focus next t))))

(defun magic-repl-resolve-binding (choice)
  "Restore an inherited answer, fix the value, or expose it as an argument."
  (interactive (list (completing-read "Extract this Hole as: "
                                      '("argument" "literal" "restore") nil t)))
  (let* ((s (magic-repl--session)) (input (magic-repl--sync s)) (state (magic-repl--edit-state s))
         (slot (magic-repl--here)) (parent (assoc slot (magic-repl--input-parents input)))
         (value (cdr (assoc slot (magic-repl--context input)))))
    (pcase choice
      ("restore"
       (unless (integerp (cadr parent)) (user-error "No inherited answer here"))
       (magic-repl--put input slot (cddr parent))
       (push parent (magic-repl--input-parents input)))
      ("literal"
       (unless value (user-error "Supply a value first"))
       (setf (alist-get slot (magic-repl--input-parents input) nil nil #'equal)
             (cons :literal value)))
      ("argument" (setf (magic-repl--input-parents input)
                        (assoc-delete-all slot (magic-repl--input-parents input))))
      (_ (user-error "Unknown binding choice")))
    (magic-repl--draw s state)))

(defun magic-repl--wrap (variable affixes)
  (if (or (null affixes) (equal affixes '("" . ""))) variable
    (cons 'concat (remove "" (list (car affixes) variable (cdr affixes))))))

(defun magic-repl--required-steps (history step)
  "Return the explicit dependency closure ending at STEP in submission order."
  (let ((wanted (list step)) result)
    (dolist (item (ring-elements history))
      (when (memq (magic-repl--input-step item) wanted)
        (push item result)
        (dolist (ref (magic-repl--input-parents item))
          (when (and (integerp (cadr ref))
                     (not (magic-repl--detached ref (cdr (assoc (car ref) (magic-repl--context item))))))
            (unless (magic-repl--affixes (cddr ref) (cdr (assoc (car ref) (magic-repl--context item))))
              (user-error "Edited ⟨%s⟩ in step %s. Resolve its binding in the Molecule editor"
                          (car ref) (magic-repl--input-step item)))
            (cl-pushnew (cadr ref) wanted)))))
    (unless (= (length result) (length wanted))
      (user-error "A producing step is no longer in prompt history. Use chronological extraction"))
    result))

(defun magic-repl-draft-dependencies (name &optional choose)
  "Draft from the submission at point or the latest one and its producers."
  (interactive (list (read-string "Function: " "my-operation" 'no-history) current-prefix-arg))
  (let* ((s (magic-repl--session)) (history (magic-repl--session-history s))
         (item (or (get-text-property (point) 'magic-input)
                   (and (not (ring-empty-p history)) (ring-ref history 0))))
         (step (and item (magic-repl--input-step item))))
    (unless step (user-error "Select a submitted operation"))
    (magic-repl-draft-chain name 1 choose (magic-repl--required-steps history step))))


;;; Source projection. Only read data. Never evaluate an argument to inspect it.
(defun magic-repl--render-template (entry)
  (dolist (role '(:system :template))
    (when-let* ((name (plist-get entry role)))
      (let* ((template (magic-template-load
                        (expand-file-name (concat "templates/t_" name) (magic-library-root))))
             (chunks (magic-template-chunks template))
             (holes (magic-template-holes template)))
        (insert (propertize (if (eq role :system) "  SYSTEM\n" "  USER\n") 'face 'shadow)
                (aref chunks 0))
        (dotimes (i (length holes))
          (let ((key (aref holes i)))
            (insert (propertize (format "⟨%s⟩" key) 'magic-slot key 'face 'magic-invocation-field
                                'mouse-face 'highlight 'keymap magic-repl-field-map)
                    (aref chunks (1+ i)))))
        (insert "\n\n")))))

(defun magic-repl-edit-template ()
  "Open both base templates as an editable worksheet with the current values.
Unbound Holes start empty. The worksheet is an independent unsaved draft."
  (interactive)
  (let* ((input (magic-repl--target-input))
         (entry (magic-repl--input-entry input))
         (context (magic-repl--context input)))
    (unless (eq (plist-get entry :kind) 'atom) (user-error "Select a declared Atom first"))
    (let* ((templates
            (cl-loop for role in '(:system :template)
                     for name = (plist-get entry role)
                     when name collect
                     (cons role (magic-template-load
                                 (expand-file-name (concat "templates/t_" name) (magic-library-root))))))
           (sheet (magic-studio-worksheet-open "" nil (symbol-name (plist-get entry :name))
                                                (plist-get entry :tier))))
      (with-current-buffer sheet
        (let ((buffer-undo-list t))
          (dolist (part templates)
            (let* ((tpl (cdr part)) (chunks (magic-template-chunks tpl))
                   (holes (magic-template-holes tpl)))
              (insert (aref chunks 0))
              (dotimes (i (length holes))
                (let* ((key (aref holes i)) (text (or (cdr (assoc key context)) "")))
                  (puthash key text magic-studio-worksheet--examples)
                  (puthash key text magic-studio-worksheet--values)
                  (magic-studio-worksheet--marker key)
                  (insert (aref chunks (1+ i)))))
              (when (eq (car part) :system) (magic-studio-worksheet--marker 'user)))))
        (goto-char 1)
        (set-buffer-modified-p nil))
      sheet)))


(defun magic-repl-template ()
  "Toggle the template and its editable inputs in this session."
  (interactive)
  (let* ((s (magic-repl--session)) (input (magic-repl--sync s)))
    (unless (eq (plist-get (magic-repl--input-entry input) :kind) 'atom)
      (user-error "Select a declared Atom. Use the source view for a procedure"))
    (unless (derived-mode-p 'magic-repl-mode) (magic-repl--prompt s))
    (setq magic-repl--level (if (eq magic-repl--level 'template) 'compact 'template))
    (magic-repl--change-view)))

(defun magic-repl--literal-bindings (expression)
  "Recognize literal alists and list/cons syntax without running Lisp."
  (pcase expression
    (`(quote ,rows)
     (when (proper-list-p rows)
       (cl-loop for pair in rows when (and (consp pair) (stringp (car pair)) (stringp (cdr pair)))
                collect (cons (car pair) (substring-no-properties (cdr pair))))))
    (`(list . ,pairs)
     (cl-loop for pair in pairs
              when (and (proper-list-p pair) (= 3 (length pair)) (eq (car pair) 'cons)
                        (stringp (cadr pair)))
              collect (cons (cadr pair) (nth 2 pair))))))

(defun magic-repl--source-call ()
  (let ((read-circle nil) (catalog (magic-library-catalog)) result)
    (save-excursion
      (when (and (eq (char-before) ?\)) (not (eq (char-after) ?\())) (backward-char))
      (skip-chars-forward " \t")
      (catch 'found
        (while t
          (unless (eq (char-after) ?\()
            (if-let* ((outer (nth 1 (syntax-ppss)))) (goto-char outer)
              (user-error "Place point inside a Magic library invocation")))
          (let* ((start (point))
                 (form (save-excursion (read (current-buffer))))
                 (name (pcase (car-safe form)
                         ('magic-library-call (and (eq (car-safe (nth 1 form)) 'quote) (cadr (nth 1 form))))
                         ('magic-defatom (nth 1 form))
                         (_ (car-safe form))))
                 (entry (seq-find (lambda (item) (eq name (plist-get item :name))) catalog)))
            (when entry
              (setq result (list entry form (copy-marker start)))
              (throw 'found t))
            (unless (nth 1 (syntax-ppss)) (user-error "No enclosing registered Magic operation"))
            (goto-char (nth 1 (syntax-ppss)))))))
    result))

;;;###autoload
(defun magic-repl-from-lisp ()
  "Open the library form at point as a fresh prompt, without evaluation.
Copy literal Text bindings. Keep computed expressions as unbound hints."
  (interactive)
  (pcase-let* ((`(,entry ,form ,marker) (magic-repl--source-call))
               (bindings (pcase (car form)
                           ('magic-library-call (magic-repl--literal-bindings (nth 2 form)))
                           ('magic-defatom nil)
                           (_ (when-let* ((key (plist-get entry :input))) (list (cons key (nth 1 form))))))))
    (magic-repl t)
    (magic-repl-use-entry entry)
    (let* ((input (magic-repl--input)) (keys (magic-repl--slots input)))
      (setf (magic-repl--input-origin input) marker)
      (dolist (key keys)
        (when-let* ((pair (assoc key bindings)))
          (if (stringp (cdr pair))
              (magic-repl--put input key (substring-no-properties (cdr pair)))
            (push (cons key (cdr pair)) (magic-repl--input-expressions input)))))
      (setq magic-repl--level (if (eq (plist-get entry :kind) 'atom) 'template 'full))
      (magic-repl--draw (magic-repl--session))
      (goto-char magic-repl--prompt-here)
      (current-buffer))))

(defun magic-repl-code ()
  "Open the current Atom as unsaved editable Lisp. Never evaluate it."
  (interactive)
  (let* ((input (magic-repl--target-input))
         (name (magic-repl--input-name input))
         (values (magic-repl--context input)))
    (unless (eq (plist-get (magic-repl--input-entry input) :kind) 'atom)
      (user-error "Use this on a declared Atom or visit the procedure source"))
    (let ((form
           `(magic-library-call ',name
              (list ,@(cl-loop for key in (magic-repl--slots input)
                               for expr = (assoc key (magic-repl--input-expressions input))
                               for val = (cdr (assoc key values))
                               collect `(cons ,key ,(cond ((and expr (or (not val) (equal val ""))) (cdr expr))
                                                         (val (substring-no-properties val))
                                                         (t (intern (concat "input-" key))))))))))
      (pop-to-buffer-same-window (generate-new-buffer "*Magic invocation source*"))
      (emacs-lisp-mode)
      (setq-local buffer-auto-save-file-name nil
                  header-line-format "  Lisp draft · may contain private Text    C-c C-p open as prompt")
      (local-set-key (kbd "C-c C-p") #'magic-repl-from-lisp)
      (let ((print-length nil) (print-level nil) (print-quoted t)) (insert (pp-to-string form)))
      (goto-char (point-min)))))


(defun magic-repl--target-input ()
  "The submission under point, otherwise the draft with current edits."
  (or (get-text-property (point) 'magic-input) (magic-repl--sync (magic-repl--session))))

(defun magic-repl--target-answer ()
  "Return (STEP . TEXT) without borrowing another submission's answer."
  (let ((s (magic-repl--session)))
    (or (get-text-property (point) 'magic-result)
        (when (get-text-property (point) 'magic-input)
          (user-error "This submission has no reusable Text result"))
        (when-let* ((answer (magic-repl--session-answer s)))
          (cons (magic-repl--session-answer-step s) answer))
        (user-error "No answer yet. R in History imports an observation"))))

(defun magic-repl--target-record ()
  "Use the final call of the selected submission, even after later runs."
  (if (get-text-property (point) 'magic-input)
      (or (car (last (get-text-property (point) 'magic-records)))
          (user-error "This submission has no linked execution record"))
    (car (magic-repl--session-records (magic-repl--session)))))

(defun magic-repl--record-label (record)
  (format "%s · %s" (plist-get record :atom) (plist-get record :id)))

(defun magic-repl-copy-answer ()
  "Copy the complete selected Text, including anything folded in the display."
  (interactive)
  (kill-new (substring-no-properties (cdr (magic-repl--target-answer)))))

(defun magic-repl-name-answer (name)
  (interactive (list (read-string "Keep answer as: " nil 'no-history)))
  (let ((answer (magic-repl--target-answer)))
    (magic-keep name (cdr answer) (format "Answer %s" (or (car answer) "from observation")))))

(defun magic-repl-use-here ()
  "Fill the current draft Hole from the selected answer and advance."
  (interactive)
  (let* ((answer (magic-repl--target-answer)) (slot (magic-repl--here)))
    (magic-repl-bind slot (cdr answer) (car answer))
    (let* ((slots (magic-repl--slots (magic-repl--input)))
           (next (or (cadr (member slot slots)) (car slots))))
      (magic-repl--focus next t))))

(defun magic-repl-answer-diff ()
  "Compare the answer at point with a second recorded answer locally."
  (interactive)
  (let* ((s (magic-repl--session)) (a (magic-repl--target-record))
         (others (cl-loop for r in (magic-repl--session-records s)
                          when (and (not (eq a r)) (stringp (plist-get r :text)))
                          collect (cons (magic-repl--record-label r) r)))
         (b (cond ((null others) (user-error "No other answer in this session"))
                  ((cdr others) (cdr (assoc (completing-read "Compare with: " others nil t) others)))
                  (t (cdar others)))))
    (magic-studio-compare-text (plist-get a :text) (plist-get b :text)
                               (magic-repl--record-label a) (magic-repl--record-label b))))

(defun magic-repl-original-prompt ()
  "Inspect the exact dispatch of the selected answer, with no send action."
  (interactive)
  (let* ((record (magic-repl--target-record)) (bundle (plist-get record :bundle)))
    (unless bundle (user-error "This observation has no retained request"))
    (magic-studio-inspect-prepared
     (magic-studio-prepared--freeze (json-parse-string (json-serialize bundle) :object-type 'alist)))
    (setq-local magic-studio-prepared--item nil
                header-line-format (concat "  Recorded · " (magic-repl--record-label record)
                                           "    Read only    q back"))))

(defun magic-repl-value ()
  "Inspect the selected answer, or the latest answer from the draft."
  (interactive)
  (let ((answer (magic-repl--target-answer)))
    (magic-studio-value-open (if (car answer) (format "Answer %02d" (car answer)) "Latest answer")
                             (cdr answer))))

(defun magic-repl-history ()
  "Open the selected submission's actual call. From the draft open the latest."
  (interactive)
  (let* ((records (reverse (magic-repl--session-records (magic-repl--session))))
         (target (magic-repl--target-record)))
    (unless records (user-error "No executions here yet. Use C-c H to read a retained call"))
    (magic-studio-history-show records (or (cl-position target records :test #'eq)
                                           (user-error "This call is no longer in session history")))))


(defun magic-repl-load-history ()
  "Inspect a retained file. Press R on a call to take it into the REPL."
  (interactive)
  (setq magic-repl--active (magic-repl--session))
  (call-interactively #'magic-studio-history-open))

(defun magic-repl--record-focus (record id selected)
  (with-temp-buffer
    (setq-local magic-studio-decisions--record record)
    (magic-studio-decisions--decode)
    (let* ((d magic-studio-decisions--batch)
           (key (and d (if (member id magic-studio-decisions--ids) id magic-studio-decisions--id)))
           (answer (and key (magic-decision-answer d key))))
      (list :record record :id key :selected selected
            :result (or d (plist-get record :text))
            :question (when key (gethash key magic-studio-decisions--questions))
            :answer answer :evidence (and d magic-studio-decisions--evidence)
            :options (when (and answer (gethash "probabilities" answer))
                       (magic-decision-distribution d key))))))

;;;###autoload
(defun magic-repl-use-record (&optional record id selected)
  "Take the focused result into IELM, with optional ID and SELECTED IDs.
No historical live object is guessed. No expression is evaluated here."
  (interactive)
  (let* ((row (get-text-property (point) 'magic-judgment))
         (decision (derived-mode-p 'magic-studio-decisions-mode))
         (r (or record (if decision magic-studio-decisions--record (magic-studio-history-current))))
         (which (or id (if decision magic-studio-decisions--id (plist-get row :id))))
         (s (magic-repl--available)) (text (plist-get r :text)))
    (unless (stringp text) (user-error "No answer Text in this observation"))
    (let* ((focus (magic-repl--record-focus r which selected))
           (value (plist-get focus :result)))
      (magic-repl--remember s (list r))
      (setf (magic-repl--session-answer-step s) nil
            (magic-repl--session-answer s) text
            (magic-repl--session-focus s) focus
            (magic-repl--session-result s) value
            (magic-repl--session-result-set s) t)
      (magic-repl--lisp s)
      (message "Imported %s as *result* · *answer* is the original Text"
               (if (magic-decision-p value)
                   (format "Decision %s" (plist-get focus :id)) "response")))))

;;;###autoload
(defun magic-repl-use-selection ()
  "Take the current question and local membership into native Lisp."
  (interactive)
  (require 'magic-studio-consequences)
  (let ((id (magic-studio-consequences--id))
        (ids (cl-loop for (key _mass keep) in
                      (magic-studio-consequences--rank magic-studio-consequences--policy
                                                       magic-studio-consequences--verdict)
                      when keep collect key)))
    (unless (buffer-live-p magic-studio-consequences--source) (user-error "Decision buffer closed"))
    (magic-repl-use-record
     (buffer-local-value 'magic-studio-decisions--record magic-studio-consequences--source) id ids)))

(defun magic-repl--template-plan (bundle parts)
  "Recover only boundaries proved by the library stores and actual values."
  (let* ((entry (cl-find-if (lambda (item)
                              (and (eq (plist-get item :kind) 'atom)
                                   (equal (symbol-name (plist-get item :name)) (gethash "atom" bundle))))
                            (magic-library-catalog)))
         (values (gethash "values" bundle))
         (magic-env (list :template-path (magic-library-root)))
         plan)
    (when (and entry (hash-table-p values) (not (seq-some #'identity (gethash "variants" bundle))))
      (catch 'different
        (dolist (part parts)
          (let* ((role (plist-get part :role))
                 (key (pcase role ("user" :template) ("system" :system)))
                 (name (and key (plist-get entry key)))
                 (template (and name (magic--template name))))
            (unless template (throw 'different nil))
            (let* ((holes (magic-template-holes template))
                   (chunks (magic-template-chunks template))
                   (pos 0))
              (dotimes (i (length holes))
                (let* ((hole (aref holes i)) (text (gethash hole values)))
                  (unless (and (stringp text) (> (length text) 0))
                    (throw 'different nil))
                  (cl-incf pos (length (aref chunks i)))
                  (push (list role pos (+ pos (length text)) hole) plan)
                  (cl-incf pos (length text))))
              (unless (equal (plist-get part :text)
                             (magic-template-render template
                              (cl-loop for hole across holes collect (cons hole (gethash hole values)))))
                (throw 'different nil)))))
        ;; Apply edits from the end back so all character offsets survive.
        plan))))

(defun magic-repl-worksheet (&optional recorded)
  "Promote only the current complete draft to an editable worksheet.
With prefix RECORDED open the last observed call. Restore known library
Holes only when re-rendering with those values gives the exact components."
  (interactive "P")
  (let* ((s (magic-repl--session)) (input (magic-repl--sync s))
         (records (magic-repl--session-records s))
         (record (when (or recorded (get-text-property (point) 'magic-records))
                   (or (magic-repl--target-record) (user-error "No recorded call"))))
         (item (unless record (or (get-text-property (point) 'magic-preparation)
                                   (magic-repl--prepare input))))
         (bundle (if record (plist-get record :bundle)
                   (json-parse-string (magic-studio-prepared-json item))))
         (parts (if record (plist-get record :components)
                  (magic-studio-history--parts (gethash "components" bundle) "text")))
         (plan (and bundle (magic-repl--template-plan bundle parts)))
         (sheet (if record (magic-studio-worksheet-from-record record)
                  (magic-studio-worksheet-open
                   (plist-get (car (last parts)) :text)
                   (and (cdr parts) (plist-get (car parts) :text))
                   (magic-studio-prepared-name item) (magic-studio-prepared-tier item)))))
    (when plan
      (let ((buffer-undo-list t))
        (dolist (range plan)
          (let ((offset (if (and (equal (car range) "user") (cdr parts))
                            (1+ (magic-studio-worksheet--divider)) (point-min))))
            (magic-studio-worksheet-extract (+ offset (nth 1 range))
                                           (+ offset (nth 2 range)) (nth 3 range)))))
      (set-buffer-modified-p nil)
      (goto-char 1))
    (dolist (r (reverse records))
      (unless (eq r record) (magic-studio-worksheet-result sheet r)))
    (message (if plan "Library Holes restored from exact component matches. Review before export"
               "Concrete Text only. Extract any private examples before exporting"))
    sheet))

(defun magic-repl-compare (&optional system)
  "Compare the current user component with the previous preparation.
With prefix compare SYSTEM Text. No previous answer is reused as a prediction."
  (interactive "P")
  (let* ((s (magic-repl--session))
         (a (or (magic-repl--session-prepared s) (magic-repl--observed-first s)
                (user-error "Prepare or submit a prompt first")))
         (b (magic-repl--prepare (magic-repl--sync s)))
         (role (if system "system" "user")))
    (cl-labels ((body (item)
                  (let ((components (alist-get 'components (magic-studio-prepared--read item))))
                    (or (cl-loop for entry across components
                                 when (equal role (alist-get 'role entry))
                                 return (alist-get 'text entry))
                        (user-error "No %s component in %s" role (magic-studio-prepared-name item))))))
      (magic-studio-compare-text (body a) (body b)
                                 (format "Previous %s · %s" (magic-studio-prepared-name a) role)
                                 (format "Draft %s · %s" (magic-studio-prepared-name b) role)))))

(defun magic-repl-review ()
  "Toggle interactive dispatch review for this pair of buffers."
  (interactive)
  (let ((s (magic-repl--session)))
    (cond
     ((not (magic-repl--session-review s)) (setf (magic-repl--session-review s) t))
     ((not magic-provider) (user-error "No live provider"))
     ((yes-or-no-p "Send native calls directly for both REPLs in this session until review is restored? ")
      (setf (magic-repl--session-review s) nil)))
    (force-mode-line-update t)))

(defun magic-repl--print-output (text)
  "Print the value already returned by IELM, leaving errors and stdout alone."
  ;; With FOR-EFFECT, IELM emits just its prompt on success. Its * is the
  ;; complete value by then. Never serialize and re-read a live object.
  (if (and (equal text ielm-prompt-internal)
           (not (ring-empty-p comint-input-ring))
           (not (ielm-is-whitespace-or-comment (ring-ref comint-input-ring 0))))
      (condition-case err
          (concat (magic-repl--time 'print (magic-print-value (symbol-value '*) *calls*))
                  "\n" text)
        (error (concat "Result retained in * · display failed ("
                       (error-message-string err) ")\n" text)))
    text))

(defun magic-repl--lisp-eval (action &optional quiet)
  (let ((s (magic-repl--session))
        (comint-preoutput-filter-functions
         (if quiet comint-preoutput-filter-functions
           (cons #'magic-repl--print-output comint-preoutput-filter-functions))))
    (magic-repl--sync s)
    (magic-repl--run s action)))

(defun magic-repl-lisp-return ()
  "Evaluate complete Lisp input with access to the shared Magic session."
  (interactive)
  (magic-repl--lisp-eval (lambda () (ielm-return t))))

(defun magic-repl-lisp-send ()
  (interactive)
  (magic-repl--lisp-eval (lambda () (ielm-send-input t))))

(defun magic-repl-lisp-effect ()
  (interactive)
  (magic-repl--lisp-eval #'ielm-return-for-effect t))

(defun magic-repl-sibling ()
  "Switch between the prompt and Lisp loops without consuming either draft."
  (interactive)
  (let ((s (magic-repl--session)))
    (if (derived-mode-p 'magic-repl-mode)
        (progn (magic-repl--sync s) (magic-repl--lisp s))
      (magic-repl--prompt s))))

(defun magic-repl--function-source (name args forms)
  "Open an unsaved ordinary Lisp definition. Never evaluate the selection."
  (unless (and (string-match-p "\\`[[:alpha:]][[:alnum:]-]*\\'" name)
               (cl-every (lambda (k) (string-match-p "\\`[[:alpha:]][[:alnum:]-]*\\'" k)) args)
               (= (length args) (length (delete-dups (copy-sequence args)))))
    (user-error "Use distinct words or hyphenated names"))
  (let ((buffer (generate-new-buffer (format "*Magic function %s*" name))))
    (pop-to-buffer-same-window buffer)
    (emacs-lisp-mode)
    (setq-local buffer-auto-save-file-name nil
                header-line-format
                "  Draft · review free variables and private literals before evaluation or C-x C-w")
    (insert ";;; -*- lexical-binding: t; -*-\n(require 'magic-library)\n\n"
            "(defun " name " (" (string-join args " ") ")\n")
    (dolist (text forms) (insert text "\n"))
    (when (and (bolp) (not (save-excursion (forward-line -1) (looking-at-p ".*;"))))
      (delete-char -1))
    (insert ")\n")
    (indent-region (point-min) (point-max))
    (goto-char 1)
    buffer))

(defun magic-repl-extract-function (name)
  "Draft a Lisp function from selected IELM inputs or a Molecule question.
The source stays unsaved. Review captured literals and free variables."
  (interactive (list (read-string "New Lisp function: " nil 'no-history)))
  (if (derived-mode-p 'inferior-emacs-lisp-mode)
      (let* ((rows (cl-loop for form in (ring-elements comint-input-ring)
                            for n from 1
                            collect (cons (format "%03d  %s" n
                                                 (string-replace "," "‚" (magic-studio--brief form 88)))
                                          form)))
             (keep (completing-read-multiple
                    "Forms (newest first, choose with commas): " rows nil t nil 'no-history))
             (forms (cl-loop for row in (reverse rows) when (member (car row) keep) collect (cdr row)))
             (args (split-string (read-string "Parameter names separated by spaces: " nil 'no-history)
                                 "[ \t]+" t)))
        (unless forms (user-error "Choose at least one typed Lisp form"))
        (magic-repl--function-source name args forms))
    (let* ((s (magic-repl--session)) (draft (magic-repl--sync s))
           (history (magic-repl--session-history s))
           (input (if (and (null (magic-repl--input-text draft))
                           (not (ring-empty-p history)))
                      (ring-ref history 0) draft)))
      (unless (magic-repl--molecule-p input)
        (user-error "Use C-c w to extract a template from this Atom"))
      (magic-repl--function-source
       name '("objects")
       (list (format "(%s %S objects)" (magic-repl--input-name input)
                     (substring-no-properties (magic-repl--input-text input))))))))

(defun magic-repl-bind-answer (name)
  "Bind the answer at point or, in the draft, the latest observed answer."
  (let ((answer (magic-repl--target-answer)))
    (magic-repl-bind name (cdr answer) (car answer))))

(defun magic-repl--choose-binding (step operation hole proposed earlier)
  (let* ((choices (append '("argument" "literal") (mapcar #'symbol-name earlier)))
         (default (cond ((eq proposed :literal) "literal") (proposed (symbol-name proposed)) (t "argument")))
         (choice (completing-read
                  (format "%d %s / %s from (default %s): " step operation hole default)
                  choices nil t nil 'no-history default)))
    (cond ((equal choice "argument") nil)
          ((equal choice "literal") :literal)
          (t (intern choice)))))

(defun magic-repl-chain-form (name count &optional choose selected)
  "Draft NAME from the last COUNT prompt steps, oldest first, without running.
Keep known answer dependencies. Other inputs become arguments by default.
CHOOSE receives step number, operation, Hole, recorded parent and earlier
Text variables. Return one such variable, :literal or nil for an argument."
  (let* ((history (magic-repl--session-history (magic-repl--session)))
         (steps (or selected (and (natnump count) (> count 0) (<= count (ring-length history))
                     (reverse (seq-take (ring-elements history) count)))))
         args bindings parents earlier)
    (unless (and steps (string-match-p "\\`[[:alpha:]][[:alnum:]-]*\\'" name))
      (user-error "Choose a function name and a valid number of prompt steps"))
    (cl-loop for input in steps for n from 1
             for op = (magic-repl--input-name input)
             for var = (intern (format "step-%d" n))
             for context = (magic-repl--context input)
             do
             (cl-labels
                 ((arg (slot)
                    (let ((sym (intern (format "input-%d-%d-%s" n (1+ (length args))
                                               (replace-regexp-in-string "[^a-zA-Z0-9-]" "-" slot)))))
                      (push sym args) sym))
                  (bind (slot value)
                    (let* ((saved (assoc slot (magic-repl--input-parents input)))
                           (wrap (and saved (magic-repl--affixes (cddr saved) value)))
                           (parent (cond ((or (eq (cadr saved) :literal) (magic-repl--detached saved value)) :literal)
                                         (wrap (cdr (assq (cadr saved) parents)))
                                         ((and saved (not choose))
                                          (user-error "Choose a binding for edited ⟨%s⟩" slot))))
                           (chosen (if choose (funcall choose n op slot parent (reverse earlier)) parent)))
                      (cond ((null chosen) (arg slot))
                            ((eq chosen :literal) (substring-no-properties value))
                            ((memq chosen earlier)
                             (magic-repl--wrap chosen (and (eq chosen parent) wrap)))
                            (t (user-error "Choose an earlier Text result for %s" slot))))))
               (let ((call
                      (cond
                       ((eq op 'prompt)
                        `(magic-studio-invoke-prepared
                          (magic-studio-prepare-components
                           "prompt" ,(magic-repl--input-tier input)
                           ,(when-let* ((sys (magic-repl--input-system input))) (bind "system" sys))
                           ,(bind "user" (cdr (assoc "user" context))))))
                       ((magic-repl--personal input)
                        `(magic-composition-call
                          ,(symbol-name op) (list ,@(cl-loop for key in (magic-repl--slots input)
                                                            collect `(cons ,key ,(bind key (cdr (assoc key context))))))))
                       ((magic-repl--molecule-p input)
                        (magic-repl--operation-form op (bind (magic-repl--input-slot input) (magic-repl--input-text input))
                                                    (arg "objects")))
                       (t
                        `(magic-library-call
                          ',op (list ,@(cl-loop for key in (magic-repl--slots input)
                                                collect `(cons ,key ,(bind key (cdr (assoc key context)))))))))))
                 (push (list var call) bindings)
                 (unless (magic-repl--molecule-p input)
                   (push var earlier)
                   (push (cons (magic-repl--input-step input) var) parents)))))
    `(defun ,(intern name) ,(nreverse args)
       (let* ,(reverse bindings) ,(caar bindings)))))

(defun magic-repl-draft-chain (name count &optional customize selected)
  "Open an editable function from COUNT recent prompts. Never evaluate it.
With a prefix, choose an argument, a literal or earlier Text for each Hole."
  (interactive (list (read-string "Draft function: " "my-investigation" 'no-history)
                     (read-number "How many recent prompt submissions? " 2)
                     current-prefix-arg))
  (let* ((form (magic-repl-chain-form name count (and customize #'magic-repl--choose-binding) selected))
         (print-length nil) (print-level nil) (print-quoted t)
         (buffer (generate-new-buffer (format "*Magic composition %s*" name))))
    (pop-to-buffer-same-window buffer)
    (emacs-lisp-mode)
    (setq-local buffer-auto-save-file-name nil
                header-line-format "  Draft · check inputs and effects before evaluating or saving")
    (insert ";;; -*- lexical-binding: t; -*-\n(require 'magic-library)\n(magic-library-load)\n\n"
            (pp-to-string form))
    (goto-char (point-min))
    buffer))


(defun magic-repl--shared-keys (map)
  (dolist (binding '(("C-c C-l" . magic-repl-sibling)
                     ("C-c a" . magic-repl-library)
                     ("C-c d" . magic-repl-extract-function)
                     ("C-c D" . magic-repl-draft-chain)
                     ("C-c E" . magic-repl-show-environment)
                     ("C-c n" . magic-values)
                     ("C-c j" . magic-investigation)
                     ("C-c k" . magic-repl-compose)
                     ("C-c p" . magic-repl-preview)
                     ("C-c i" . magic-repl-inputs)
                     ("C-c b" . magic-repl-set-input)
                     ("C-c o" . magic-repl-objects)
                     ("C-c v" . magic-repl-value)
                     ("C-c w" . magic-repl-worksheet)
                     ("C-c h" . magic-repl-history)
                     ("C-c H" . magic-repl-load-history)
                     ("C-c =" . magic-repl-compare)
                     ("C-c !" . magic-repl-review)
                     ("C-c ?" . magic-repl-help)))
    (define-key map (kbd (car binding)) (cdr binding)))
  map)

(defvar magic-repl-mode-map
  (magic-repl--shared-keys
   (define-keymap
     :parent text-mode-map
     "RET" #'magic-repl-submit "C-c C-c" #'magic-repl-submit
     "TAB" #'magic-repl-next-hole "<backtab>" #'magic-repl-previous-hole
     "C-<return>" #'magic-repl-run
     "C-c C-o" #'magic-repl-choose "C-c C-t" #'magic-repl-template
     "C-c M" #'magic-composition-edit "C-c B" #'magic-repl-resolve-binding
     "C-c I" #'magic-inputs-inspect "C-c q" #'magic-repl-return
     "C-c X" #'magic-execution-open
     "C-c y" #'magic-repl-copy-answer "C-c N" #'magic-repl-name-answer
     "C-c u" #'magic-repl-use-here "C-c ~" #'magic-repl-answer-diff
     "C-c 0" #'magic-repl-bind-empty "C-c P" #'magic-repl-previous-preparation
     "C-c e" #'magic-repl-edit-template
     "C-c C-e" #'magic-repl-edit-here "C-c C-s" #'magic-repl-code
     "C-c C-d" #'magic-repl-draft-dependencies "C-c >" #'magic-repl-use-result
     "C-c C-r" #'magic-repl-refresh
     "C-j" #'newline "M-RET" #'newline
     "C-c t" #'magic-repl-slot "C-c s" #'magic-repl-system "C-c f" #'magic-repl-free
     "M-p" (lambda () (interactive) (magic-repl-history-move 1))
     "M-n" (lambda () (interactive) (magic-repl-history-move -1)))))

(define-derived-mode magic-repl-mode text-mode "Magic Prompt"
  "Experiment with ordinary Text or one varying input to an operation."
  (setq-local buffer-offer-save nil buffer-auto-save-file-name nil
              left-margin-width 2 right-margin-width 1
              header-line-format '(:eval (magic-repl--header))
              bidi-paragraph-direction 'left-to-right)
  (add-hook 'after-change-functions #'magic-repl--update-badge nil t)
  (visual-line-mode 1))

(defvar magic-repl-lisp-mode-map
  (magic-repl--shared-keys
   (define-keymap
     :parent ielm-map
     "RET" #'magic-repl-lisp-return "C-j" #'magic-repl-lisp-send
     "M-RET" #'magic-repl-lisp-effect "C-c C-c" #'magic-repl-lisp-send)))

(define-derived-mode magic-repl-lisp-mode inferior-emacs-lisp-mode "Magic Lisp"
  "Native IELM with shared Magic inputs, observations and callable library."
  (setq-local header-line-format '(:eval (magic-repl--header))
              buffer-auto-save-file-name nil comint-input-ring-file-name nil
              print-circle t))


(defun magic-repl--prompt (s)
  (setq magic-repl--active s)
  (unless (buffer-live-p (magic-repl--session-prompt s))
    (let ((buffer (generate-new-buffer "*Magic Prompt*")))
      (setf (magic-repl--session-prompt s) buffer)
      (with-current-buffer buffer
        (magic-repl-mode)
        (setq magic-repl--session s)
        (magic-repl--draw s))))
  (pop-to-buffer-same-window (magic-repl--session-prompt s)))

(defun magic-repl--lisp (s)
  (magic-library-load)
  (setq magic-repl--active s)
  (unless (buffer-live-p (magic-repl--session-lisp s))
    (let ((buffer (generate-new-buffer "*Magic Lisp*"))
          (ielm-history-file-name nil)
          (ielm-prompt "Magic λ> ")
          (ielm-header
           (concat "Magic Lisp    Native IELM · ordinary Lisp runs with your Emacs privileges.\n"
                   "*objects*    *answer*    *result*    *calls*    *prepared*    *source*\n"
                   "C-c a insert library call    C-c o capture    M-p recall    C-c C-l prompt\n"
                   "*  **  *** are prior Lisp results. No automatic answer chaining.\n\n")))
      (setf (magic-repl--session-lisp s) buffer)
      (with-current-buffer buffer
        (magic-repl-lisp-mode)
        (setq magic-repl--session s))))
  (pop-to-buffer-same-window (magic-repl--session-lisp s)))

;;;###autoload
(defun magic-repl (&optional new)
  "Enter the prompt REPL, or create another independent pair with prefix NEW.
Use `magic-repl-here' to explicitly capture the active source."
  (interactive "P")
  (magic-repl--prompt (magic-repl--available new)))

;;;###autoload
(defun magic-repl-lisp (&optional new)
  "Enter the Lisp REPL sharing a session with `magic-repl'."
  (interactive "P")
  (magic-repl--lisp (magic-repl--available new)))

(defvar-local magic-repl--return-state nil)
(declare-function evil-visual-range "evil-states")
(declare-function evil-visual-direction "evil-states")
(declare-function evil-visual-select "evil-states")

(defun magic-repl-from-document (&optional objects inventory)
  "Capture the original selection, editing position and layout in a new session."
  (interactive)
  (let* ((visual (and (eq (bound-and-true-p evil-state) 'visual)
                      (fboundp 'evil-visual-range) (evil-visual-range)))
         (origin (list :source (current-buffer) :point (copy-marker (point)) :mark (mark t)
                       :active mark-active :tick (buffer-chars-modified-tick)
                       :windows (current-window-configuration) :frame (selected-frame)
                       :visual (when visual (list (+ 0 (nth 0 visual)) (+ 0 (nth 1 visual))
                                                  (nth 2 visual) (evil-visual-direction))))))
    (when (eq (nth 2 visual) 'block) (user-error "Select a contiguous passage"))
    (if (or objects visual)
        (let ((items (or objects (list (magic-objects--span 'region (nth 0 visual) (nth 1 visual))))))
          (magic-repl--switch (magic-repl--available t) 'magic-ask)
          (magic-repl-set-objects items)
          (when inventory
            (magic-repl-bind "text" (magic-repl--inventory-text inventory) nil inventory)))
      (magic-repl-here t))
    (setq magic-repl--return-state origin)
    (message "New prompt · ? for actions · magic-repl-return to restore the document")))

(defun magic-repl-return ()
  "Restore the document and layout captured for this session."
  (interactive)
  (let* ((s (magic-repl--session))
         (state (or (buffer-local-value 'magic-repl--return-state (magic-repl--session-prompt s))
                    (user-error "This session has no document return point")))
         (buffer (plist-get state :source)) (visual (plist-get state :visual))
         (frame (plist-get state :frame)))
    (unless (and (buffer-live-p buffer) (frame-live-p frame))
      (user-error "Original document or frame has closed"))
    (magic-repl--sync s)
    (select-frame frame)
    (set-window-configuration (plist-get state :windows))
    (unless (eq buffer (current-buffer)) (switch-to-buffer buffer))
    (goto-char (plist-get state :point))
    (if (not (= (plist-get state :tick) (buffer-chars-modified-tick)))
        (progn (deactivate-mark) (message "Document changed · returned to marker without selecting stale text"))
      (cond ((and visual (bound-and-true-p evil-local-mode)) (apply #'evil-visual-select visual))
            ((plist-get state :active) (push-mark (plist-get state :mark) nil t)))
      (setq deactivate-mark nil))))



;;;###autoload
(defun magic-repl-here (&optional new)
  "Capture the active region, marked Dired paths, Magit section or buffer.
With NEW create a separate session. No inference until explicit evaluation.
Folded Text is included. Narrow before capture to restrict buffer contents."
  (interactive "P")
  (let* ((kind (cond ((derived-mode-p 'dired-mode) 'dired)
                     ((derived-mode-p 'magit-section-mode) 'magit)
                     ((use-region-p) 'region)
                     (t 'buffer)))
         (objects (magic-repl--read-objects kind (current-buffer)))
         (s (magic-repl--available new)))
    (magic-repl--switch s (if (or (cdr objects) (eq kind 'dired)) 'magic-choose 'magic-ask))
    (when (eq (magic-repl--input-name (magic-repl--input)) 'magic-ask)
      (magic-repl-slot "question"))
    (magic-repl-set-objects objects)
    (message "Captured %s · C-c i to inspect before asking" (magic-object-label (car objects)))))

(defun magic-repl-help ()
  "Show working bindings and the differences between the loops."
  (interactive)
  (with-help-window "*Magic REPL keys*"
    (with-current-buffer standard-output
      (insert (propertize "Magic   Prompt and Lisp\n\n" 'face 'bold)
              "C-c C-l   Switch loops. The other draft stays in place.\n"
              "C-c a     Select from the library, or insert a Lisp form.\n"
              "C-c o     Capture buffers, region, definition, Org, Dired or Magit.\n"
              "C-c j     Inspect an inquiry or a Watch result.\n"
              "C-c k     Compose context, then resume this draft.\n"
              "C-c n     Reuse named values from either loop.\n"
              "C-c E     Show this pair, source, evaluation buffer, objects and named values.\n"
              "C-c D     Draft a chain from recent prompts. Prefix to choose inputs.\n"
              "C-c d     Draft a function from selected IELM forms or a Molecule question.\n"
              "C-c i     Read the current prompt inputs and captured object Text.\n"
              "C-c b     Bind Text from a file, object, answer or last Lisp result.\n"
              "C-c M     Design, save and reopen a personal Molecule. C-c C-d drafts Lisp.\n"
              "C-c 0     Bind empty Text explicitly. C-c B resolves an edited answer.\n"
              "C-c P     Inspect the previous preparation without submitting it.\n"
              "C-c p     Preview the current draft. Molecules preview only the first call.\n"
              "C-c =     Compare with the last preparation. C-u compares system Text.\n"
              "C-c h     Inspect session calls. C-c H reads a retained file. R imports.\n"
              "C-c v     Inspect the most recent response Text.\n"
              "C-c w     Move concrete components to an editable worksheet.\n"
              "C-c !     Toggle review of native calls in these loops.\n\n"
              (propertize "Prompt\n" 'face 'bold)
              "RET       Prepare locally or run live. On a transcript row, recall it.\n"
              "C-j       Literal newline. M-p / M-n recall full input snapshots.\n"
              "C-c t     Change the varying Hole. C-c f resumes a free prompt.\n"
              "C-c s     Set or clear the free prompt's system Text.\n\n"
              (propertize "Lisp\n" 'face 'bold)
              "RET evaluates ordinary Emacs Lisp. It can change files and run commands.\n"
              "Only native Magic calls participate in the dispatch review.\n"
              "The session exposes *objects*, *source*, *answer*, *result*, *prepared*\n"
              "and *calls* (newest first). IELM uses *, **, *** for earlier values.\n\n"
              "(mapcar #'magic-object-label *objects*)\n"
              "(magic-assess \"Which entries explain context projection?\" *objects*)\n"
              "(magic-rank * :minimum 0.3 :limit 2)\n"
              "(mapcar (lambda (row) (plist-get row :label)) *)\n"))))

(provide 'magic-repl)
;;; magic-repl.el ends here
