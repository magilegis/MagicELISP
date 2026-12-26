;;; magic-studio-pause.el --- Inspect synchronous Magic calls before dispatch -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

;; The caller opts into a dynamically scoped pre-dispatch review.  Only an explicit decision in the live review can continue it.

(require 'magic)
(require 'magic-studio-history)

(define-error 'magic-studio-pause-aborted "Magic stopped before provider dispatch" 'magic-dispatch-aborted)

(defvar magic-studio-pause-observers nil
  "Scoped observers of the matching bundle, before a local review.")

(defvar magic-studio-pause-events nil
  "Newest first vectors of stage, wall seconds, Emacs CPU seconds, completion.
Review includes user wait.  Native call duration includes that wait too.")

(defmacro magic-studio-pause--time (stage &rest body)
  (declare (indent 1))
  (let ((wall (gensym)) (cpu (gensym)) (done (gensym)))
    `(let ((,wall (current-time)) (,cpu (current-cpu-time)) ,done)
       (unwind-protect (prog1 (progn ,@body) (setq ,done t))
         (push (vector ,stage (float-time (time-since ,wall))
                       (float-time (time-subtract (current-cpu-time) ,cpu))
                       (or ,done :false))
               magic-studio-pause-events)))))

(defvar-local magic-studio-pause--decision nil)
(defvar-local magic-studio-pause--depth nil)
(defvar magic-studio-pause--live-buffer nil)

(defun magic-studio-pause--finish (action)
  (unless (and (eq (current-buffer) magic-studio-pause--live-buffer)
               (eq (recursion-depth) magic-studio-pause--depth)
               (null magic-studio-pause--decision))
    (user-error "No pending decision in this buffer"))
  (setq magic-studio-pause--decision action)
  (exit-recursive-edit))

(defun magic-studio-pause-continue ()
  "Continue this dispatch once.  Pause again at the next match."
  (interactive)
  (magic-studio-pause--finish 'once))

(defun magic-studio-pause-go ()
  "Continue this dispatch and stop pausing for the remainder of this run."
  (interactive)
  (magic-studio-pause--finish 'go))

(defun magic-studio-pause-abort ()
  "Signal a Magic error before this request reaches the provider."
  (interactive)
  (magic-studio-pause--finish 'abort))

(defun magic-studio-pause-quit ()
  "Propagate a quit to the enclosing computation after leaving the review."
  (interactive)
  (magic-studio-pause--finish 'quit))

(defun magic-studio-pause--closing ()
  (when (and (eq (current-buffer) magic-studio-pause--live-buffer)
             (eq (recursion-depth) magic-studio-pause--depth))
    (magic-studio-pause-abort)))

(defvar-keymap magic-studio-pause-mode-map
  "TAB" #'magic-studio-review-toggle "RET" #'magic-studio-review-toggle
  "n" #'magic-studio-review-move "p" (lambda () (interactive) (magic-studio-review-move t))
  "c" #'magic-studio-pause-continue "g" #'magic-studio-pause-go
  "Q" #'magic-studio-pause-quit
  "q" #'magic-studio-pause-abort "C-g" #'magic-studio-pause-abort
  "i" #'magic-studio-history-section
  "m" (lambda () (interactive) (magic-studio-history-section "Components"))
  "v" (lambda () (interactive) (magic-studio-history-section "Named Text values"))
  "t" (lambda () (interactive) (magic-studio-history-section "Variants"))
  "r" (lambda () (interactive) (magic-studio-history-section "Dispatch JSON")))

(define-derived-mode magic-studio-pause-mode special-mode "Magic Pause"
  "Inspect an unsent native Magic dispatch."
  (buffer-disable-undo)
  (setq-local truncate-lines nil)
  (setq-local bidi-paragraph-direction 'left-to-right)
  (setq-local header-line-format
              '(:eval (if (and (bound-and-true-p magic-doom-mode) (bound-and-true-p evil-local-mode))
                          "  UNSENT    c send once    C continue run    q abort call    Q quit program"
                        "  UNSENT    c send once    g continue run    q abort call    Q quit program")))
  (add-hook 'kill-buffer-hook #'magic-studio-pause--closing nil t))

(defvar-local magic-studio-review--folds nil)

(defun magic-studio-review--section ()
  (or (seq-find (lambda (item) (<= (cdr item) (point))) magic-studio-history--sections)
      (car (last magic-studio-history--sections))))

(defun magic-studio-review--visibility (ov open)
  (overlay-put ov 'invisible (not open))
  (overlay-put ov 'isearch-open-invisible #'magic-studio-review--reveal)
  (overlay-put (overlay-get ov 'indicator) 'before-string
               (propertize (if open " ▾  " " ▸  ") 'face 'shadow)))

(defun magic-studio-review--reveal (ov)
  (magic-studio-review--visibility ov t))

(defun magic-studio-review-toggle ()
  "Toggle this part of the unsent request, never dispatch it."
  (interactive)
  (let* ((item (magic-studio-review--section))
         (ov (cdr (assoc (car item) magic-studio-review--folds))))
    (unless ov (user-error "No section here"))
    (goto-char (cdr item))
    (magic-studio-review--visibility ov (overlay-get ov 'invisible))))

(defun magic-studio-review-move (&optional backward)
  "Move to the next section heading or go BACKWARD."
  (interactive)
  (let* ((items (if backward magic-studio-history--sections (reverse magic-studio-history--sections)))
         (next (seq-find (lambda (item) (if backward (< (cdr item) (point)) (> (cdr item) (point)))) items)))
    (goto-char (cdr (or next (car items))))))

(defun magic-studio-review--fold (decision)
  (let ((end (point-max)))
    (dolist (item magic-studio-history--sections)
      (goto-char (cdr item))
      (let* ((indicator (make-overlay (point) (line-end-position)))
             (start (line-beginning-position 2))
             (ov (make-overlay start end)))
        (overlay-put ov 'indicator indicator)
        (overlay-put indicator 'after-string
                     (propertize (format "   %d characters" (max 0 (- end start))) 'face 'shadow))
        (push (cons (car item) ov) magic-studio-review--folds)
        (magic-studio-review--visibility ov (and (equal (car item) "Components") (not decision)))
        (setq end (cdr item))))
    (goto-char 1)))


(defun magic-studio-pause--render (json &optional digest omitted)
  "Present the serialized dispatch JSON as inert data in the current buffer."
  (magic-studio-pause--time "inspect dispatch"
    (let* ((inhibit-read-only t)
           (bundle (json-parse-string json))
           (values (gethash "values" bundle))
           (variants (gethash "variants" bundle)))
      (remove-overlays)
      (erase-buffer)
      (setq magic-studio-history--sections nil magic-studio-review--folds nil)
      (insert (propertize (concat "  " (gethash "atom" bundle)) 'face '(:inherit font-lock-function-name-face :weight bold :height 1.25))
              (propertize (format "    %s    " (gethash "tier" bundle)) 'face 'shadow)
              (propertize (if digest "Preview" "Waiting for review") 'face (if digest 'success 'warning))
              "\n\n"
              (if digest "  Prepared locally. Sending uses a new call ID.\n"
                "  This request has not been sent. Review the inputs before continuing.\n")
              "  TAB fold    n/p section    i jump    ? actions\n")
      (when omitted
        (insert "  Local only   " (string-join (mapcar #'json-serialize omitted) ", ") "\n"))
      (when (equal (gethash "tier" bundle) "decision")
        (let ((questions (ignore-errors (json-parse-string (gethash "questions" values)))))
          (when (hash-table-p questions)
            (insert (format "\n  %d questions    " (hash-table-count questions))
                    (mapconcat #'identity (seq-take (sort (hash-table-keys values) #'string<) 8) "   ")
                    "\n  Inspect components for all questions and evidence.\n"))))
      (when (and (hash-table-p values) (not (equal (gethash "tier" bundle) "decision")))
        (insert "\n")
        (dolist (name (sort (hash-table-keys values) #'string<))
          (let ((text (gethash name values)))
            (insert (propertize (format "  ⟨%s⟩   " name) 'face 'font-lock-variable-name-face)
                    (truncate-string-to-width
                     (string-clean-whitespace (substring text 0 (min 280 (length text)))) 74 nil nil "…")
                    "\n"))))
      (magic-studio-history--heading "Dispatch details")
      (when digest (magic-studio-history--field "Frozen SHA-256" digest))
      (magic-studio-history--field "Call" (gethash "call_id" bundle))
      (magic-studio-history--field "Arm" (gethash "arm" bundle))
      (magic-studio-history--field "On unsupported" (gethash "on_unsupported" bundle))
      (insert "The provider may still choose a binding, variant or fallback.\n")
      (magic-studio-history--parts-view
       "Components" (magic-studio-history--parts (gethash "components" bundle) "text"))
      (magic-studio-history--heading "Named Text values")
      (if (and (hash-table-p values) (> (hash-table-count values) 0))
          (dolist (name (sort (hash-table-keys values) #'string<))
            (insert (propertize name 'face 'bold) "\n"
                    (magic-studio-history--format (gethash name values)) "\n"))
        (insert "No named values\n"))
      (magic-studio-history--heading "Variants")
      (if (and (vectorp variants) (> (length variants) 0))
          (cl-loop for variant across variants do
                   (magic-studio-history--field "Name" (gethash "name" variant))
                   (magic-studio-history--field "Arm" (gethash "arm" variant))
                   (magic-studio-history--field "Selector" (gethash "for" variant))
                   (insert (magic-studio-history--format (gethash "text" variant)) "\n\n"))
        (insert "No variants\n"))
      (magic-studio-history--heading "Dispatch JSON")
      (insert json "\n")
      (visual-line-mode 1)
      (magic-studio-review--fold
       (or (equal (gethash "tier" bundle) "decision")
           (cl-loop for part across (gethash "components" bundle)
                    thereis (> (length (gethash "text" part)) 1200)))))))

(defun magic-studio-pause--review (json)
  "Review JSON in a transient recursive edit.  Default to stopping."
  (when noninteractive
    (signal 'magic-studio-pause-aborted '("Interactive Emacs required for review")))
  (save-window-excursion
    (let ((magic-studio-pause--live-buffer (generate-new-buffer "*Magic Pause*")))
      (unwind-protect
          (progn
            (pop-to-buffer magic-studio-pause--live-buffer)
            (magic-studio-pause-mode)
            (magic-studio-pause--render json)
            (setq magic-studio-pause--depth (1+ (recursion-depth)))
            (condition-case nil
                (magic-studio-pause--time "review including user wait" (recursive-edit))
              (quit (signal 'magic-studio-pause-aborted '("Review interrupted"))))
            (when (buffer-live-p magic-studio-pause--live-buffer)
              (buffer-local-value 'magic-studio-pause--decision magic-studio-pause--live-buffer)))
        (when (buffer-live-p magic-studio-pause--live-buffer)
          (kill-buffer magic-studio-pause--live-buffer))))))

(defun magic-studio-pause--preflight (bundle)
  "Review BUNDLE without invoking a provider.  Return `once' or `go'."
  (magic-studio-pause--time "preflight inclusive"
    (save-match-data
      (let* ((json (magic-studio-pause--time "snapshot request" (magic--json-string bundle)))
             (decision (magic-studio-pause--review json)))
        (when (eq decision 'quit) (signal 'quit nil))
        (unless (memq decision '(once go))
          (signal 'magic-studio-pause-aborted '("No continuation approved")))
        (unless (magic-studio-pause--time "check request"
                  (equal json (magic--json-string bundle)))
          (signal 'magic-studio-pause-aborted '("Request changed during review")))
        decision))))

(defun magic-studio-pause-call (thunk &optional atom)
  "Run THUNK once, pausing before each matching native provider call.
ATOM is an exact Atom name string or nil for all.  Nonmatches run normally.
The provider must be bound on entry.  It remains responsible for routing,
fallback and retries.  No remote cancellation or rollback is attempted."
  (unless (or (null atom) (stringp atom)) (user-error "Expected an Atom name or nil"))
  (unless magic-provider (user-error "Bind a Magic provider before starting a paused run"))
  (let* ((owner (current-thread))
         (state 'pause)
         (previous magic-dispatch-review-function)
         (magic-dispatch-review-function
          (lambda (bundle)
            (let ((earlier (and previous (funcall previous bundle))))
              (if (and (eq state 'pause) (eq owner (current-thread))
                       magic-current-call-id (consp bundle)
                       (equal "magic.dispatch/1" (alist-get 'schema bundle))
                       (equal magic-current-call-id (alist-get 'call_id bundle))
                       (or (null atom) (equal atom (alist-get 'atom bundle))))
                  (lambda ()
                    (dolist (observer magic-studio-pause-observers) (funcall observer bundle))
                    (when earlier (funcall earlier))
                    (when (eq 'go (magic-studio-pause--preflight bundle))
                      (setq state 'go)))
                earlier)))))
    (unwind-protect (magic-studio-pause--time "program inclusive" (funcall thunk))
      (setq state nil))))

(defmacro magic-studio-pause (atom &rest body)
  "Run BODY once, pausing before ATOM, or all Atoms if ATOM is nil.
Bind `magic-provider' outside this form.  See `magic-studio-pause-call'."
  (declare (indent 1) (debug (form body)))
  `(magic-studio-pause-call (lambda () ,@body) ,atom))

;;;###autoload
(defun magic-studio-pause-command (command &optional atom)
  "Run COMMAND once, pausing at ATOM or all Atoms if omitted.
The real command runs immediately, including any ordinary side effects."
  (interactive
   (list (read-command "Run command with Magic pauses: ")
         (let ((name (read-string "Exact Atom name (empty for all): " nil 'no-history)))
           (unless (string-empty-p name) name))))
  (when (eq command 'magic-studio-pause-command) (user-error "Choose an application command"))
  (magic-studio-pause atom (command-execute command)))

(provide 'magic-studio-pause)
;;; magic-studio-pause.el ends here
