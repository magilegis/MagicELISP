;;; magic-corrections.el --- Learn from a command's actual effects -*- lexical-binding:t -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Capture only the explicitly selected span. The programmer decides when a
;; version is worth keeping. A subsequent change is evidence, not a label.
;;; Code:
(require 'magic-macros)
(require 'magic-research)

(magic-defatom magic-edit-successor :tier "generation" :system "edit_successor_system"
  :template "edit_successor")

(defvar-local magic-corrections nil "Explicitly retained editing episodes, newest first.")
(defvar-local magic-correction--pending nil)
(defvar-local magic-edit-versions nil "Rules proposed in this buffer. Installation is separate.")
(defvar-local magic-last-successor nil "The most recent development result, including declined changes.")

(defun magic-abandon-correction ()
  "Stop observing a correction without retaining it or undoing the edit."
  (interactive)
  (dolist (m (plist-get magic-correction--pending :range)) (set-marker m nil))
  (setq magic-correction--pending nil))

(defun magic-observe-changes (object thunk &optional name implementation)
  "Observe one command's effect on OBJECT. Leave a pending editable result.
THUNK runs in the original buffer. It may return a proposal in :answer.
The user chooses when to call `magic-keep-correction'."
  (magic-object-check object)
  (with-current-buffer (magic-object-buffer object)
    (when magic-correction--pending (user-error "Keep or abandon the previous observation first"))
    (let ((a (copy-marker (magic-object-start object)))
          (b (copy-marker (magic-object-end object) t))
          (mode major-mode) (start (point)) (active (use-region-p))
          (wall (current-time)) (cpu (current-cpu-time)) (calls magic--call-count)
          (magic-trace-capture nil) (old magic-emacs-last) done)
      (unwind-protect
          (let* ((result (magic-edits--time 'observed-command (funcall thunk)))
                 (answer (if (eq old magic-emacs-last) result magic-emacs-last)))
            (with-current-buffer (magic-object-buffer object)
              (unless (and (eq (marker-buffer a) (current-buffer))
                           (eq (marker-buffer b) (current-buffer)) (<= (point-min) a b (point-max)))
                (user-error "The observed span is no longer accessible"))
              (setq magic-correction--pending
                    (list :before (magic-object-text object) :object object
                          :proposal (when (and (consp answer) (keywordp (car answer))) (plist-get answer :answer))
                          :immediate (buffer-substring-no-properties a b)
                          :range (list a b) :command name :implementation implementation
                          :mode mode :point-before start :had-region active :point-after (point)
                          :trace (reverse magic-trace-capture) :calls (- magic--call-count calls)
                          :wall (float-time (time-since wall))
                          :cpu (float-time (time-subtract (current-cpu-time) cpu))))
              (setq done t)
              result))
        (unless done (set-marker a nil) (set-marker b nil))))))

;;;###autoload
(defun magic-observe-command (command)
  "Run COMMAND with the current region and wait for an explicit correction."
  (interactive (list (read-command "Observe this command: ")))
  (when (memq command '(magic-observe-command magic-keep-correction)) (user-error "Select an editing command"))
  (magic-observe-changes (magic-objects-region) (lambda () (magic-macro-call command))
                         command magic-edit-rule)
  (message "Edit the result in place, then M-x magic-keep-correction"))

;;;###autoload
(defun magic-keep-correction (&optional note)
  "Record what actually stayed in the observed span. NOTE gives the reason."
  (interactive (list (read-string "Reason or qualification (optional): " nil 'no-history)))
  (unless magic-correction--pending (user-error "No pending command in this buffer"))
  (pcase-let ((`(,a ,b) (plist-get magic-correction--pending :range)))
    (unless (and (eq (marker-buffer a) (current-buffer)) (<= (point-min) a b (point-max)))
      (user-error "Restore the original restriction first"))
    (let* ((final (buffer-substring-no-properties a b))
           (episode (append (map-delete (copy-sequence magic-correction--pending) :range)
                            (list :retained final :note (or note "") :end-point (point)))))
      (push episode magic-corrections)
      (magic-abandon-correction)
      (message "Retained %d local observations" (length magic-corrections))
      episode)))

(defconst magic-correction-labels
  '(("correction" . "Fixes a substantive mistake in what the command did.")
    ("style" . "Prefers a different formulation or presentation.")
    ("omission" . "Restores something that should have survived.")
    ("addition" . "Introduces genuinely new information.")
    ("scope" . "The task or intent changed after execution.")
    ("unrelated" . "A separate edit unrelated to the command.")
    ("accepted" . "The immediate result was kept as produced.")
    ("unclear" . "Insufficient evidence to infer the relationship.")))

(defun magic-correction-text (episode)
  "Project a retained episode. Never include receipts or marker objects."
  (magic-json `((command . ,(format "%s" (plist-get episode :command)))
                (mode . ,(symbol-name (plist-get episode :mode)))
                (original . ,(plist-get episode :before))
                (proposal . ,(plist-get episode :proposal))
                (immediate . ,(plist-get episode :immediate))
                (retained . ,(plist-get episode :retained))
                (note . ,(plist-get episode :note)))))

(cl-defun magic-identify-corrections (purpose episodes &key preview)
  "Classify observed changes in one native Decision. Preserve all alternatives."
  (magic-classify (concat "Classify the relationship between the immediate and retained edit. "
                          "A difference alone need not indicate a mistake. Purpose: " purpose)
                  episodes magic-correction-labels :text #'magic-correction-text :preview preview))

(defun magic-correction--rule (rule)
  (magic-json `((apply . ,(plist-get rule :apply)) (change . ,(plist-get rule :change))
                (preserve . ,(plist-get rule :preserve)))))

(cl-defun magic-reconsider-edit (purpose rule assessment &key select preview)
  "Generate a candidate successor from retained classification ASSESSMENT.
Override the selection by passing a unary row predicate as SELECT."
  (let* ((picked (or select (lambda (r) (member (plist-get r :winner) '("correction" "omission" "style")))))
         (rows (seq-filter picked (plist-get assessment :rows))))
    (if (null rows) (list :status :no-match :assessment assessment)
      (let ((inputs (list (cons "purpose" purpose)
                          (cons "current" (magic-correction--rule rule))
                          (cons "observations"
                                (magic-json (vconcat (mapcar (lambda (r)
                                                             `((relationship . ,(plist-get r :winner))
                                                               (observation . ,(plist-get r :text)))) rows)))))))
        (if preview (magic-library-prepare 'magic-edit-successor inputs)
          (let* ((text (magic-library-call 'magic-edit-successor inputs))
                 (out (magic-decision--parse text)))
            (append (list :assessment assessment :original rule :raw text :selected rows)
                    (if (eq out :null) (list :status :abstained)
                      (list :status :ok :apply (magic-discovery--text out "apply")
                            :change (magic-discovery--text out "change")
                            :preserve (magic-discovery--text out "preserve")
                            :reason (magic-discovery--text out "reason"))))))))))

(cl-defun magic-improve-edit (purpose episodes &key rule preview)
  "Interpret corrections and propose a new procedure. Never install it."
  (let* ((prior (or rule (plist-get (car episodes) :implementation) magic-edit-rule))
         (assessment (magic-identify-corrections purpose episodes :preview preview)))
    (if preview assessment (magic-reconsider-edit purpose prior assessment))))

;;;###autoload
(defun magic-revise-command (purpose)
  "Propose a new editing rule from corrections in the current buffer."
  (interactive (list (read-string "Original intention: " nil 'no-history)))
  (let* ((source (current-buffer)) (episodes (reverse magic-corrections)) (old magic-edit-rule)
         (_ (unless episodes (user-error "Observe a command and keep its correction first")))
         (result (magic-emacs--run 'revision (lambda () (magic-improve-edit purpose episodes :rule old)))))
    (with-current-buffer source
      (setq magic-last-successor result)
      (unless (eq :ok (plist-get result :status)) (user-error "No supported revision. See magic-last-successor"))
      (push result magic-edit-versions))
    (magic-edit-rule-draft result)))

(defun magic-compare-effects (procedures examples)
  "Compare named unary procedures on the same captured demonstrations.
Each receives original Text and returns Text. The caller chooses whether
to supply a purely local command or an operation that needs inference."
  (cl-loop for (name . op) in procedures
           collect
           (cons name
                 (cl-loop for item in examples
                          for input = (magic-object-text (plist-get item :before))
                          for expected = (magic-object-text (plist-get item :after))
                          for wall = (current-time) for cpu = (current-cpu-time) for calls = magic--call-count
                          for actual = (magic-edits--time 'compare-effect (funcall op input))
                          collect (list :input input :expected expected :actual actual :exact (equal actual expected)
                                        :calls (- magic--call-count calls)
                                        :wall (float-time (time-since wall))
                                        :cpu (float-time (time-subtract (current-cpu-time) cpu)))))))

;;;###autoload
(defun magic-synthesize-edit (purpose)
  "Draft a pure function from observed edits. Leave generated Lisp unevaluated."
  (interactive (list (read-string "Intended transformation: " nil 'no-history)))
  (let* ((input (magic-edit--render (reverse magic-edit-examples)))
         (source (magic-emacs--run
                  'synthesis
                  (lambda ()
                    (magic-program purpose
                                   "One pure Emacs Lisp lambda of one string argument named text. Return a string, preserve unmatched input exactly. No side effects, reading code, external operations or buffer access. Output only the expression."
                                   input)))))
    (pop-to-buffer (generate-new-buffer "*Magic candidate*"))
    (emacs-lisp-mode)
    (insert ";;; Candidate for inspection. This buffer has not been evaluated.\n\n" source)
    (goto-char 1)))

(magic-library-register
 'learning
 '((magic-edit-successor . "Propose an editable successor using observed corrections and a prior rule."))
 nil)

(provide 'magic-corrections)
;;; magic-corrections.el ends here
