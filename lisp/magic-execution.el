;;; magic-execution.el --- Step through personal Molecules -*- lexical-binding:t -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

(require 'magic-composition)
(require 'magic-studio-present)
(require 'magic-studio-compare)

(cl-defstruct (magic-execution (:constructor magic-execution--new))
  name session input arguments rows running view label basis)
(defvar-local magic-execution--runs nil)
(defvar-local magic-execution--current nil)

(defun magic-execution--row (step)
  (list :step step :id (plist-get step :id) :state 'waiting :inputs nil :edits nil
        :prepared nil :attempts nil :sources nil :selection-keys nil :output nil :previous nil :break nil :reason nil :origin nil))

(defun magic-execution--keep (run)
  (with-current-buffer (magic-repl--session-prompt (magic-execution-session run))
    (push run magic-execution--runs))
  run)

(defun magic-execution-create (session input)
  "Freeze the selected personal definition and its resolved nested references."
  (let* ((entry (magic-repl--input-entry input))
         (magic-composition--parent-directory (and (plist-get entry :file)
                                                    (file-name-directory (plist-get entry :file))))
         (steps (or (magic-repl--personal input) (user-error "Choose a personal Molecule first")))
         (plan (magic-composition--flatten (magic-composition--check steps))))
    (magic-repl--ensure-input input)
    (magic-execution--keep
     (magic-execution--new :name (symbol-name (magic-repl--input-name input))
                           :session session :input (magic-repl--snapshot input)
                           :arguments (mapcar (lambda (p) (cons (car p) (substring-no-properties (cdr p))))
                                              (magic-repl--context input))
                           :rows (mapcar #'magic-execution--row plan)))))

(defun magic-execution-pending (run)
  "Return the first unfinished row, including a retained unsent request."
  (seq-find (lambda (row) (not (stringp (plist-get row :output)))) (magic-execution-rows run)))

(defun magic-execution--effective-step (row &optional design)
  "Use explicit local overrides in place of their original bindings."
  (let ((step (copy-sequence (plist-get row :step))))
    (setf (plist-get step :fields)
          (cl-loop for f in (plist-get step :fields)
                   for key = (plist-get f :hole)
                   for edited = (assoc key (plist-get row :edits))
                   collect
                   (cond ((and design (member key (plist-get row :selection-keys)))
                          (list :hole key :argument (or (plist-get f :argument)
                                                       (format "selection-%d-%s" (plist-get row :id) key))))
                         (edited (list :hole key :literal (cdr edited)))
                         (t (copy-sequence f)))))
    step))

(defun magic-execution--values (run row)
  "Resolve named inputs locally, including for previously completed steps."
  (magic-composition--arguments-for
   (magic-execution--effective-step row) (magic-execution-arguments run)
   (cl-loop for other in (magic-execution-rows run) when (stringp (plist-get other :output))
            collect (cons (plist-get other :id) (plist-get other :output)))))

(defun magic-execution--prepare (run row)
  (unless (plist-get row :prepared)
    (let ((step (plist-get row :step)) (values (magic-execution--values run row)))
      (setf (plist-get row :inputs) values
            (plist-get row :prepared)
            (magic-library-prepare (intern-soft (plist-get step :operation)) values))
      (when (eq (plist-get row :state) 'waiting) (setf (plist-get row :state) 'ready))))
  (plist-get row :prepared))

(defun magic-execution--invoke (run row)
  (let* ((item (magic-execution--prepare run row)) (tail magic-trace-capture)
         (started (current-time)) (cpu (current-cpu-time)) answer)
    (setf (plist-get row :state) 'running (plist-get row :reason) nil (plist-get row :origin) nil)
    (unwind-protect
        (progn
          (setq answer (magic-studio-invoke-prepared item))
          (unless (stringp answer) (user-error "Expected a Text result"))
          (setf (plist-get row :output) answer (plist-get row :state) 'done))
      (let* ((trace (and (not (eq tail magic-trace-capture)) (car magic-trace-capture)))
             (id (alist-get 'id trace))
             (phase (alist-get 'phase trace)))
        (push (list :id id :phase phase :wall (float-time (time-since started))
                    :cpu (float-time (time-subtract (current-cpu-time) cpu))
                    :item item :answer answer)
              (plist-get row :attempts))
        (unless (stringp answer)
          (setf (plist-get row :state)
                (if (eq (alist-get 'provider_entered trace) :false) 'unsent 'uncertain)
                (plist-get row :reason) (or phase "unknown outcome")))))))

(defun magic-execution--refresh (run)
  (when (buffer-live-p (magic-execution-view run))
    (with-current-buffer (magic-execution-view run) (magic-execution--render))))

(defun magic-execution-advance (run &optional single retry)
  "Continue RUN from its first unfinished row. SINGLE executes one Atom.
RETRY explicitly authorizes retrying a request with an uncertain outcome."
  (when (magic-execution-running run) (user-error "Execution already active"))
  (let* ((s (magic-execution-session run))
         (start (or (magic-execution-pending run) (user-error "Already complete"))))
    (unless magic-provider (user-error "No provider. Use v or a retained answer to work locally"))
    (when (and (eq (plist-get start :state) 'uncertain) (not retry))
      (user-error "Provider outcome uncertain. Inspect History before explicitly retrying"))
    (setf (magic-execution-running run) t)
    (unwind-protect
        (magic-repl--run
         s (lambda ()
             (let ((row start))
               (while (and row (or (eq row start)
                                   (not (or single (plist-get row :break)
                                            (eq (plist-get row :state) 'uncertain)))))
                 (magic-execution--invoke run row)
                 (setq row (magic-execution-pending run)))
               (if row (progn (magic-execution--prepare run row) nil)
                 (plist-get (car (last (magic-execution-rows run))) :output)))))
      (setf (magic-execution-running run) nil)
      (unless (magic-execution-pending run)
        (setf (magic-repl--session-result s) (plist-get (car (last (magic-execution-rows run))) :output)
              (magic-repl--session-result-set s) t))
      (magic-execution--refresh run))))

(defun magic-execution-run (s input)
  "Run a personal prompt and leave its interrupted state available."
  (let ((run (magic-execution-create s input)))
    (condition-case err (magic-execution-advance run)
      ((error quit)
       (when (and (not noninteractive) (buffer-live-p (magic-repl--session-prompt s)))
         (magic-execution-show run))
       (signal (car err) (cdr err))))))

(defun magic-execution--get ()
  (or magic-execution--current (user-error "Open an execution first")))

(defun magic-execution--selected ()
  (or (get-text-property (point) 'magic-execution-row)
      (magic-execution-pending (magic-execution--get))
      (car (last (magic-execution-rows (magic-execution--get))))))

(defun magic-execution--record (run attempt)
  (when-let* ((id (plist-get attempt :id)))
    (seq-find (lambda (record) (equal (plist-get record :id) id))
              (magic-repl--session-records (magic-execution-session run)))))

(defun magic-execution--reset (run row)
  "Invalidate ROW and only those later results that depend on it."
  (when (magic-execution-running run) (user-error "Execution already active"))
  (let ((changed (list (plist-get row :id))))
    (dolist (item (magic-execution-rows run))
      (when (or (eq row item)
                (seq-some (lambda (field)
                            (and (not (assoc (plist-get field :hole) (plist-get item :edits)))
                                 (memq (plist-get field :from) changed)))
                          (plist-get (plist-get item :step) :fields)))
        (push (plist-get item :id) changed)
        (when (plist-get item :output)
          (setf (plist-get item :previous) (plist-get item :output)))
        (unless (eq (plist-get item :state) 'uncertain) (setf (plist-get item :state) 'waiting))
        (setf (plist-get item :reason) nil (plist-get item :origin) nil
              (plist-get item :output) nil (plist-get item :prepared) nil (plist-get item :inputs) nil)))))

(defun magic-execution-change (run row key text)
  "Override one input KEY in RUN without changing the saved definition."
  (unless (and (stringp text) (member key (mapcar (lambda (f) (plist-get f :hole))
                                                  (plist-get (plist-get row :step) :fields))))
    (user-error "Unknown input"))
  (magic-execution--reset run row)
  (setf (plist-get row :selection-keys) (remove key (plist-get row :selection-keys))
        (plist-get row :sources) (assoc-delete-all key (plist-get row :sources))
        (alist-get key (plist-get row :edits) nil nil #'equal) (substring-no-properties text))
  (magic-execution--refresh run))

(defun magic-execution-supply (run row text &optional record)
  "Substitute TEXT at ROW, retaining previous attempts and their receipts."
  (unless (and (stringp text) (or (not record) (and (equal (plist-get record :status) "ok")
                                                  (equal text (plist-get record :text)))))
    (user-error "Expected Text or a successful recorded answer"))
  (when (and (not (plist-get row :output)) (not (eq row (magic-execution-pending run))))
    (user-error "Resolve earlier inputs first"))
  (magic-execution--reset run row)
  (setf (plist-get row :inputs) (magic-execution--values run row)
        (plist-get row :output) (substring-no-properties text)
        (plist-get row :state) (if record 'reused 'manual)
        (plist-get row :reason) (and record (plist-get record :id))
        (plist-get row :origin) (and record (plist-get record :id)))
  (unless (magic-execution-pending run)
    (setf (magic-repl--session-result (magic-execution-session run)) text
          (magic-repl--session-result-set (magic-execution-session run)) t))
  (magic-execution--refresh run))

(defun magic-execution-profile (run)
  "Account only for native attempts observed in this session.
Keep missing costs separate from zero and exclude reused or restored work."
  (let ((attempts 0) (sent 0) (priced 0) (cost 0.0) (wall 0.0) (cpu 0.0)
        (provider 0.0) (timed 0) (unknown 0))
    (dolist (row (magic-execution-rows run))
      (dolist (attempt (plist-get row :attempts))
        (cl-incf attempts)
        (cl-incf wall (plist-get attempt :wall))
        (cl-incf cpu (plist-get attempt :cpu))
        (let* ((r (magic-execution--record run attempt))
               (usd (magic-studio-history--get (plist-get r :usage) "cost_usd"))
               (ms (plist-get r :provider-ms)))
          (pcase (plist-get r :provider-entered)
            ('t (cl-incf sent)
                (when (numberp usd) (cl-incf priced) (cl-incf cost usd))
                (when (numberp ms) (cl-incf timed) (cl-incf provider ms)))
            (:false nil)
            (_ (cl-incf unknown))))))
    (list :attempts attempts :handoffs sent :unknown unknown :priced priced :cost-usd cost
          :wall-seconds wall :emacs-cpu-seconds cpu :timed timed :provider-ms provider)))

(defun magic-execution--accounting (run)
  (let* ((p (magic-execution-profile run))
         (sent (plist-get p :handoffs)) (priced (plist-get p :priced)) (timed (plist-get p :timed)))
    (insert (propertize
             (concat (format "  %d attempt%s   ·   %d handoff%s" (plist-get p :attempts)
                             (if (= (plist-get p :attempts) 1) "" "s") sent (if (= sent 1) "" "s"))
                     (when (> (plist-get p :unknown) 0) (format "   ·   %d unknown" (plist-get p :unknown)))
                     (when (> timed 0) (format "   ·   %.0f ms provider (%d/%d)" (plist-get p :provider-ms) timed sent))
                     (when (> priced 0) (format "   ·   $%.7f (%d/%d priced)" (plist-get p :cost-usd) priced sent))
                     "\n\n") 'face 'shadow))))



(defun magic-execution-title (run)
  (if (magic-execution-label run)
      (format "%s · %s" (magic-execution-name run) (magic-execution-label run))
    (magic-execution-name run)))

(defun magic-execution--checkpoint-rows (run)
  "Detached snapshots. Retain the evidence ID but do not copy any charges."
  (cl-loop for r in (magic-execution-rows run)
           for copy = (copy-tree r)
           for origin = (or (plist-get r :origin) (plist-get (car (plist-get r :attempts)) :id))
           do (setf (plist-get copy :origin) origin (plist-get copy :attempts) nil)
           collect copy))

(defun magic-execution-fork (run row &optional label)
  "Create an independent alternative before ROW. No provider call.
Keep unrelated completed results and the exact preparation of the fork point.
Reopen only real dependents of that result. The original remains available."
  (when (magic-execution-running run) (user-error "Wait for the current attempt"))
  (unless (memq row (magic-execution-rows run)) (user-error "Select a step from this run"))
  (let* ((session (magic-execution-session run))
         (runs (buffer-local-value 'magic-execution--runs (magic-repl--session-prompt session)))
         (rows (magic-execution--checkpoint-rows run))
         (target (nth (cl-position row (magic-execution-rows run) :test #'eq) rows))
         (branch (magic-execution--new
                  :session session :name (magic-execution-name run)
                  :label (or label (format "variant-%d" (length runs)))
                  :input (when (magic-execution-input run) (magic-repl--snapshot (magic-execution-input run)))
                  :arguments (copy-tree (magic-execution-arguments run))
                  :basis (list :name (magic-execution-title run) :id (plist-get row :id)
                               :rows (magic-execution--checkpoint-rows run)
                               :profile (magic-execution-profile run))
                  :rows rows)))
    (dolist (r rows)
      (when (stringp (plist-get r :output))
        (setf (plist-get r :reason) (format "From %s · %s" (magic-execution-title run) (plist-get r :state))
              (plist-get r :state) 'inherited)))
    (magic-execution--reset branch target)
    (when (plist-get row :prepared)
      (setf (plist-get target :prepared) (plist-get row :prepared)
            (plist-get target :inputs) (copy-tree (plist-get row :inputs)))
      (unless (eq (plist-get row :state) 'uncertain) (setf (plist-get target :state) 'ready)))
    (magic-execution--keep branch)))

(defun magic-execution-branch ()
  "Fork at point, preserving the original in the session's run list."
  (interactive)
  (magic-execution-show (magic-execution-fork (magic-execution--get) (magic-execution--selected))))

(defun magic-execution-differences (run &optional other)
  "Return input and output differences against OTHER or the frozen parent."
  (let ((baseline (if other (magic-execution-rows other) (plist-get (magic-execution-basis run) :rows)))
        (rows (magic-execution-rows run)) result)
    (unless (and baseline (= (length baseline) (length rows)))
      (user-error "Choose two executions of the same plan"))
    (cl-mapc
     (lambda (a b)
       (unless (and (equal (plist-get a :id) (plist-get b :id))
                    (equal (plist-get (plist-get a :step) :operation) (plist-get (plist-get b :step) :operation)))
         (user-error "The steps do not correspond"))
       (let ((old (plist-get a :inputs)) (new (plist-get b :inputs)))
         (dolist (key (delete-dups (mapcar #'car (append old new))))
           (unless (equal (cdr (assoc key old)) (cdr (assoc key new)))
             (push (list :id (plist-get b :id) :field key :before (cdr (assoc key old))
                         :after (cdr (assoc key new))) result))))
       (unless (equal (plist-get a :output) (plist-get b :output))
         (push (list :id (plist-get b :id) :field 'answer
                     :before (plist-get a :output) :after (plist-get b :output)) result)))
     baseline rows)
    (nreverse result)))

(defun magic-execution--read-run (s &optional exclude)
  (let* ((runs (buffer-local-value 'magic-execution--runs (magic-repl--session-prompt s)))
         (choices (cl-loop for run in runs for n from 1 unless (eq run exclude)
                           collect (cons (format "%02d  %s  ·  %s" n (magic-execution-title run)
                                                  (or (plist-get (magic-execution-pending run) :state) "complete")) run))))
    (unless choices (user-error "No alternative executions here"))
    (cdr (assoc (completing-read "Execution: " choices nil t) choices))))

(defun magic-execution-compare-branch (&optional choose)
  "Compare to the parent as it was at fork time. Prefix picks a different run."
  (interactive "P")
  (let* ((run (magic-execution--get))
         (other (cond ((magic-execution-p choose) choose)
                      ((or choose (not (magic-execution-basis run)))
                       (magic-execution--read-run (magic-execution-session run) run))))
         (left (if other (magic-execution-title other) (plist-get (magic-execution-basis run) :name)))
         (changes (magic-execution-differences run other))
         (options (cl-loop for d in changes
                           collect (cons (format "%02d  %s    %s → %s"
                                                 (plist-get d :id) (plist-get d :field)
                                                 (if (plist-get d :before) (format "%dc" (length (plist-get d :before))) "pending")
                                                 (if (plist-get d :after) (format "%dc" (length (plist-get d :after))) "pending")) d)))
         (picked (cond ((null options) (user-error "No input or answer differences"))
                       ((null (cdr options)) (cdar options))
                       (t (cdr (assoc (completing-read "Compare change: " options nil t) options))))))
    (magic-studio-compare-text (or (plist-get picked :before) "⟨pending⟩")
                               (or (plist-get picked :after) "⟨pending⟩")
                               left (magic-execution-title run))))

(defun magic-execution-design (run)
  "Return an independent design with explicit edits visible as fixed bindings.
Original arguments and answer links survive. Never bake in an observed answer."
  (let ((steps (mapcar (lambda (r) (magic-execution--effective-step r t)) (magic-execution-rows run))))
    (magic-composition--check (magic-composition--active steps))))

(defun magic-execution-promote ()
  "Open an unsaved design based on this branch. Review fixed edits before saving."
  (interactive)
  (let ((run (magic-execution--get)))
    (magic-composition--design (list :steps (magic-execution-design run)) (magic-execution-session run))
    (message "New design · text edits fixed · source selections remain arguments · no answer snapshots")))



(defvar-local magic-execution--expanded nil)
(defun magic-execution--render ()
  (let* ((run (magic-execution--get)) (pending (magic-execution-pending run))
         (rows (magic-execution-rows run)) (left (seq-count (lambda (r) (null (plist-get r :output))) rows))
         (inhibit-read-only t) focus)
    (when pending
      (condition-case err (magic-execution--prepare run pending)
        (error (setf (plist-get pending :reason) (error-message-string err)))))
    (erase-buffer)
    (insert "\n  " (propertize (magic-execution-title run) 'face 'magic-invocation-title)
            (propertize (format "    %s" (if pending (upcase (symbol-name (plist-get pending :state))) "COMPLETE"))
                        'face (if pending 'warning 'success))
            (format "    %d / %d complete   ·   %d remaining\n\n" (- (length rows) left) (length rows) left))
    (when-let* ((basis (magic-execution-basis run)))
      (insert (propertize (format "  Forked from %s at %02d    ·    %d inherited    ·    B compare    M design\n"
                                 (plist-get basis :name) (plist-get basis :id)
                                 (cl-count 'inherited rows :key (lambda (r) (plist-get r :state)))) 'face 'shadow)))
    (magic-execution--accounting run)
    (dolist (row rows)
      (let* ((pos (point)) (step (plist-get row :step)) (id (plist-get row :id))
             (active (eq row pending)) (expanded (memq id magic-execution--expanded))
             (value (plist-get row :output))
             (attempt (car (plist-get row :attempts))) (record (magic-execution--record run attempt)))
        (when active (setq focus pos))
        (insert (if active "  ▸ " "    ")
                (propertize (format "%02d  %s" id (string-join (append (plist-get step :path)
                                                                        (list (plist-get step :operation))) " / "))
                            'face 'bold)
                (propertize (format "   %s" (plist-get row :state)) 'face
                            (cond ((memq (plist-get row :state) '(manual reused)) 'font-lock-keyword-face)
                                  (value 'success) (active 'warning) (t 'shadow)))
                (if (plist-get row :break) "    ● break" "") "\n")
        (when (plist-get row :reason)
          (insert "        " (if (eq (plist-get row :state) 'unsent) "Stopped before handoff"
                                (format "%s" (plist-get row :reason))) "\n"))
        (when (or active expanded)
          (dolist (f (plist-get step :fields))
            (let* ((key (plist-get f :hole)) (from (plist-get f :from)) (at (point))
                   (v (cdr (assoc key (plist-get row :inputs)))))
              (insert "        " (propertize (format "⟨%s⟩" key) 'face 'magic-invocation-field)
                      (propertize (format "  %s   " (cond ((assoc key (plist-get row :edits)) "edited")
                                                           (from (format "← %02d" from))
                                                           ((plist-get f :argument)) (t "fixed"))) 'face 'shadow))
              (insert (if v (if expanded v
                              (truncate-string-to-width (magic-repl--short v)
                                                        (max 18 (- (window-width) (current-column) 3)) nil nil "…"))
                        "pending") "\n")
              (put-text-property at (point) 'magic-execution-key key))))
        (when value (insert "        " (if expanded value (magic-repl--short value)) "\n"))
        (when record
          (insert "        Last attempt   ")
          (magic-studio-present--accounting record))
        (when (> (length (plist-get row :attempts)) 1)
          (insert (format "        %d attempts · h for history\n" (length (plist-get row :attempts)))))
        (add-text-properties pos (point) (list 'magic-execution-row row))
        (insert "\n")))
    (insert (propertize
             (concat "  " (mapconcat (lambda (item)
                                       (let ((key (apply #'magic-studio-effective-key (cadr item) (cddr item))))
                                         (when key (concat key " " (car item)))))
                                     '(("continue" magic-execution-continue "c") ("step" magic-execution-step "s" "SPC m s")
                                       ("edit" magic-execution-edit "e") ("supply" magic-execution-manual "v")
                                       ("reuse" magic-execution-reuse "R") ("break" magic-execution-break "b")
                                       ("save" magic-execution-save "w") ("actions" magic-studio-actions "?"))
                                     "   ") "\n") 'face 'shadow))
    (goto-char (or focus (point-min)))
    (set-buffer-modified-p nil)))

(defun magic-execution-show (run)
  "Open RUN without contacting the provider."
  (let ((view (or (and (buffer-live-p (magic-execution-view run)) (magic-execution-view run))
                  (generate-new-buffer "*Magic execution*"))))
    (setf (magic-execution-view run) view)
    (pop-to-buffer-same-window view)
    (unless (derived-mode-p 'magic-studio-execution-mode) (magic-studio-execution-mode))
    (setq magic-execution--current run)
    (magic-execution--render)
    view))

(defun magic-execution-open (&optional fresh)
  "Inspect a selected or interrupted execution. Prefix starts a fresh plan."
  (interactive "P")
  (let* ((s (magic-repl--session)) (input (magic-repl--target-input))
         (record (and (get-text-property (point) 'magic-records) (magic-repl--target-record)))
         (runs (buffer-local-value 'magic-execution--runs (magic-repl--session-prompt s)))
         (run (unless fresh
                (seq-find (lambda (r)
                            (if record
                                (cl-some (lambda (row) (cl-find (plist-get record :id) (plist-get row :attempts)
                                                                 :key (lambda (a) (plist-get a :id)) :test #'equal))
                                         (magic-execution-rows r))
                              (equal (magic-execution-name r) (symbol-name (magic-repl--input-name input)))))
                          runs))))
    (when (and record (not fresh) (not run))
      (user-error "No execution plan linked to this submission. Inspect its History"))
    (when (and run (not record) (not (magic-repl--missing input))
               (cl-some (lambda (pair) (not (equal (cdr pair) (cdr (assoc (car pair) (magic-execution-arguments run))))))
                        (magic-repl--context input)))
      (setq run nil))
    (if (or run (magic-repl--personal input)) (magic-execution-show (or run (magic-execution-create s input)))
      (if (and runs (not (get-text-property (point) 'magic-input))) (magic-execution-jump)
        (user-error "Choose a personal Molecule. Use History for a single call")))))

(defun magic-execution-continue (&optional single)
  "Run from the next pending step. Keep completed results."
  (interactive)
  (let* ((run (magic-execution--get))
         (unknown (eq (plist-get (magic-execution-pending run) :state) 'uncertain)))
    (when (and unknown (not (yes-or-no-p "This request may have been charged. Submit again? ")))
      (user-error "Kept suspended"))
    (magic-execution-advance run single unknown)))

(defun magic-execution-step () (interactive) (magic-execution-continue t))
(defun magic-execution-retry ()
  "Reopen one step and invalidate its dependents without dispatch."
  (interactive)
  (let ((run (magic-execution--get)))
    (magic-execution--reset run (magic-execution--selected)) (magic-execution--render)))

(defun magic-execution-break ()
  (interactive)
  (let ((row (magic-execution--selected)) (pos (point)))
    (setf (plist-get row :break) (not (plist-get row :break)))
    (magic-execution--render) (goto-char (min pos (point-max)))))

(defun magic-execution-reuse ()
  "Choose an actual recorded answer as an explicit local substitute."
  (interactive)
  (let* ((run (magic-execution--get))
         (items (cl-loop for record in (magic-repl--session-records (magic-execution-session run))
                         when (and (equal (plist-get record :status) "ok") (stringp (plist-get record :text)))
                         collect (cons (magic-repl--record-label record) record))))
    (unless items (user-error "No recorded answers in this session"))
    (let ((record (cdr (assoc (completing-read "Use answer: " items nil t) items))))
      (magic-execution-supply run (magic-execution--selected) (plist-get record :text) record))))

(defun magic-execution-inspect ()
  (interactive)
  (let* ((row (magic-execution--selected))
         (item (or (plist-get row :prepared) (user-error "No preparation available"))))
    (magic-studio-inspect-prepared item)
    (setq-local magic-studio-prepared--item nil
                header-line-format "  Execution request · read only    q back")))

(defun magic-execution-history ()
  (interactive)
  (let* ((run (magic-execution--get)) (row (magic-execution--selected))
         (records (delq nil (mapcar (lambda (a) (magic-execution--record run a)) (plist-get row :attempts)))))
    (unless records (user-error "No provider attempts recorded for this step"))
    (magic-studio-history-show (reverse records) (1- (length records)))))

(defun magic-execution-compare ()
  (interactive)
  (let ((row (magic-execution--selected)))
    (unless (and (plist-get row :previous) (plist-get row :output))
      (user-error "This step needs two completed versions"))
    (magic-studio-compare-text (plist-get row :previous) (plist-get row :output) "Previous" "Current")))

(defun magic-execution-toggle ()
  (interactive)
  (let* ((row (magic-execution--selected)) (id (plist-get row :id)))
    (if (memq id magic-execution--expanded) (setq magic-execution--expanded (delq id magic-execution--expanded))
      (push id magic-execution--expanded))
    (magic-execution--render)
    (goto-char (or (text-property-any (point-min) (point-max) 'magic-execution-row row) 1))))

(defvar-local magic-execution--commit nil)
(defun magic-execution-edit (&optional supply)
  "Edit the selected input or enter a manual result in a multiline buffer."
  (interactive)
  (let* ((run (magic-execution--get)) (row (magic-execution--selected))
         (inputs (plist-get row :inputs))
         (key (unless supply
                (or (get-text-property (point) 'magic-execution-key)
                    (and (not (cdr inputs)) (caar inputs))
                    (completing-read "Edit input: " inputs nil t))))
         (start (if supply (plist-get row :output) (cdr (assoc key inputs))))
         (version (copy-tree row)))
    (unless (or supply (stringp start)) (user-error "Resolve earlier inputs first"))
    (pop-to-buffer-same-window (generate-new-buffer "*Magic execution edit*"))
    (text-mode)
    (setq-local buffer-auto-save-file-name nil
                header-line-format (format "  %s   C-c C-c apply   C-c C-k discard" (or key "Local substitute"))
                magic-execution--commit
                (lambda (text)
                  (unless (equal version row) (user-error "Step changed since editing started"))
                  (if supply (magic-execution-supply run row text)
                    (magic-execution-change run row key text))))
    (local-set-key (kbd "C-c C-k") #'kill-current-buffer)
    (local-set-key (kbd "C-c C-c") #'magic-execution-commit)
    (insert (or start "")) (goto-char 1) (set-buffer-modified-p nil)))

(defun magic-execution-commit ()
  (interactive)
  (funcall magic-execution--commit (buffer-substring-no-properties (point-min) (point-max)))
  (set-buffer-modified-p nil)
  (kill-current-buffer))

(defun magic-execution-manual () (interactive) (magic-execution-edit t))

(defun magic-execution--pairs (alist)
  (vconcat (cl-loop for (key . value) in alist collect (list :key key :value value))))

(defun magic-execution--bindings (items)
  (let (pairs)
    (dolist (item items)
      (let ((key (plist-get item :key)) (value (plist-get item :value)))
        (unless (and (stringp key) (stringp value) (not (assoc key pairs)))
          (user-error "Invalid checkpoint binding"))
        (push (cons key value) pairs)))
    (nreverse pairs)))

(defun magic-execution-save (name)
  "Save this investigation explicitly. Inputs and completed answers are private."
  (interactive (list (read-string "Save private inputs and answers under name: "
                                  (let ((run (magic-execution--get)))
                                    (string-join (delq nil (list (magic-execution-name run) (magic-execution-label run))) "-"))
                                  'no-history)))
  (let* ((run (magic-execution--get)) (rows (magic-execution-rows run))
         (magic-composition-directory (expand-file-name "investigations/" magic-composition-directory)))
    (when (magic-execution-running run) (user-error "Wait for the current attempt"))
    (magic-composition-write
     name (json-serialize
           (list :version 1 :name (magic-execution-name run) :branch (or (magic-execution-label run) :null)
                 :plan (magic-composition--portable (mapcar (lambda (r) (plist-get r :step)) rows))
                 :arguments (magic-execution--pairs (magic-execution-arguments run))
                 :progress
                 (vconcat
                  (cl-loop for r in rows collect
                           (list :id (plist-get r :id) :state (symbol-name (plist-get r :state))
                                 :edits (magic-execution--pairs (plist-get r :edits))
                                 :selections (vconcat (plist-get r :selection-keys))
                                 :ancestry (if (plist-member (plist-get r :step) :path)
                                             (vconcat (plist-get (plist-get r :step) :path)) :null)
                                 :break (or (plist-get r :break) :false)
                                 :output (or (plist-get r :output) :null)
                                 :origin (or (plist-get r :origin)
                                             (plist-get (car (plist-get r :attempts)) :id) :null)))))))
    (message "Saved private investigation %s" (magic-composition--path name))
    (magic-composition--path name)))

(defun magic-execution-restore (file)
  "Open an explicit local checkpoint without calling a provider.
Unfinished steps are prepared against the currently installed templates.
The new session has review enabled. Restored answers are labelled separately."
  (interactive (list (read-file-name "Open investigation: "
                                     (expand-file-name "investigations/" magic-composition-directory) nil t)))
  (let ((run (magic-execution--load-checkpoint file)))
    (setf (magic-execution-session run) (magic-repl--available t))
    (magic-repl--prompt (magic-execution-session run))
    (magic-execution-show (magic-execution--keep run))))

(defun magic-execution-compare-file (file)
  "Compare the open execution with FILE, preserving both. No inference."
  (interactive (list (read-file-name "Compare with saved investigation: "
                                     (expand-file-name "investigations/" magic-composition-directory) nil t)))
  (magic-execution-compare-branch (magic-execution--load-checkpoint file)))

(defun magic-execution--load-checkpoint (file)
  (when (file-remote-p file) (user-error "Use a local investigation file"))
  (let* ((doc (with-temp-buffer (insert-file-contents file)
                                (json-parse-buffer :object-type 'plist :array-type 'list)))
         (args (magic-execution--bindings (plist-get doc :arguments)))
         (plan (plist-get doc :plan)) (progress (plist-get doc :progress)) rows)
    (unless (and (equal (plist-get doc :version) 1) (stringp (plist-get doc :name))
                 (= (length plan) (length progress))
                 (not (seq-some (lambda (s) (plist-get s :reference)) plan)))
      (user-error "Expected a complete checkpoint plan"))
    (magic-composition--check plan)
    (dolist (arg (magic-composition--arguments plan))
      (unless (assoc arg args) (user-error "Missing external argument %s" arg)))
    (cl-loop for step in plan for saved in progress
             for row = (magic-execution--row step) for output = (plist-get saved :output)
             for edits = (magic-execution--bindings (plist-get saved :edits))
             do
             (unless (and (equal (plist-get row :id) (plist-get saved :id))
                          (or (stringp output) (eq output :null))
                          (cl-every (lambda (e) (seq-some (lambda (f) (equal (plist-get f :hole) (car e)))
                                                         (plist-get step :fields))) edits))
               (user-error "Invalid checkpoint progress"))
             (when (and (plist-member saved :ancestry) (not (eq (plist-get saved :ancestry) :null)))
               (let ((path (plist-get saved :ancestry)))
                 (unless (and (listp path) (cl-every #'stringp path))
                   (user-error "Invalid checkpoint ancestry"))
                 (setf (plist-get row :step) (append step (list :path path)))))
             (unless (cl-every (lambda (key) (assoc key edits)) (plist-get saved :selections))
               (user-error "Invalid checkpoint selection"))
             (setf (plist-get row :edits) edits
                   (plist-get row :selection-keys) (plist-get saved :selections)
                   (plist-get row :break) (eq (plist-get saved :break) t)
                   (plist-get row :origin) (when (stringp (plist-get saved :origin)) (plist-get saved :origin)))
             (cond ((stringp output)
                    (setf (plist-get row :output) output (plist-get row :state) 'restored
                          (plist-get row :reason) (format "Saved %s · %s" (plist-get saved :state)
                                                         (or (plist-get row :origin) "local"))))
                   ((equal "uncertain" (plist-get saved :state)) (setf (plist-get row :state) 'uncertain))
                   (t (setf (plist-get row :reason) "Reprepared from current templates")))
             (push row rows))
    (let ((run (magic-execution--new :name (plist-get doc :name) :arguments args
                                     :label (when (stringp (plist-get doc :branch)) (plist-get doc :branch))
                                     :rows (nreverse rows))))
      ;; Materialize bindings, never claim to possess historical wire requests.
      (dolist (row (magic-execution-rows run))
        (when (stringp (plist-get row :output))
          (setf (plist-get row :inputs) (magic-execution--values run row))))
      run)))

(defun magic-execution-jump ()
  "Select an execution retained in this session."
  (interactive)
  (let* ((s (if magic-execution--current (magic-execution-session magic-execution--current)
              (magic-repl--session)))
         (run (magic-execution--read-run s)))
    (magic-execution-show run)))



(defvar-keymap magic-studio-execution-mode-map
  "C" #'magic-execution-compare-file
  "i" #'magic-inputs-inspect "f" #'magic-execution-branch "B" #'magic-execution-compare-branch "M" #'magic-execution-promote
  "w" #'magic-execution-save "O" #'magic-execution-restore "l" #'magic-execution-jump
  "c" #'magic-execution-continue "s" #'magic-execution-step
  "r" #'magic-execution-retry "e" #'magic-execution-edit
  "v" #'magic-execution-manual "R" #'magic-execution-reuse
  "p" #'magic-execution-inspect "h" #'magic-execution-history
  "=" #'magic-execution-compare "b" #'magic-execution-break
  "RET" #'magic-execution-toggle "TAB" #'magic-execution-toggle
  "?" #'magic-studio-actions "q" #'quit-window)

(define-derived-mode magic-studio-execution-mode special-mode "Magic Execution"
  "Step through a personal Molecule. Quitting keeps progress in memory."
  (setq-local buffer-auto-save-file-name nil
              header-line-format "  Execution    f fork    B compare    M design    RET expand    p prompt    h history    r reopen")
  (visual-line-mode 1)
  (hl-line-mode 1))

(provide 'magic-execution)
;;; magic-execution.el ends here
