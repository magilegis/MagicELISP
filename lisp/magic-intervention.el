;;; magic-intervention.el --- Compare live measurements by substitution -*- lexical-binding:t -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

(require 'magic-control)
(require 'magic-semantic)
(require 'ring)

(magic-defatom magic-suspect-choice :tier "generation" :system "suspect_system" :template "suspect")

(defun magic-install-isolation (buffer variable value thunk)
  "Temporarily rebind an existing buffer-local VARIABLE to VALUE.
Run trusted THUNK synchronously in BUFFER. Dynamic binding restores
the old value on nonlocal exit. THUNK must not kill the local binding,
mutate shared values or dispatch asynchronous work."
  (unless (and (buffer-live-p buffer) (symbolp variable)
               (local-variable-p variable buffer) (functionp thunk))
    (user-error "Expected a live local binding and synchronous measurement"))
  (with-current-buffer buffer
    (cl-progv (list variable) (list value) (funcall thunk))))

(cl-defun magic-install-probe-advice (function thunk &key (capacity 16))
  "Trace FUNCTION during THUNK, removing this advice on every exit.
Return :value and a bounded :events ring. Retain argument and result
references locally. Never send these automatically. Only use in an
isolated Emacs because symbol advice affects all callers while active."
  (unless (and (symbolp function) (fboundp function) (not (special-form-p function))
               (not (macrop function)) (functionp thunk) (integerp capacity) (> capacity 0))
    (user-error "Expected a function symbol, thunk and positive ring capacity"))
  (let* ((events (make-ring capacity))
         (probe
          (lambda (original &rest args)
            (let ((wall (current-time)) (cpu (current-cpu-time)) value problem ok)
              (unwind-protect
                  (condition-case err
                      (prog1 (setq value (apply original args)) (setq ok t))
                    ((error quit) (setq problem err) (signal (car err) (cdr err))))
                (ring-insert events
                             (list :args args :value value :ok ok :error problem
                                   :wall (float-time (time-since wall))
                                   :cpu (float-time (time-subtract (current-cpu-time) cpu)))))))))
    (unwind-protect
        (progn (advice-add function :around probe)
               (list :value (funcall thunk) :events events))
      (advice-remove function probe))))

(defun magic-intervention--read (buffer variables)
  (unless (buffer-live-p buffer) (user-error "Observation buffer closed"))
  (with-current-buffer buffer
    (cons (buffer-chars-modified-tick)
          (mapcar (lambda (v) (list v (local-variable-p v) (symbol-value v))) variables))))

(defun magic-intervention--print (value)
  (let ((print-circle t) (print-length 12) (print-level 4))
    (prin1-to-string value)))

(cl-defun magic-select-intervention (goal candidates measurements &key preview record)
  "Choose one ID from CANDIDATES, an alist of IDs and descriptions.
MEASUREMENTS is Text. This operation never performs an intervention."
  (unless (and (stringp goal) (not (string-blank-p goal)) (stringp measurements)
               (consp candidates)
               (cl-every (lambda (p) (and (stringp (car p)) (stringp (cdr p)))) candidates))
    (user-error "Supply a goal, described IDs and observations"))
  (magic-semantic--read
   'magic-suspect-choice
   (list (cons "goal" goal) (cons "candidates" (magic-json candidates))
         (cons "measurements" measurements))
   preview record
   (lambda (rows)
     (if (zerop (length rows)) (list :status :abstained)
       (let ((body (aref rows 0)))
         (magic-research--fields body "id")
         (let ((id (magic-research--field body "id")))
           (unless (assoc id candidates) (user-error "Unknown or spent intervention ID"))
           (list :status :proposed :id id)))))
   :object))

(cl-defun magic-bisect-environment (goal reference target variables measure &key (limit 3) preview)
  "Search for a single substitution reproducing REFERENCE's observation.
VARIABLES explicitly allow both disclosure and temporary substitution.
MEASURE is a trusted, repeatable, synchronous zero-argument function
returning Text in the current buffer, with no lasting change. The
model sees only projected differences and measurements. A :matched
result is a witness for this probe, not proof of a unique cause.
PREVIEW runs the two local measurements and prepares the first request."
  (unless (and (consp variables) (cl-every #'symbolp variables)
               (length= variables (length (delete-dups (copy-sequence variables))))
               (functionp measure))
    (user-error "Supply distinct variable symbols and a measurement"))
  (let* ((left (magic-intervention--read reference variables))
         (right (magic-intervention--read target variables))
         (check (lambda ()
                  (unless (and (equal left (magic-intervention--read reference variables))
                               (equal right (magic-intervention--read target variables)))
                    (user-error "Environment or source changed"))))
         (readout (lambda (buffer)
                    (let ((value (with-current-buffer buffer (funcall measure))))
                      (unless (stringp value) (user-error "Expected a Text measurement"))
                      value)))
         (expected (funcall readout reference)) (actual (funcall readout target))
         (choices (cl-loop for (var _ ref) in (cdr left) for (_ local test) in (cdr right)
                           for i from 1 when (and local (not (equal ref test)))
                           collect (list (format "v%d" i) var ref test)))
         (propose
          (lambda (remaining trials)
            (magic-select-intervention
             goal (cl-loop for (id var ref test) in remaining collect
                           (cons id (format "%s: change %s to %s" var (magic-intervention--print test)
                                            (magic-intervention--print ref))))
             (magic-json `((reference . ,expected) (target . ,actual)
                           (interventions . ,(vconcat
                             (cl-loop for (id . result) in (reverse trials)
                                      for item = (assoc id choices) collect
                                      (list (cons "id" id)
                                            (cons "variable" (symbol-name (nth 1 item)))
                                            (cons "substitution" (magic-intervention--print (nth 2 item)))
                                            (cons "observed" result))))))) :preview preview))))
    (funcall check)
    (cond ((equal expected actual) (list :status :equal))
          ((null choices) (list :status :exhausted))
          (preview (funcall propose choices nil))
          (t
           (magic-converge
            nil
            (lambda (trials _delta)
              (let* ((remaining (seq-remove (lambda (c) (assoc (car c) trials)) choices))
                     (p (funcall propose remaining trials))
                     (id (plist-get p :id)) (item (assoc id remaining)))
                (funcall check)
                (if (null item) (list :state trials :status :abstained :proposal p)
                  (let ((result (magic-library--stage "test isolated variable"
                                  (magic-install-isolation target (nth 1 item) (nth 2 item)
                                    (lambda () (funcall readout target))))))
                    (funcall check)
                    (list :state (cons (cons id result) trials) :proposal p
                          :variable (nth 1 item) :delta result
                          :status (cond ((equal result expected) :matched)
                                        ((null (cdr remaining)) :exhausted)
                                        (t :continue)))))))
            :limit limit)))))

(magic-library-register
 'intervention
 '((magic-suspect-choice . "Propose one available intervention."))
 '((magic-select-intervention "Resolve one untried intervention ID."
                              "goal candidates measurements" ("suspect" "suspect_system") "goal" procedure)
   (magic-bisect-environment "Measure temporary substitutions until a match or bound."
                             "goal reference target variables measure" ("suspect" "suspect_system") "goal" acting-molecule)))

(provide 'magic-intervention)
;;; magic-intervention.el ends here
