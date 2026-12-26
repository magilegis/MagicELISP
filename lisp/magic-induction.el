;;; magic-induction.el --- Challenge agreement and learn measured exceptions -*- lexical-binding:t -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

(require 'magic-algebra)

(magic-defatom magic-feature-proposals :tier "generation"
  :system "feature_candidates_system" :template "feature_candidates")

(defun magic-find-unrepresented-case (examples candidates project)
  "Return the first candidate whose PROJECT value is new to EXAMPLES.
PROJECT is a local function. :unknown is missing, never a novel value."
  (let ((seen (make-hash-table :test #'equal)))
    (dolist (item (append examples nil)) (puthash (funcall project item) t seen))
    (cl-loop for obj in (append candidates nil) for key = (funcall project obj)
             unless (or (eq key :unknown) (gethash key seen))
             return (list :object obj :profile key))))

(cl-defun magic-challenge-consensus (methods objects witness &key (key #'identity))
  "Compare named METHODS on OBJECTS and challenge unanimous decisions.
Only METHODS see the KEY projection. WITNESS gets the original object and
unanimous prediction. It returns an independent label, or nil to abstain.
Never turn an abstention into agreement. Preserve the observed votes."
  (unless (and (cdr methods) (cl-every (lambda (m) (functionp (cdr m))) methods)
               (functionp witness) (functionp key))
    (user-error "Supply at least two named functions and an independent check"))
  (let (rows challenges)
    (dolist (obj (append objects nil))
      (let* ((input (funcall key obj))
             (votes (cl-loop for (name . fn) in methods collect (cons name (funcall fn input))))
             (labels (delete-dups (mapcar #'cdr votes)))
             (answer (and (length= labels 1) (car labels)))
             (other (and answer (funcall witness obj answer)))
             (state (cond ((memq nil labels) :incomplete) ((not answer) :split)
                          ((null other) :unchecked) ((equal answer other) :confirmed)
                          (t :challenged)))
             (row (list :object obj :votes votes :prediction answer :witness other :status state)))
        (push row rows)
        (when (eq state :challenged) (push row challenges))))
    (list :rows (nreverse rows) :challenges (nreverse challenges))))

(defun magic-induction--facts (reader obj)
  (let ((values (magic-library--stage "read observed feature" (funcall reader obj))))
    (cond ((eq values :unknown) :unknown)
          ((and (proper-list-p values)
                (cl-every (lambda (v) (and (stringp v) (not (string-blank-p v)))) values))
           (delete-dups (copy-sequence values)))
          (t (user-error "A reader must return a list of strings or :unknown")))))

(defun magic-review-predictions (procedure examples)
  "Freeze PROCEDURE's predictions on distinct (OBJECT . LABEL) pairs."
  (unless (length= examples (length (delete-dups (mapcar #'car examples))))
    (user-error "Review each object once"))
  (unless (and (functionp procedure) examples) (user-error "Supply a function and reviewed examples"))
  (cl-loop for (obj . label) in examples for i from 1
           for prediction = (magic-library--stage "baseline prediction" (funcall procedure obj))
           unless (and (stringp label) (not (string-blank-p label))
                       (stringp prediction) (not (string-blank-p prediction)))
           do (user-error "Use explicit nonempty Text labels for predictions and reviews")
           collect (list :id (format "c%d" i) :object obj :predicted prediction :reviewed label
                         :procedure procedure)))

(defun magic-observe-features (rows readers)
  "Measure each named reader once per row. Return reusable observations.
READERS is an alist of descriptions and trusted, pure functions. The
result of each function is a list of distinct strings or :unknown.
An empty list means the measurement succeeded and found no values."
  (unless (and rows (length= rows (length (delete-dups (mapcar (lambda (r) (plist-get r :id)) rows)))))
    (user-error "Supply a panel with unique case IDs"))
  (unless (and readers (= (length readers) (length (delete-dups (mapcar #'car readers))))
               (cl-every (lambda (p) (and (stringp (car p)) (not (string-blank-p (car p)))
                                         (functionp (cdr p)))) readers))
    (user-error "Use uniquely named local readers"))
  (let ((count 0) features measurements)
    (pcase-dolist (`(,name . ,reader) readers)
      (let ((occurrences (make-hash-table :test #'equal)) values missing)
        (dolist (row rows)
          (let* ((id (plist-get row :id))
                 (facts (magic-induction--facts reader (plist-get row :object))))
            (push (list :case id :reader name :values facts) measurements)
            (if (eq facts :unknown) (push id missing)
              (dolist (value facts)
                (unless (gethash value occurrences) (push value values))
                (push id (gethash value occurrences))))))
        (dolist (value (nreverse values))
          (let ((ids (nreverse (gethash value occurrences))))
            (when (and (< (+ (length missing) (length ids)) (length rows))
                       (seq-some (lambda (row)
                                   (and (member (plist-get row :id) ids)
                                        (not (equal (plist-get row :predicted) (plist-get row :reviewed)))))
                                 rows))
              (push (list :id (format "f%d" (cl-incf count)) :name name :reader reader :panel rows
                          :value value :present ids :unknown (reverse missing)) features))))))
    (list :rows rows :features (nreverse features) :measurements (nreverse measurements))))

(defun magic-induction--packet (purpose observations)
  (list
   (cons "purpose" purpose)
   (cons "cases"
         (magic-json (cl-loop for r in (plist-get observations :rows)
                              collect (cons (plist-get r :id)
                                            `((predicted . ,(plist-get r :predicted))
                                              (reviewed . ,(plist-get r :reviewed)))))))
   (cons "features"
         (magic-json (cl-loop for f in (plist-get observations :features)
                              collect (cons (plist-get f :id)
                                            `((reader . ,(plist-get f :name))
                                              (value . ,(plist-get f :value))
                                              (present . ,(vconcat (plist-get f :present)))
                                              (unknown . ,(vconcat (plist-get f :unknown))))))))))

(defun magic-induction--match (item rows features)
  (magic-research--fields item "feature" "from" "to" "witness" "reason")
  (let* ((get-id (lambda (r) (plist-get r :id)))
         (feature (cl-find (magic-research--field item "feature") features :key get-id :test #'equal))
         (case (cl-find (magic-research--field item "witness") rows :key get-id :test #'equal))
         (from (magic-research--field item "from")) (to (magic-research--field item "to")))
    (unless (and feature case (member (plist-get case :id) (plist-get feature :present))
                 (equal from (plist-get case :predicted)) (equal to (plist-get case :reviewed))
                 (not (equal from to)))
      (user-error "The proposed exception does not correct its cited case"))
    (list :feature feature :from from :to to :witness case :reason (magic-research--field item "reason"))))

(cl-defun magic-discover-feature (purpose observations &key preview record)
  "Propose measured distinctions. Accept only real feature and witness IDs.
OBSERVATIONS comes from `magic-observe-features'. No reader runs here."
  (let ((rows (plist-get observations :rows)) (features (plist-get observations :features)))
    (if (null features) (list :status :no-contrast :observations observations)
      (magic-semantic--read
       'magic-feature-proposals (magic-induction--packet purpose observations) preview record
       (lambda (answer)
         (when (> (length answer) 5) (user-error "Too many proposals"))
         (let (accepted rejected)
           (cl-loop for item across answer do
                    (condition-case err
                        (push (magic-induction--match item rows features) accepted)
                      (user-error (push (list :item item :problem (error-message-string err)) rejected))))
           (list :status (cond ((and accepted rejected) :partial) (accepted :ok)
                               (rejected :invalid) (t :abstained))
                 :observations observations :proposals (nreverse accepted) :rejected (nreverse rejected))))))))

(defun magic-infer-exception (proposal rows)
  "Challenge PROPOSAL on all measured ROWS. Return a callable guard.
Keep counterexamples, corrections, independent support and unknowns."
  (let* ((feature (plist-get proposal :feature))
         (reader (plist-get feature :reader)) (value (plist-get feature :value))
         (from (plist-get proposal :from)) (to (plist-get proposal :to))
         fixes losses support unknown)
    (unless (and (eq (plist-get feature :panel) rows) (functionp reader)
                 (stringp value) (stringp from) (stringp to)
                 (not (equal from to)))
      (user-error "Expected a measured proposal"))
    (dolist (row rows)
      (let ((id (plist-get row :id)) (old (plist-get row :predicted)) (label (plist-get row :reviewed)))
        (cond ((member id (plist-get feature :unknown)) (push row unknown))
              ((member id (plist-get feature :present))
               (cond ((and (equal old from) (equal label to)) (push row fixes))
                     ((equal old from) (push row losses))
                     ((and (equal old label) (equal label to)) (push row support)))))))
    (append proposal
            (list :fixes (nreverse fixes) :losses (nreverse losses)
                  :support (nreverse support) :unknown (nreverse unknown)
                  :predicate (lambda (obj)
                               (let ((facts (magic-induction--facts reader obj)))
                                 (if (eq facts :unknown) :unknown (and (member value facts) t))))))))

(defun magic-refine-predicate (procedure exceptions)
  "Return a unary function. First applicable exception wins.
The caller supplies the order. Missing observations leave the baseline
intact unless another guard applies. This function never calls a model."
  (lambda (obj)
    (let ((base (funcall procedure obj)))
      (or (cl-loop for rule in exceptions
                   when (and (equal base (plist-get rule :from))
                             (eq t (funcall (plist-get rule :predicate) obj)))
                   return (plist-get rule :to))
          base))))

(cl-defun magic-learn-exceptions (procedure discovery &key (minimum-support 1) (limit 3))
  "Retain non-regressing exceptions that also have independent support.
Prefer coverage then support, keeping proposal order on ties. Reconsider
the same measurements locally by changing MINIMUM-SUPPORT or LIMIT."
  (unless (and (natnump minimum-support) (natnump limit)) (user-error "Use nonnegative bounds"))
  (let* ((rows (plist-get (plist-get discovery :observations) :rows))
         (tested (mapcar (lambda (p) (magic-infer-exception p rows)) (plist-get discovery :proposals)))
         (ranked (cl-stable-sort
                  (seq-filter (lambda (p) (and (plist-get p :fixes) (not (plist-get p :losses))
                                               (>= (length (plist-get p :support)) minimum-support))) tested)
                  (lambda (a b)
                    (let ((n (length (plist-get a :fixes))) (m (length (plist-get b :fixes))))
                      (if (= n m) (> (length (plist-get a :support)) (length (plist-get b :support)))
                        (> n m))))))
         fixed selected)
    (unless (and rows (cl-every (lambda (r) (eq procedure (plist-get r :procedure))) rows))
      (user-error "The reviewed predictions belong to another procedure"))
    (dolist (rule ranked)
      (when (and (< (length selected) limit)
                 (seq-some (lambda (row) (not (memq row fixed))) (plist-get rule :fixes)))
        (push rule selected)
        (setq fixed (cl-union fixed (plist-get rule :fixes) :test #'eq))))
    (setq selected (nreverse selected))
    (list :status (if selected :candidate :unchanged) :baseline procedure :tested tested
          :exceptions selected :discovery discovery
          :function (if selected (magic-refine-predicate procedure selected) procedure))))

(cl-defun magic-discover-observation (purpose procedure examples readers &key preview record)
  "Observe reviewed (OBJECT . LABEL) examples and propose an executable change.
Only measured values and anonymous case IDs reach the Atom. Preview
acquires local observations. The resulting program is never installed."
  (let ((rows (magic-review-predictions procedure examples)))
    (if (cl-every (lambda (r) (equal (plist-get r :predicted) (plist-get r :reviewed))) rows)
        (list :status :no-failures :rows rows :function procedure)
      (let* ((observations (magic-observe-features rows readers))
             (discovery (magic-discover-feature purpose observations :preview preview :record record)))
        (if preview discovery (magic-learn-exceptions procedure discovery))))))

(defun magic-induction--basis-text (basis)
  ;; A regular magic-propose-observables call may have used free Text.
  (let* ((body (plist-get basis :text))
         (decoded (condition-case nil (json-parse-string body) (json-error nil))))
    (if (and (hash-table-p decoded)
             (cl-every (lambda (k) (stringp (gethash k decoded))) '("source" "predicted" "reviewed")))
        decoded body)))

(defun magic-induction--reader-input (entry suggestions)
  (magic-json
   (list (cons "available" (car entry))
         (cons "proposals"
               (vconcat
                (cl-loop for item in suggestions when (eq (plist-get item :operation) entry)
                         collect (list (cons "possible_observation" (plist-get item :text))
                                       (cons "rationale" (plist-get item :reason))
                                       (cons "reviewed_disagreements"
                                             (vconcat (mapcar #'magic-induction--basis-text
                                                              (plist-get item :basis)))))))))))

(cl-defun magic-select-readers (purpose readers observations &key preview record)
  "Judge which of READERS could implement suggested OBSERVATIONS.
Each observation must retain its proposed :operation and :basis.
This step judges capabilities and does not invoke them."
  (let ((group
         (magic-classification-group
          (concat "Which readers could explain these reviewed errors? " purpose
                  "\nOnly the available description is a capability. Each reader returns distinct values, not counts, order or context. Proposed observations are hypotheses, not actual measurements.")
          readers '(("inspect" . "This reader provides a material, independently useful distinction.")
                    ("skip" . "The needed observation is beyond its contract or irrelevant.")
                    ("unclear" . "Insufficient information to determine its value."))
          :describe #'car :text (lambda (entry) (magic-induction--reader-input entry observations)))))
    (cond (preview (magic-group-prepare group))
          (record (magic-group-answer group record))
          (t (magic-group-run group)))))

(cl-defun magic-selected-readers (selection &key (minimum .7) (limit 3))
  "Select trusted readers from retained judgments without running them."
  (magic-library--policy minimum limit)
  (let* ((score (lambda (r) (cdr (assoc "inspect" (plist-get r :distribution)))))
         (qualified (seq-filter (lambda (r) (and (equal (plist-get r :winner) "inspect")
                                                 (>= (funcall score r) minimum)))
                                (plist-get selection :rows)))
         (ordered (cl-stable-sort qualified #'> :key score)))
    (mapcar (lambda (r) (plist-get r :object)) (if limit (seq-take ordered limit) ordered))))

(defun magic-induction--failure (row describe text)
  (let ((projected (magic-library--row (plist-get row :id) (plist-get row :object) describe text)))
    (magic-json (append (when describe (list (cons "label" (plist-get projected :label))))
                        (list (cons "source" (plist-get projected :text))
                              (cons "predicted" (plist-get row :predicted))
                              (cons "reviewed" (plist-get row :reviewed)))))))

(defun magic-induction--prior (records key)
  (when records (or (plist-get records key) (user-error "Missing replay for %s" key))))

(defun magic-induction--fit (purpose procedure rows suggestions readers minimum limit records)
  (let* ((votes (magic-select-readers purpose readers (plist-get suggestions :observations)
                                      :record (magic-induction--prior records :decision)))
         (selected (magic-selected-readers votes :minimum minimum :limit limit))
         (trace (list :suggestions suggestions :selection votes :readers selected)))
    (if (not selected)
        (append (list :status :no-readers :function procedure :rows rows) trace)
      (let* ((facts (magic-observe-features rows selected))
             (discovery (magic-discover-feature purpose facts
                                                :record (and (plist-get facts :features)
                                                             (magic-induction--prior records :features)))))
        (append (magic-learn-exceptions procedure discovery) trace)))))

(cl-defun magic-learn-distinction (purpose procedure examples readers
                                         &key describe text (minimum .7) (max-readers 3)
                                         preview records suggestion-record)
  "Select observations, measure their actual values and learn exceptions.
PROCEDURE takes one original object. EXAMPLES are (OBJECT . LABEL)
pairs. READERS maps descriptions to pure functions returning lists of
strings or :unknown. The provider sees only projected failures, reader
descriptions, labels and measured features. No model-generated code runs.
PREVIEW prepares the first request. RECORDS supplies the two generation
records :suggestions, :features and the intervening :decision. Replaying
still measures local data. An incomplete replay never makes a live call.
SUGGESTION-RECORD reuses just the first call, allowing new downstream calls."
  (when (and records suggestion-record) (user-error "Choose full or partial replay"))
  (magic-library--policy minimum max-readers)
  (unless (and (natnump max-readers) readers) (user-error "Supply readers and a finite bound"))
  (let* ((rows (magic-review-predictions procedure examples))
         (missed (seq-remove (lambda (r) (equal (plist-get r :predicted) (plist-get r :reviewed))) rows)))
    (cond
     ((null missed) (list :status :no-failures :function procedure :rows rows))
     ((zerop max-readers) (list :status :budget :function procedure :rows rows))
     (t
      (let ((suggestions
             (magic-propose-observables
              purpose "The failures are reviewed disagreements. Suggest which available observations might explain the incorrect predictions."
              missed readers :preview preview
              :record (or suggestion-record (unless preview (magic-induction--prior records :suggestions)))
              :text (lambda (r) (magic-induction--failure r describe text)))))
        (cond (preview suggestions)
              ((not (plist-get suggestions :observations))
               (list :status :abstained :function procedure :rows rows :suggestions suggestions))
              (t (magic-induction--fit purpose procedure rows suggestions readers minimum max-readers records))))))))

(cl-defun magic-distill-feature (feature rows &key (minimum 2))
  "Try using FEATURE as a whole classifier, independent of the baseline.
Both observed sides must be pure and have MINIMUM reviewed examples.
Locally missing measurements are excluded and cause abstention at use."
  (unless (and (eq rows (plist-get feature :panel)) (natnump minimum) (> minimum 0)
               (functionp (plist-get feature :reader)))
    (user-error "Supply a measured feature and a positive support count"))
  (let ((reader (plist-get feature :reader)) (value (plist-get feature :value))
        present absent missing)
    (dolist (r rows)
      (let ((id (plist-get r :id)))
        (cond ((member id (plist-get feature :unknown)) (push r missing))
              ((member id (plist-get feature :present)) (push r present))
              (t (push r absent)))))
    (let* ((labels (lambda (group) (delete-dups (mapcar (lambda (r) (plist-get r :reviewed)) group))))
           (yes (funcall labels present)) (no (funcall labels absent))
           (status (cond ((or (< (length present) minimum) (< (length absent) minimum)) :insufficient)
                         ((or (cdr yes) (cdr no)) :mixed)
                         ((equal yes no) :constant)
                         (t :candidate))))
      (list :status status :feature feature :present (nreverse present)
            :absent (nreverse absent) :unknown (nreverse missing)
            :function (when (eq status :candidate)
                        (lambda (obj)
                          (let ((facts (magic-induction--facts reader obj)))
                            (unless (eq facts :unknown)
                              (if (member value facts) (car yes) (car no))))))))))

(defun magic-compare-refinements (plan objects expected)
  "Evaluate the baseline and each measured candidate on a separate panel.
Every method sees the same objects. An absent reference label defers
evaluation. Leave selection of an implementation to the caller."
  (let ((base (plist-get plan :baseline))
        (rows (plist-get (plist-get (plist-get plan :discovery) :observations) :rows)))
    (unless (and base rows) (user-error "Expected a measured exception plan"))
    (when (cl-intersection (append objects nil) (mapcar (lambda (r) (plist-get r :object)) rows) :test #'equal)
      (user-error "Keep training and evaluation inputs separate"))
    (magic-eliminate-inference
     (cons (cons 'baseline base)
           (cl-loop for rule in (plist-get plan :tested)
                    collect (cons rule (magic-refine-predicate base (list rule)))))
     (append objects nil) expected)))

(magic-library-register
 'induction
 '((magic-feature-proposals . "Select observable exceptions with measured supporting cases."))
 nil)

(provide 'magic-induction)
;;; magic-induction.el ends here
