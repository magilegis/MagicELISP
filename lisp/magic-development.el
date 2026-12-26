;;; magic-development.el --- Read code, changes and contracts -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Explicit object order and projections. No Git operations, evaluation,
;; buffer edits or test execution.
;;; Code:
(require 'magic-library)
(require 'magic-relations)

(magic-defatom magic-dev-trace
  :tier "generation" :system "dev_trace_system" :template "dev_trace")
(magic-defatom magic-dev-contract
  :tier "generation" :system "dev_contract_system" :template "dev_contract")
(magic-defatom magic-dev-fault
  :tier "generation" :system "dev_fault_system" :template "dev_fault")
(magic-defatom magic-dev-delta
  :tier "generation" :system "dev_delta_system" :template "dev_delta")
(magic-defatom magic-dev-test-plan
  :tier "generation" :system "dev_test_plan_system" :template "dev_test_plan")
(magic-defatom magic-dev-doc-drift
  :tier "generation" :system "dev_doc_drift_system" :template "dev_doc_drift")
(magic-defatom magic-dev-commit-subject
  :tier "generation" :system "dev_commit_subject_system" :template "dev_commit_subject")
(magic-defatom magic-dev-commit-body
  :tier "generation" :system "dev_commit_body_system" :template "dev_commit_body")
(magic-defatom magic-dev-checks
  :tier "generation" :system "dev_checks_system" :template "dev_checks")
(magic-defatom magic-dev-migration
  :tier "generation" :system "dev_migration_system" :template "dev_migration")
(magic-defatom magic-dev-risk
  :tier "generation" :system "dev_risk_system" :template "dev_risk")

(defconst magic-dev--atoms
  '((magic-dev-trace . "Follow one execution path and cite exact expressions by source ID.")
    (magic-dev-contract . "Extract caller obligations, outcomes, errors and persistent effects.")
    (magic-dev-fault . "Connect a diagnostic to the first failing assumption and a falsifiable check.")
    (magic-dev-delta . "Find a class of inputs whose behavior differs between revisions.")
    (magic-dev-test-plan . "Design a discriminating regression check with quoted evidence.")
    (magic-dev-doc-drift . "Assess a selected passage against a change and propose minimal wording.")
    (magic-dev-commit-subject . "Draft one imperative Git subject from selected changes.")
    (magic-dev-commit-body . "Explain a change in an editable commit body with separate source citations.")
    (magic-dev-checks . "Extract verifiable, source-anchored claims from a note or implementation.")
    (magic-dev-migration . "Map interface changes to concrete caller adaptations and compatibility risks.")
    (magic-dev-risk . "Review a diff for a specific correctness regression and counterevidence.")))

(defun magic-dev--rows (question objects describe text)
  (magic-library--stage "development snapshots"
    (unless (and (stringp question) (not (string-blank-p question))
                 (or (consp objects) (and (vectorp objects) (> (length objects) 0))))
      (user-error "Supply a question and at least one source"))
    (cl-loop for object in (append objects nil) for n from 1
             for row = (magic-library--row (format "s%04d" n) object describe text)
             when (string-blank-p (plist-get row :text))
             do (user-error "Empty source %s" (plist-get row :id))
             collect row)))

(defun magic-dev--render (name &rest bindings)
  (magic-library--stage "development instructions"
    (let ((magic-env (magic-library--env)))
      (magic-template-render (magic--template name) bindings))))

(defun magic-dev--context (question rows)
  (list (cons "question" question) (cons "evidence" (magic-library--evidence rows))))

(defvar magic-dev--observations nil)
(defvar magic-dev--state nil)

(defmacro magic-dev--run (sources &rest body)
  "Keep earlier observations available if a subsequent stage fails."
  (declare (indent 1))
  `(let ((magic-dev--observations nil) (magic-dev--state (list :sources ,sources)))
     (magic-library--stage "development review"
       (let ((result
              (catch 'magic-dev-stop
                (condition-case err
                    (progn ,@body)
                  (magic-dispatch-aborted (signal (car err) (cdr err)))
                  (magic-decision-decode-error
                   (list :status :invalid :problem "Cannot decode Decision"
                         :raw (magic-decision-error-text err)
                         :answer "Cannot decode the Decision. Inspect the retained reply."))
                  (magic-error
                   (list :status :failed :problem err
                         :answer "Magic could not complete this stage. Inspect the call history."))))))
         (append result magic-dev--state (list :observations (nreverse magic-dev--observations)))))))

(defun magic-dev--call (name context)
  "Dispatch once and retain the actual call ID and raw reply."
  (let* ((provider magic-provider)
         id
         (magic-provider (when provider
                           (lambda (bundle)
                             (setq id (alist-get 'call_id bundle))
                             (funcall provider bundle))))
         (raw (magic-library-call name context)))
    (push (list :atom name :id id :raw raw) magic-dev--observations)
    raw))

(defun magic-dev--decision (context)
  (let* ((raw (magic-dev--call 'magic-decision-atom context))
         (entry (car magic-dev--observations))
         (decision (magic-library--stage "decode development Decision"
                     (magic-decision-replay (cdr (assoc "questions" context)) raw
                                            (cdr (assoc "evidence" context)) (plist-get entry :id)))))
    (setcar magic-dev--observations (plist-put entry :decision decision))
    decision))

(defun magic-dev--read (atom context rows &optional all)
  "Verify literal spans. If ALL, require coverage of every selected source."
  (let* ((raw (magic-dev--call atom context))
         (result (magic-library--checked raw #'magic-library--read rows)))
    (pcase (plist-get result :status)
      (:ok
       (when (and all
                  (cl-some (lambda (row)
                             (not (seq-find (lambda (r) (equal (plist-get row :id) (plist-get r :id)))
                                            (plist-get result :references)))) rows))
         (setq result (list :status :invalid :raw raw :problem "Missing source citation"
                            :answer "The response did not cite both sides of the comparison."))))
      (:invalid (setq result (plist-put result :answer (plist-get result :problem))))
      (:abstained (setq result (plist-put result :answer "Insufficient evidence for a supported answer."))))
    result))

(cl-defun magic-dev-commit (question objects &key describe text preview)
  "Draft a commit for OBJECTS. Nothing is staged, inserted or committed.
Reject unusable subjects before requesting the separately cited body."
  (let* ((rows (magic-dev--rows question objects describe text))
         (context (magic-dev--context question rows)))
    (if preview (magic-library-prepare 'magic-dev-commit-subject context)
      (magic-dev--run rows
        (let ((subject (string-trim (magic-dev--call 'magic-dev-commit-subject context))))
          (when (or (string-empty-p subject) (string-match-p "[[:cntrl:]]" subject)
                    (string-suffix-p "." subject) (> (string-width subject) 72))
            (throw 'magic-dev-stop
                   '(:status :invalid :problem "Invalid Git subject"
                     :answer "Expected a single Git subject of at most 72 columns without a final period.")))
          (setq magic-dev--state (plist-put magic-dev--state :subject subject))
          (let ((result (magic-dev--read 'magic-dev-commit-body
                                         (cons (cons "subject" subject) context) rows)))
            (when (eq :ok (plist-get result :status))
              (setf (plist-get result :answer) (concat subject "\n\n" (plist-get result :answer))))
            result))))))

(defun magic-dev--options (rows)
  (cons (cons "none" "No supported match")
        (cl-loop for row in rows collect (cons (plist-get row :id) (plist-get row :label)))))

(defun magic-dev--group (questions rows)
  (list (cons "questions" (magic-json questions))
        (cons "evidence" (magic-library--evidence rows))))

(cl-defun magic-dev-compass (question objects &key describe text preview (minimum 0.5))
  "Find an entry point and trace it with the most relevant other source.
One grouped Decision asks both exclusive and independent questions.
A missing winner may still leave a relevant source above MINIMUM."
  (magic-library--policy minimum nil)
  (let* ((rows (magic-dev--rows question objects describe text))
         (q (cons "question" question))
         (questions
          (cons (cons "entry" (magic-decision-choice (magic-dev--render "dev_locate" q)
                                                     (magic-dev--options rows)))
                (cl-loop for row in rows for id = (plist-get row :id)
                         collect (cons id (magic-decision-predicate
                                           (magic-dev--render "dev_useful" q (cons "id" id))
                                           "Material to tracing the behavior" "Incidental or irrelevant")))))
         (context (magic-dev--group questions rows)))
    (if preview (magic-library-prepare 'magic-decision-atom context)
      (magic-dev--run rows
        (let* ((decision (magic-dev--decision context))
               (id (magic-decision-winner decision "entry"))
               (entry (seq-find (lambda (r) (equal (plist-get r :id) id)) rows))
               (ranked (cl-stable-sort
                        (cl-loop for row in rows
                                 for p = (magic-decision-noul decision (plist-get row :id))
                                 when (and (not (eq entry row)) (>= p minimum))
                                 collect (cons p row)) #'> :key #'car))
               (selected (delq nil (list entry (cdar ranked)))))
          (setq magic-dev--state
                (append (list :decision decision :entry entry :focus selected) magic-dev--state))
          (if selected (magic-dev--read 'magic-dev-trace (magic-dev--context question selected) selected)
            '(:status :abstained :answer "No entry or sufficiently relevant source.")))))))

(defun magic-dev--objects (rows)
  (let ((table (make-hash-table :test 'equal)))
    (dolist (row rows table) (puthash (plist-get row :id) (plist-get row :object) table))))

(defun magic-dev--watch-questions (question passages changes)
  (magic-library--stage "author two-way review"
    (let ((q (cons "question" question))
          (options (magic-dev--options passages)))
      (append
       (cl-loop for row in passages for id = (plist-get row :id)
                collect (cons id (magic-decision-choice
                                  (magic-dev--render "dev_passage" q (cons "id" id))
                                  '(("revise" . "A specific assertion becomes false.")
                                    ("qualify" . "A relevant exception or changed condition is missing.")
                                    ("inspect" . "A concrete risk needs more evidence.")
                                    ("unchanged" . "No supported edit is necessary.")))))
       (cl-loop for row in changes for id = (plist-get row :id)
                collect (cons id (magic-decision-choice
                                  (magic-dev--render "dev_nominate" q (cons "id" id))
                                  options)))))))

(cl-defun magic-dev-watch-plan (review &key triage (minimum 0.1) objective)
  "Reconsider a Watch REVIEW locally. No provider or new source reads.
Return a fresh :focus and :relations, omitting prior prose and citations.
The evidence must still match the original projection byte for byte."
  (magic-library--policy minimum nil)
  (magic-library--stage "select review pair"
    (let* ((decision (plist-get review :decision))
           (sources (plist-get review :sources))
           (n (plist-get review :split)))
      (unless (and (magic-decision-p decision) (integerp n) (< 0 n (length sources))
                   (equal (magic-library--evidence sources) (magic-decision-evidence decision)))
        (user-error "Expected a Watch result with unchanged sources"))
      (let* ((passages (seq-take sources n))
             (changes (nthcdr n sources))
             (relations (magic-relations decision (magic-dev--objects passages)
                                         (magic-dev--objects changes)
                                         (if triage '("revise" "qualify" "inspect")
                                           '("revise" "qualify")) "none"))
             (labeled (cl-mapcar (lambda (item row)
                                   (append item (list :label (plist-get row :label))))
                                 relations passages))
             (ranked (magic-relations-rank
                      labeled (or objective (lambda (r) (* (plist-get r :mass) (plist-get r :max))))))
             (best (seq-find (lambda (row) (and (>= (plist-get row :mass) minimum)
                                                (> (plist-get row :max) 0))) ranked))
             (link (car (magic-relations-rank (plist-get best :links) :probability)))
             (pair (when link
                     (mapcar (lambda (item)
                               (seq-find (lambda (row) (equal (plist-get row :id) (plist-get item :id)))
                                         sources))
                             (list best link)))))
        (list :decision decision :sources sources :split n :relations ranked :focus pair)))))

(cl-defun magic-dev-watch (question objects &key describe text preview split triage
                                    (minimum 0.1) objective)
  "Assess passages against changes, then examine one pair in detail.
OBJECTS starts with SPLIT passages, followed by one or more changes.
By default the last object is the only change. TRIAGE includes inspect.
MINIMUM filters edit mass. OBJECTIVE ranks eligible relation rows,
defaulting to edit mass times the strongest support from any change."
  (magic-library--policy minimum nil)
  (let* ((rows (magic-dev--rows question objects describe text))
         (n (or split (1- (length rows)))))
    (unless (and (integerp n) (< 0 n (length rows)))
      (user-error "Supply at least one passage and one change"))
    (let* ((passages (seq-take rows n)) (changes (nthcdr n rows))
           (context (magic-dev--group (magic-dev--watch-questions question passages changes) rows)))
      (if preview (magic-library-prepare 'magic-decision-atom context)
        (magic-dev--run rows
          (let* ((decision (magic-dev--decision context))
                 (review (list :decision decision :sources rows :split n))
                 (plan (magic-dev-watch-plan review :triage triage :minimum minimum :objective objective))
                 (pair (plist-get plan :focus)))
            (setq magic-dev--state plan)
            (if pair
                (magic-dev--read 'magic-dev-doc-drift (magic-dev--context question pair) pair t)
              '(:status :no-match :answer "No eligible passage with positive reverse support."))))))))

(defun magic-dev--requirements (reply row)
  "Verify every claim's anchor in ROW before using it as a question."
  (unless (and (vectorp reply) (<= (length reply) 4))
    (user-error "Expected up to four anchored claims"))
  (let (seen)
    (list :status (if (zerop (length reply)) :abstained :ok)
          :claims
          (cl-loop for item across reply for n from 1
                   for claim = (and (hash-table-p item) (gethash "claim" item))
                   for quote = (and (hash-table-p item) (gethash "quote" item))
                   unless (and (stringp claim) (not (string-blank-p claim))
                               (not (member claim seen)) (= 2 (hash-table-count item)))
                   do (user-error "Expected distinct claim and quote pairs")
                   do (push claim seen)
                   collect (let ((span (magic-library--span row quote)))
                             (list :id (format "c%d" n) :claim claim :label claim :quote quote
                                   :source (plist-get row :id) :object (plist-get row :object)
                                   :start (plist-get span :start) :end (plist-get span :end)))))))

(defun magic-dev--claims (context source)
  (let* ((raw (magic-dev--call 'magic-dev-checks context))
         (result (magic-library--checked raw #'magic-dev--requirements source)))
    (unless (eq :ok (plist-get result :status))
      (throw 'magic-dev-stop
             (plist-put result :answer (or (plist-get result :problem) "No supported criteria found."))))
    (setq magic-dev--state (plist-put magic-dev--state :claims (plist-get result :claims)))
    (plist-get result :claims)))

(defun magic-dev--check-context (question row)
  (list (cons "question" question) (cons "text" (plist-get row :text))))

(defun magic-dev--compare-claims (claims before after)
  (magic-library--stage "compare support distributions"
    (cl-loop for claim in claims for id = (plist-get claim :id)
             for old = (magic-decision-distribution before id)
             for new = (magic-decision-distribution after id)
             collect (append claim
                             (list :before old :after new
                                   :old-verdict (magic-decision-winner before id)
                                   :new-verdict (magic-decision-winner after id)
                                   :delta (- (cdr (assoc "supports" new))
                                             (cdr (assoc "supports" old))))))))

(cl-defun magic-dev-change-lens (question objects &key describe text preview)
  "Check a change note against two implementations, in that input order.
Each implementation sees identical anchored claims without version labels.
Return the original objects, both Decisions and per-claim changes in support."
  (let* ((rows (magic-dev--rows question objects describe text))
         (context (magic-dev--check-context question (car rows))))
    (unless (= 3 (length rows)) (user-error "Select a note, then the old and new implementations"))
    (if preview (magic-library-prepare 'magic-dev-checks context)
      (magic-dev--run rows
        (let* ((claims (magic-dev--claims context (car rows)))
               (group
                (magic-library--stage "author revision checks"
                  (magic-json
                   (cl-loop for claim in claims
                            collect (cons (plist-get claim :id)
                                          (magic-decision-choice
                                           (magic-dev--render "dev_verify" (cons "claim" (plist-get claim :claim)))
                                           '(("supports" . "Concrete implementation evidence under the condition.")
                                             ("contradicts" . "Explicit behavior to the contrary.")
                                             ("unresolved" . "Evidence is insufficient."))))))))
               (check (lambda (row)
                        (magic-dev--decision (list (cons "questions" group)
                                                   (cons "evidence" (plist-get row :text))))))
               (before (funcall check (nth 1 rows)))
               (after (funcall check (nth 2 rows)))
               (comparisons (magic-dev--compare-claims claims before after)))
          (list :status :ok :decision after :before before :after after :comparisons comparisons
                :answer (mapconcat (lambda (r)
                                     (format "%s → %s  %+.3f support · %s"
                                             (plist-get r :old-verdict) (plist-get r :new-verdict)
                                             (plist-get r :delta) (plist-get r :claim)))
                                   comparisons "\n")))))))

(defun magic-dev--coverage (claims tests)
  (magic-library--stage "author claim by test matrix"
    (magic-dev--group
     (cl-loop for claim in claims append
              (cl-loop for test in tests
                       for id = (concat (plist-get claim :id) "_" (plist-get test :id))
                       collect (cons id (magic-decision-predicate
                                         (magic-dev--render "dev_covers"
                                                            (cons "id" (plist-get test :id))
                                                            (cons "claim" (plist-get claim :claim)))
                                         "A discriminating assertion is present."
                                         "Absent, ambiguous or merely exercised."))))
     tests)))

(defun magic-dev--coverage-rows (claims tests decision)
  (magic-library--stage "join tests to anchored claims"
    (cl-loop for claim in claims
             for links = (cl-loop for test in tests
                                  for key = (concat (plist-get claim :id) "_" (plist-get test :id))
                                  collect (append test (list :question key
                                                             :probability (magic-decision-noul decision key))))
             for best = (car (magic-relations-rank links :probability))
             collect (append claim (list :tests links :winner (plist-get best :id)
                                         :probability (plist-get best :probability))))))

(cl-defun magic-dev-test-gaps (question objects &key describe text preview (minimum 0.8))
  "Extract claims from the first source, then check every remaining test.
Keep the strongest test probability per claim. For the weakest claim
below MINIMUM, design a check using the implementation and nearest test."
  (magic-library--policy minimum nil)
  (let* ((rows (magic-dev--rows question objects describe text))
         (focus (magic-dev--render "dev_test_claims" (cons "question" question)))
         (context (magic-dev--check-context focus (car rows))))
    (unless (cdr rows) (user-error "Select an implementation followed by its tests"))
    (if preview (magic-library-prepare 'magic-dev-checks context)
      (magic-dev--run rows
        (let* ((claims (magic-dev--claims context (car rows)))
               (decision (magic-dev--decision (magic-dev--coverage claims (cdr rows))))
               (coverage (magic-dev--coverage-rows claims (cdr rows) decision))
               (gaps (cl-stable-sort
                      (seq-filter (lambda (r) (< (plist-get r :probability) minimum)) coverage)
                      #'< :key (lambda (r) (plist-get r :probability))))
               (weakest (car gaps)))
          (setq magic-dev--state (append (list :decision decision :coverage coverage :gaps gaps)
                                         magic-dev--state))
          (if (not weakest)
              '(:status :no-match :answer "Every claim reached the requested test support threshold.")
            (let* ((nearest (seq-find (lambda (r) (equal (plist-get r :id) (plist-get weakest :winner)))
                                      (cdr rows)))
                   (pair (list (car rows) nearest)))
              (setq magic-dev--state (plist-put magic-dev--state :focus pair))
              (magic-dev--read 'magic-dev-test-plan
                               (magic-dev--context (plist-get weakest :claim) pair) pair t))))))))

(defconst magic-dev--molecules
  '((magic-dev-compass "Find an entry point, then trace the behavior in the strongest sources."
     "question objects &key describe text preview minimum"
     ("dev_locate" "dev_useful" "dev_trace_system" "dev_trace") "question")
    (magic-dev-change-lens "Extract claims from a note, then compare support in two revisions."
     "question objects &key describe text preview"
     ("dev_checks_system" "dev_checks" "dev_verify") "question")
    (magic-dev-watch "Connect passages to changed hunks in both directions and inspect one pair."
     "question objects &key describe text preview split triage minimum objective"
     ("dev_passage" "dev_nominate" "dev_doc_drift_system" "dev_doc_drift") "question")
    (magic-dev-test-gaps "Match anchored claims to tests and design a check for the weakest claim."
     "question objects &key describe text preview minimum"
     ("dev_test_claims" "dev_checks_system" "dev_checks" "dev_covers" "dev_test_plan_system" "dev_test_plan") "question")
    (magic-dev-commit "Draft a Git subject and separately substantiate the body. Never commit."
     "question objects &key describe text preview"
     ("dev_commit_subject_system" "dev_commit_subject" "dev_commit_body_system" "dev_commit_body") "question")))

(magic-library-register 'development magic-dev--atoms magic-dev--molecules)
(provide 'magic-development)
;;; magic-development.el ends here
