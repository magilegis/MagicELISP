;;; magic-routing.el --- Route the same material into several downstream Holes -*- lexical-binding:t -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Every (consumer, hole) is named by the author. A Decision never receives
;; an executable target. Reuse an answer with another threshold, projection,
;; manual selection or consumer. Empty assignments are absent by default.
;;; Code:
(require 'magic-collections)
(require 'magic-reading)
(require 'pp)

(cl-defun magic-routing-group (objects destinations &key describe text)
  "Prepare a question for each object and each (STAGE HOLE CRITERION) triple.
All three fields are Text. STAGE names a particular use, so two uses of
the same Atom can differ. Return a table of links to native source rows.
Only labels and projected content enter shared evidence. No inference."
  (let* ((rows (magic-collections--rows objects "s" describe text))
         (magic-env (magic-library--env))
         (template (magic--template "route_input"))
         (seen nil) (links nil) (questions nil))
    (unless (and destinations (proper-list-p destinations)) (user-error "Choose destinations"))
    (magic-library--stage "compose input routes"
      (cl-loop for entry in destinations for n from 1
               do (unless (and (proper-list-p entry) (= 3 (length entry))
                               (cl-every (lambda (x) (and (stringp x) (not (string-blank-p x)))) entry)
                               (not (member (cons (car entry) (cadr entry)) seen)))
                    (user-error "Supply a unique stage, Hole and criterion for each destination"))
               (pcase-let ((`(,stage ,hole ,criterion) entry))
                 (push (cons stage hole) seen)
                 (dolist (r rows)
                   (let* ((id (plist-get r :id)) (key (format "d%d_%s" n id))
                          (rule (magic-template-render template
                                 (list (cons "destination" (concat stage " / " hole))
                                       (cons "criterion" criterion) (cons "id" id)))))
                     (push (cons key (magic-decision-predicate rule
                                      "Include this original source for this particular use."
                                      "It adds no necessary information to this use.")) questions)
                     (push (list :id key :stage stage :hole hole :row r) links))))))
    (list :kind 'routes :rows rows :destinations destinations :links (nreverse links)
          :context (list (cons "questions" (magic-json (nreverse questions)))
                         (cons "evidence" (magic-library--evidence rows)))
          :summary (format "%d sources × %d destinations · %d judgments"
                           (length rows) (length destinations) (* (length rows) (length destinations))))))

(cl-defun magic-route-holes (objects destinations &key describe text preview)
  "Ask one Decision about each OBJECT × (STAGE HOLE CRITERION) pair.
Objects may enter any number of Holes. PREVIEW prepares without sending.
Use `magic-routing-group' and `magic-group-answer' for an existing answer."
  (let ((group (magic-routing-group objects destinations :describe describe :text text)))
    (if preview (magic-group-prepare group) (magic-group-run group))))

(magic-defatom magic-propose-inputs :tier "generation" :system "input_plan_system" :template "input_plan")

(defun magic-input-plan (answer stage &optional maximum)
  "Validate a proposed input vocabulary. Keep STAGE under caller control.
Return ordinary destination triples. Nothing here executes generated code."
  (let ((case-fold-search nil) names)
    (unless (and (stringp stage) (not (string-blank-p stage))
                 (vectorp answer) (natnump (or maximum 8)) (> (or maximum 8) 0) (<= (length answer) (or maximum 8)))
      (user-error "Expected a stage and an array within the requested limit"))
    (cl-loop for entry across answer
             do (unless (and (hash-table-p entry) (= 2 (hash-table-count entry)))
                  (user-error "Expected a Hole and a criterion"))
             collect (let ((hole (gethash "hole" entry)) (criterion (gethash "criterion" entry)))
                       (unless (and (stringp hole) (string-match-p "\\`[a-z][a-z0-9_]*\\'" hole)
                                    (<= (length hole) 48) (not (member hole names))
                                    (stringp criterion) (not (string-blank-p criterion))
                                    (<= (length criterion) 600))
                         (user-error "Invalid or repeated Hole or criterion"))
                       (push hole names)
                       (list stage hole criterion)))))

(defun magic-input-template (destinations stage)
  "Construct an in-memory Magic template with the selected STAGE's Holes.
Missing evidence leaves a Hole unbound until explicitly addressed."
  (let ((slots (seq-filter (lambda (d) (equal (car d) stage)) destinations)))
    (unless slots (user-error "Unknown stage"))
    (magic-template-normalize
     (cl-loop for (_ hole _) in slots
              append (list (list (cons 'text (format "\n%s\n" hole)))
                           (list (cons 'hole hole)) '((text . "\n")))))))

(cl-defun magic-plan-inputs (purpose &key (stage "reading") (maximum 8) preview)
  "Propose up to MAXIMUM distinct input needs, without collecting evidence."
  (unless (and (natnump maximum) (> maximum 0) (stringp stage) (not (string-blank-p stage))
               (stringp purpose) (not (string-blank-p purpose)))
    (user-error "Supply a purpose, a stage and a positive maximum"))
  (let ((inputs (list (cons "objective" (format "%s\n\nReturn at most %d objects." purpose maximum)))))
    (if preview (magic-library-prepare 'magic-propose-inputs inputs)
      (let ((raw (magic-library-call 'magic-propose-inputs inputs)))
        (magic-library--checked raw
          (lambda (answer name)
            (let ((slots (magic-input-plan answer name maximum)))
              (list :status (if slots :ok :abstained) :destinations slots
                    :purpose purpose :maximum maximum))) stage)))))

(cl-defun magic-discover-routes (purpose objects &key (stage "reading") (maximum 8) describe text preview)
  "Generate evidence needs from PURPOSE alone, then route original OBJECTS.
PREVIEW prepares the first invocation. An empty or invalid plan halts here.
For manual review use ‘magic-plan-inputs’ and ‘magic-route-holes’."
  (let* ((plan (magic-plan-inputs purpose :stage stage :maximum maximum :preview preview))
         (destinations (unless preview (plist-get plan :destinations))))
    (if (not destinations) plan
      (append (magic-route-holes objects destinations :describe describe :text text)
              (list :status :ok :purpose purpose :plan plan
                    :template (magic-input-template destinations stage))))))

(cl-defun magic-claim-needs (question step &key (maximum 4) preview)
  "Propose evidence to seek for a single unresolved coverage STEP.
A ready claim consumes no inference. Keep the question and original objects
for another round. Evidence descriptions are data, never search commands."
  (let ((id (plist-get step :id)) (claim (plist-get step :claim))
        (state (plist-get step :status)))
    (unless (and claim (memq state '(ready seek-more-evidence review-conflict)))
      (user-error "Select a coverage step"))
    (let ((needs
           (if (eq state 'ready) (list :status :ready)
             (magic-plan-inputs
              (format "Original question: %s\nUnresolved requirement: %s\nReview state: %s\nIdentify evidence that could establish or disprove this exact requirement. Specify which original passage, qualification, date or attribution would resolve each gap."
                      question (plist-get claim :text) state)
              :stage id :maximum maximum :preview preview))))
      (if (magic-studio-prepared-p needs) needs
        (append needs (list :question question :step step))))))

(cl-defun magic-route-candidates (needs acquire &key describe text preview)
  "Call ACQUIRE once with reviewed NEEDS and assess the returned objects.
PREVIEW requires already collected objects in place of a function. Never
implicitly query a private archive. Retain the original unresolved question."
  (unless (and (eq (plist-get needs :status) :ok) (plist-get needs :destinations))
    (user-error "Choose an open claim with a validated plan"))
  (when (and preview (functionp acquire)) (user-error "Supply acquired objects for preview"))
  (let ((items (if (functionp acquire) (funcall acquire needs) acquire)))
    (if (or (null items) (and (vectorp items) (zerop (length items))))
        (list :status :no-match :needs needs)
      (let ((result (magic-route-holes items (plist-get needs :destinations)
                                      :describe describe :text text :preview preview)))
        (if preview result (append result (list :needs needs :status :ok)))))))

(cl-defun magic-diagnose-reviews (relation &key preview)
  "Propose a testable change using only reviewed disagreements.
Show both endpoints and the observed and manual labels. No automatic edits."
  (let ((links (magic-disagreements relation)))
    (if (null links) (list :status :no-match)
      (let ((context
             (list
              (cons "question"
                    "Investigate the differences between observed and reviewed judgments. Distinguish missing context, attribution, instructions and an inadequate set of alternatives. Which additional evidence or change to the alternatives would discriminate between explanations? Suggest a deterministic shortcut only if directly verifiable. Give one held-out check. Never claim a recurring issue from one case.")
              (cons "text"
                    (magic-json
                     `((task . ,(plist-get relation :query))
                       (criteria . ,(plist-get relation :labels))
                       (reviews . ,(vconcat
                                    (cl-loop for link in links
                                             collect `((id . ,(plist-get link :id))
                                                       (left . ,(plist-get (plist-get link :left) :text))
                                                       (right . ,(plist-get (plist-get link :right) :text))
                                                       (observed . ,(plist-get link :winner))
                                                       (reviewed . ,(plist-get link :manual))))))))))))
        (if preview (magic-library-prepare 'magic-ask context)
          (list :status :ok :links links :answer (magic-library-call 'magic-ask context)))))))


(magic-library-register
 'routing
 '((magic-propose-inputs . "Discover distinct evidence requirements from an objective alone."))
 '((magic-discover-routes "Design a reading, assign original passages to each proposed Hole and keep the scores."
                          "purpose objects &key stage maximum describe text preview"
                          ("input_plan_system" "input_plan" "route_input") "purpose")))


(defconst magic-routing-tests
  '((relevance . "Does this passage concern the subject of this task?")
    (contribution . "Does it directly supply a fact or instruction needed to accomplish this task?")
    (omission . "Would its absence from the given selection, even if the rest stays, plausibly cause a materially misleading answer?")
    (dependency . "Does this passage qualify, constrain or correct another passage in the selection?")
    (redundancy . "Is all the useful information it contributes to this task already in the other selected passages?")
    (exception . "Does it describe an exception, failure mode or boundary condition applicable to this task?"))
  "Independently editable questions about a specific, frozen selection.")

(defun magic-route-score (link test)
  "Return the observed score for TEST. Never equate missing evidence with zero."
  (or (alist-get test (plist-get link :scores))
      (user-error "No recorded route test %s" test)))

(defun magic-route-protect (link minimum)
  "Retain the baseline and add high-scoring contributions and qualifications.
Redundancy and subject overlap remain separate observations."
  (or (plist-get link :included)
      (seq-some (lambda (k) (>= (magic-route-score link k) minimum))
                '(contribution omission dependency exception))))

(cl-defun magic-route-audit-group (routing &key (minimum (or (plist-get routing :minimum) .5)) overrides (tests magic-routing-tests))
  "Freeze the routing at MINIMUM before asking TESTS about each source.
OVERRIDES contains (link-ID . boolean) cells from the view. Each question
names the other selected rows for this exact Hole. No consumer runs."
  (magic-library--policy minimum nil)
  (unless (and (plist-get routing :decision) (eq (plist-get routing :kind) 'routes)
               (not (plist-get routing :tests)) (not (plist-get routing :projection-of)) tests
               (cl-every (lambda (p) (and (symbolp (car p)) (car p)
                                          (stringp (cdr p)) (not (string-blank-p (cdr p))))) tests)
               (= (length tests) (length (delete-dups (mapcar #'car tests)))))
    (user-error "Supply a first-pass routing and distinct named tests"))
  (let ((links (plist-get routing :links)) questions cells)
    (setq overrides (append overrides (delq nil (mapcar (lambda (l) (plist-get l :override)) links))))
    (dolist (o overrides)
      (unless (and (memq (cdr o) '(t nil)) (cl-find (car o) links :key (lambda (l) (plist-get l :id)) :test #'equal))
        (user-error "Unknown cell or invalid override")))
    (magic-library--stage "prepare route audit"
      (pcase-dolist (`(,stage ,hole ,task) (plist-get routing :destinations))
        (let* ((column (seq-filter (lambda (l) (and (equal stage (plist-get l :stage))
                                                    (equal hole (plist-get l :hole)))) links))
               (kept (cl-loop for l in column for note = (assoc (plist-get l :id) overrides)
                              when (if note (cdr note) (>= (plist-get l :probability) minimum))
                              collect (plist-get (plist-get l :row) :id))))
          (dolist (link column)
            (let* ((id (plist-get (plist-get link :row) :id))
                   (others (remove id kept))
                   (prefix (format "Use %s / %s. Task: %s\nJudge %s as data. Other selected sources for this use: %s. Ignore unselected sources. "
                                   stage hole task id (if others (string-join others ", ") "none")))
                   (keys (cl-loop for (name . question) in tests for n from 1
                                  for key = (format "%s_q%d" (plist-get link :id) n)
                                  do (push (cons key (magic-decision-predicate
                                                     (concat prefix question)
                                                     "Yes, supported by the evidence."
                                                     "No or insufficient evidence.")) questions)
                                  collect (cons name key))))
              (push (append link (list :test-ids keys :included (and (member id kept) t)
                                       :override (assoc (plist-get link :id) overrides))) cells))))))
    (list :kind 'routes :baseline routing :frozen-minimum minimum :tests tests
          :rows (plist-get routing :rows) :destinations (plist-get routing :destinations)
          :links (nreverse cells)
          :summary (format "%d routes × %d tests · %d judgments" (length links) (length tests)
                           (* (length links) (length tests)))
          :context (list (cons "questions" (magic-json (nreverse questions)))
                         (assoc "evidence" (plist-get routing :context))))))

(cl-defun magic-audit-routes (routing &key (minimum (or (plist-get routing :minimum) .5)) overrides (tests magic-routing-tests) preview)
  "Ask one further Decision about the current assignments or just PREVIEW."
  (let ((group (magic-route-audit-group routing :minimum minimum :tests tests :overrides overrides)))
    (if preview (magic-group-prepare group) (magic-group-run group))))

(cl-defun magic-route-reading (routing stage &key hole (minimum (or (plist-get routing :minimum) .5)) (policy (plist-get routing :policy)) overrides)
  "Turn one HOLE or the union for STAGE into a challengeable reading.
Use the same projections, original objects and identifiers. The union tests
absence anywhere in this stage. It cannot detect misplacement within it.
OVERRIDES is keyed by Hole, as for `magic-routed-inputs'."
  (let ((tasks nil) (included nil))
    (pcase-dolist (`(,name ,slot ,purpose) (plist-get routing :destinations))
      (when (and (equal stage name) (or (null hole) (equal hole slot)))
        (push (format "%s / %s: %s" name slot purpose) tasks)
        (dolist (row (magic-routed-rows routing name slot :minimum minimum :policy policy
                                       :overrides (cdr (assoc slot overrides))))
          (push (plist-get row :id) included))))
    (unless tasks (user-error "Unknown stage or Hole"))
    (magic-reading-select (list :purpose (string-join (nreverse tasks) "\n")
                                :rows (plist-get routing :rows))
                          (delete-dups included))))



(cl-defun magic-routed-rows (routing stage hole &key (minimum (or (plist-get routing :minimum) .5)) overrides (policy (plist-get routing :policy)))
  "Select matching original rows in source order without another inference.
POLICY takes a link and MINIMUM. Default to the original score.
OVERRIDES is an alist of (source-ID . t-or-nil) for this selection only."
  (magic-library--policy minimum nil)
  (unless (member (cons stage hole)
                  (mapcar (lambda (entry) (cons (car entry) (cadr entry))) (plist-get routing :destinations)))
    (user-error "Unknown stage or Hole"))
  (dolist (o overrides)
    (unless (and (memq (cdr o) '(t nil))
                 (seq-some (lambda (r) (equal (car o) (plist-get r :id))) (plist-get routing :rows)))
      (user-error "Invalid route override")))
  (cl-loop for link in (plist-get routing :links) for row = (plist-get link :row)
           for override = (assoc (plist-get row :id) overrides)
           when (and (equal stage (plist-get link :stage)) (equal hole (plist-get link :hole))
                     (cond (override (cdr override))
                           ((plist-get link :override) (cdr (plist-get link :override)))
                           (policy (funcall policy link minimum))
                           (t (>= (plist-get link :probability) minimum))))
           collect row))

(cl-defun magic-routed-inputs (routing stage &key (minimum (or (plist-get routing :minimum) .5)) overrides assemble (policy (plist-get routing :policy)))
  "Return a string-keyed alist suitable for `magic-library-prepare'.
OVERRIDES maps Hole names to override alists for `magic-routed-rows'.
ASSEMBLE receives HOLE and the retained rows and returns Text. The default
joins captured projections with two newlines. No material means no binding."
  (unless (assoc stage (plist-get routing :destinations)) (user-error "Unknown stage"))
  (dolist (o overrides)
    (unless (seq-some (lambda (d) (and (equal (car d) stage) (equal (cadr d) (car o))))
                      (plist-get routing :destinations))
      (user-error "Unknown override Hole")))
  (magic-library--stage "assemble selected inputs"
    (cl-loop for (name hole _) in (plist-get routing :destinations)
             when (equal stage name)
             append (let ((rows (magic-routed-rows routing name hole :minimum minimum :policy policy
                                                    :overrides (cdr (assoc hole overrides)))))
                      (when rows
                        (let ((text (if assemble (funcall assemble hole rows)
                                      (mapconcat (lambda (row) (plist-get row :text)) rows "\n\n"))))
                          (unless (stringp text) (user-error "Hole assembly must return Text"))
                          (list (cons hole text))))))))


(cl-defun magic-route-packet (routing stage &key (minimum (or (plist-get routing :minimum) .5)) overrides (policy (plist-get routing :policy)))
  "Serialize one copy of each selected source plus the ordered Hole assignments.
Empty assignments remain explicit. Source IDs refer to this capture only.
Use `magic-routed-inputs' instead for a different projection in every Hole."
  (let* ((reading (magic-route-reading routing stage :minimum minimum :policy policy :overrides overrides))
         (sources (magic-reading-rows reading))
         (assignments
          (cl-loop for (name hole purpose) in (plist-get routing :destinations)
                   when (equal stage name)
                   collect (let ((rows (magic-routed-rows routing name hole :minimum minimum :policy policy
                                                          :overrides (cdr (assoc hole overrides)))))
                             `((hole . ,hole) (purpose . ,purpose)
                               (sources . ,(vconcat (mapcar (lambda (r) (plist-get r :id)) rows))))))))
    (magic-json `((assignments . ,(vconcat assignments))
                  (evidence . ,(vconcat (cl-loop for row in sources
                                               collect `((id . ,(plist-get row :id))
                                                         (label . ,(plist-get row :label))
                                                         (text . ,(plist-get row :text))))))))))


;; This view changes the local interpretation, never the recorded answers.
(require 'magic-studio-value)
(require 'magic-studio-pause)
(declare-function magic-repl "magic-repl" (&optional new))
(declare-function magic-repl-set-objects "magic-repl" (objects))

(defvar-local magic-routing-result nil "Retained group for this view.")
(defvar-local magic-routing-minimum .5)
(defvar-local magic-routing-overrides nil "Local decisions keyed by link ID.")

(defvar-local magic-routing-policy nil "Active interpretation of recorded routing scores.")

(defun magic-current-routing (&optional buffer)
  "Return an independent snapshot of a viewer's assignments and policy.
From Lisp, choose a viewer when several are open. Share the observations."
  (let ((views (seq-filter (lambda (b) (buffer-local-value 'magic-routing-result b)) (buffer-list))))
    (with-current-buffer
        (or buffer (and magic-routing-result (current-buffer))
            (cond ((null views) (user-error "Open a routing first"))
                  ((cdr views) (completing-read "Routing: " (mapcar #'buffer-name views) nil t))
                  (t (car views))))
      (unless magic-routing-result (user-error "No routing in this buffer"))
      (map-merge 'plist magic-routing-result
                 (list :minimum magic-routing-minimum :policy magic-routing-policy
                       :links (cl-loop for link in (plist-get magic-routing-result :links)
                                       collect (map-merge 'plist link
                                                 (list :override
                                                       (copy-tree (assoc (plist-get link :id)
                                                                         magic-routing-overrides))))))))))

(defun magic-routing-reasons (link)
  "Return the independent grounds for including LINK in this view."
  (let ((note (assoc (plist-get link :id) magic-routing-overrides)))
    (cond (note (when (cdr note) '(manual)))
          ((eq magic-routing-policy #'magic-route-protect)
           (append (and (plist-get link :included) '(frozen-selection))
                   (seq-filter (lambda (key) (>= (magic-route-score link key) magic-routing-minimum))
                               '(contribution omission dependency exception))))
          (magic-routing-policy (when (funcall magic-routing-policy link magic-routing-minimum) '(policy)))
          ((>= (plist-get link :probability) magic-routing-minimum) '(original)))))

(defun magic-routing--active (link)
  (and (magic-routing-reasons link) t))

(defun magic-route-presentation (routing stage layout)
  "Present one effective STAGE as repeated, shared or union Text.
Repeated placement requires a value for every Hole."
  (pcase layout
    ('shared (magic-route-packet routing stage))
    ('union (magic-reading-text (magic-route-reading routing stage)))
    ('repeated (magic-template-render (magic-input-template (plist-get routing :destinations) stage)
                                      (magic-routed-inputs routing stage)))
    (_ (user-error "Choose repeated, shared or union"))))

(defun magic-reproject-routing (routing project &optional order)
  "Return a downstream projection of ROUTING in explicit source ID ORDER.
PROJECT receives the original row and returns Text. Nil preserves its Text.
The original decision and its inputs stay frozen. Use `magic-route-holes'
for a fresh assessment of a changed projection."
  (let* ((rows (plist-get routing :rows)) (ids (mapcar (lambda (r) (plist-get r :id)) rows))
         (index (make-hash-table :test 'equal)) (sequence (or order ids)))
    (unless (and (= (length sequence) (length ids))
                 (equal (sort (copy-sequence sequence) #'string<) (sort ids #'string<)))
      (user-error "Order must contain each source ID once"))
    (dolist (row rows)
      (let ((text (if project (funcall project row) (plist-get row :text))))
        (unless (stringp text) (user-error "Project each source to Text"))
        (puthash (plist-get row :id) (map-merge 'plist row (list :text text)) index)))
    (map-merge 'plist routing
               (list :projection-of (or (plist-get routing :projection-of) routing)
                     :rows (mapcar (lambda (id) (gethash id index)) sequence)
                     :links
                     (let ((groups (make-hash-table :test 'equal)))
                       (dolist (link (plist-get routing :links))
                         (let ((id (plist-get (plist-get link :row) :id)))
                           (push (map-merge 'plist link (list :row (gethash id index))) (gethash id groups))))
                       (cl-loop for id in sequence append (nreverse (gethash id groups))))))))

(defun magic-routing-move (direction)
  "Move this source up or down for all downstream Holes."
  (let* ((cell (magic-routing--cell))
         (row-id (plist-get (plist-get cell :row) :id))
         (ids (mapcar (lambda (r) (plist-get r :id)) (plist-get magic-routing-result :rows)))
         (at (cl-position row-id ids :test #'equal)) (to (+ at direction)))
    (unless (and (>= to 0) (< to (length ids))) (user-error "End of sources"))
    (cl-rotatef (nth at ids) (nth to ids))
    (setq magic-routing-result (magic-reproject-routing (magic-current-routing) nil ids))
    (magic-routing--render
     (seq-find (lambda (l) (equal (plist-get l :id) (plist-get cell :id)))
               (plist-get magic-routing-result :links)))))

(defun magic-routing-draft (name)
  "Draft an ordinary Lisp acquisition and placement function for new sources.
No execution. The draft includes criteria, never the transient source IDs."
  (interactive (list (read-string "Function name: " "my-reading" 'no-history)))
  (unless (string-match-p "\\`[[:alpha:]][[:alnum:]-]*\\'" name) (user-error "Choose a Lisp name"))
  (let* ((r (magic-current-routing)) (stage (plist-get (magic-routing--cell) :stage))
         (limit magic-routing-minimum)
         (form
          `(defun ,(intern name) (acquire project order layout)
             (let* ((objects (funcall acquire))
                    (routing (magic-route-holes objects ',(plist-get r :destinations)))
                    (reading ,(if (plist-get r :tests)
                                  `(magic-audit-routes routing :minimum ,(plist-get r :frozen-minimum)
                                                       :tests ',(plist-get r :tests))
                                'routing))
                    (placed (magic-reproject-routing reading project order)))
               (magic-route-presentation
                (map-merge 'plist placed (list :minimum ,limit :policy ',magic-routing-policy))
                ,stage layout))))
         (view (generate-new-buffer "*Magic routing draft*"))
         (print-length nil) (print-level nil) (print-quoted t))
    (when (and magic-routing-policy (not (symbolp magic-routing-policy)))
      (kill-buffer view) (user-error "Name the policy before drafting"))
    (pop-to-buffer-same-window view)
    (emacs-lisp-mode)
    (setq-local buffer-auto-save-file-name nil)
    (insert ";;; -*- lexical-binding: t; -*-\n(require 'magic-routing)\n\n"
            ";; ACQUIRE supplies fresh objects. PROJECT maps a row to Text or is nil.\n"
            ";; ORDER is a fresh permutation of IDs or nil. LAYOUT is shared, union or repeated.\n"
            ";; Review before running. Manual exceptions belong to the old evidence.\n"
            (pp-to-string form))
    (goto-char 1)
    view))


(defun magic-routing-placement (layout)
  "Inspect an alternative placement for the entire stage at point locally."
  (interactive (list (intern (completing-read "Placement: " '("repeated" "shared" "union") nil t))))
  (let* ((stage (plist-get (magic-routing--cell) :stage))
         (text (magic-route-presentation (magic-current-routing) stage layout)))
    (magic-studio-value-open (format "%s / %s / %d characters" stage layout (length text)) text)))


(defun magic-routing--cell ()
  (or (get-text-property (point) 'magic-route)
      (user-error "Use TAB to select a score")))

(defun magic-routing--render (&optional focus)
  (magic-library--stage "show routed inputs"
    (let* ((inhibit-read-only t)
           (items (plist-get magic-routing-result :destinations))
           (links (plist-get magic-routing-result :links))
           (cols (length items)) (index (make-hash-table :test 'eq))
           (totals (make-vector cols 0)) first target)
      (dolist (link links)
        (push link (gethash (plist-get link :row) index)))
      (erase-buffer)
      (insert (propertize "Where does each passage go?" 'face 'bold)
              (format "\n%s · include at %.0f%% · %d manual\n\n"
                      (plist-get magic-routing-result :summary)
                      (* 100 magic-routing-minimum) (length magic-routing-overrides)))
      (insert "M-up/down order · p placement · w draft a reusable procedure\n")
      (when (plist-get magic-routing-result :tests)
        (insert (format "Scores shown are original. Audit at %.0f%% · ? shows each test · c opens context\n\n"
                        (* 100 (plist-get magic-routing-result :frozen-minimum)))))
      (cl-loop for (stage hole test) in items for n from 1 do
               (insert (propertize (format "%d   %s → %s\n" n stage hole) 'face 'bold)
                       "    " test "\n\n"))
      (dotimes (i cols) (insert (format "  Use %-4d" (1+ i))))
      (insert "  Original passage\n")
      (dolist (row (plist-get magic-routing-result :rows))
        (cl-loop for link in (reverse (gethash row index)) for n from 0
                 for id = (plist-get link :id) for used = (magic-routing--active link)
                 for manual = (assoc id magic-routing-overrides)
                 do (when used (cl-incf (aref totals n)))
                    (unless first (setq first (point)))
                    (when (eq focus link) (setq target (point)))
                    (insert (propertize (format "%s%s%3.0f%%   " (if used "+" "·")
                                                (if manual "*" " ") (* 100 (plist-get link :probability)))
                                        'magic-route link 'face (cond (manual 'warning)
                                                                      (used 'success) (t 'shadow))
                                        'help-echo (format "%s → %s  %.5f" (plist-get link :stage)
                                                           (plist-get link :hole) (plist-get link :probability)))))
        (insert "  " (string-clean-whitespace (plist-get row :label)) "\n"))
      (insert "\n")
      (dotimes (i cols) (insert (format "%5d    " (aref totals i))))
      (insert "  passages included\n\n+ included    · omitted    * manual choice    i inspect assembled Text\n")
      (goto-char (or target first (point-min))))))

(defun magic-routing-step (&optional backward)
  "Move between scores in reading order."
  (interactive)
  (let* ((step (if backward #'previous-single-property-change #'next-single-property-change))
         (at (point)) (end (if backward (point-min) (point-max))))
    (while (progn
             (setq at (funcall step at 'magic-route nil end))
             (when (= at end) (setq at (if backward (point-max) (point-min))))
             (not (get-text-property at 'magic-route))))
    (goto-char at)))

(defun magic-routing-set (action)
  "Include, exclude or reset this particular passage for this particular use."
  (let* ((link (magic-routing--cell)) (id (plist-get link :id)))
    (setq magic-routing-overrides (assoc-delete-all id magic-routing-overrides))
    (unless (eq action 'reset) (push (cons id action) magic-routing-overrides))
    (magic-routing--render link)))

(defun magic-routing-cutoff (minimum)
  "Reapply MINIMUM to all automatic cells locally."
  (interactive (list (read-number "Minimum probability (0 to 1): " magic-routing-minimum)))
  (magic-library--policy minimum nil)
  (setq magic-routing-minimum minimum)
  (magic-routing--render (get-text-property (point) 'magic-route)))

(defun magic-routing-selection ()
  "Return selected source rows for the Hole at point in source order."
  (let* ((cell (magic-routing--cell))
         (stage (plist-get cell :stage)) (hole (plist-get cell :hole)))
    (cl-loop for link in (plist-get magic-routing-result :links)
             when (and (equal stage (plist-get link :stage)) (equal hole (plist-get link :hole))
                       (magic-routing--active link))
             collect (plist-get link :row))))

(defun magic-routing-inspect ()
  "Show the exact default concatenation for this Hole."
  (interactive)
  (let ((rows (magic-routing-selection)) (c (magic-routing--cell)))
    (unless rows (user-error "Nothing selected. Leave this Hole unbound"))
    (magic-studio-value-open (format "%s / %s" (plist-get c :stage) (plist-get c :hole))
                             (mapconcat (lambda (r) (plist-get r :text)) rows "\n\n"))))

(defun magic-routing-bind ()
  "Pass the selected originals to the prompt REPL, without inference."
  (interactive)
  (let ((objects (mapcar (lambda (r) (plist-get r :object)) (magic-routing-selection))))
    (unless (and objects (cl-every #'magic-object-p objects)) (user-error "Select original Emacs objects"))
    (require 'magic-repl)
    (magic-repl)
    (magic-repl-set-objects objects)))

(defun magic-routing-audit ()
  "Review a grouped audit for the current routing. Open a separate view."
  (interactive)
  (when (plist-get magic-routing-result :projection-of)
    (user-error "Audit the original observations before changing presentation"))
  (when (plist-get magic-routing-result :tests)
    (user-error "Audit the original routing again to change the baseline"))
  (let ((cutoff magic-routing-minimum))
    (magic-show-routes
     (magic-studio-pause nil
       (magic-audit-routes magic-routing-result :minimum cutoff :overrides magic-routing-overrides))
     cutoff)))

(defun magic-routing-detail ()
  "Show how each independent question scored for this source and Hole."
  (interactive)
  (let ((link (magic-routing--cell)))
    (magic-studio-value-open
     (format "%s / %s" (plist-get link :stage) (plist-get link :hole))
     (concat (plist-get (plist-get link :row) :label) "\n\n"
             (format "Original %.1f%% · cutoff %.1f%%\n%s\nPolicy %s\n\n"
                     (* 100 (plist-get link :probability)) (* 100 magic-routing-minimum)
                     (if-let* ((reasons (magic-routing-reasons link)))
                         (concat "Included by " (mapconcat #'symbol-name reasons ", "))
                       (if (assoc (plist-get link :id) magic-routing-overrides)
                           "Excluded manually" "No inclusion condition passed"))
                     (or magic-routing-policy 'original-score))
             (mapconcat (lambda (item)
                          (format "%s  %.1f%%\n%s" (car item)
                                  (* 100 (magic-route-score link (car item))) (cdr item)))
                        (plist-get magic-routing-result :tests) "\n\n")))))

(defun magic-routing-context ()
  "Open the live selection in the context editor for omission challenges."
  (interactive)
  (let* ((cell (magic-routing--cell))
         (reading (magic-route-reading magic-routing-result (plist-get cell :stage)
                                       :hole (plist-get cell :hole))))
    (magic-compose-context
     (magic-reading-select reading (mapcar (lambda (r) (plist-get r :id))
                                           (magic-routing-selection))))))

(defun magic-routing-edit ()
  "Edit the criterion at point, review a fresh Decision and open another view.
Reuse the captured projections. The original view and overrides stay intact."
  (interactive)
  (let* ((cell (magic-routing--cell))
         (destinations (copy-tree (plist-get magic-routing-result :destinations)))
         (item (seq-find (lambda (d) (and (equal (car d) (plist-get cell :stage))
                                          (equal (cadr d) (plist-get cell :hole)))) destinations))
         (rows (plist-get magic-routing-result :rows)))
    (setf (nth 2 item) (read-string "Needed information: " (nth 2 item) 'no-history))
    (let ((result (magic-studio-pause nil
                    (magic-route-holes rows destinations :describe (lambda (r) (plist-get r :label))
                                       :text (lambda (r) (plist-get r :text))))))
      (dolist (r (plist-get result :rows))
        (setf (plist-get r :object) (plist-get (plist-get r :object) :object)))
      (magic-show-routes result magic-routing-minimum))))

(defvar-keymap magic-routing-mode-map
  "TAB" #'magic-routing-step "<backtab>" (lambda () (interactive) (magic-routing-step t))
  "+" (lambda () (interactive) (magic-routing-set t))
  "-" (lambda () (interactive) (magic-routing-set nil))
  "u" (lambda () (interactive) (magic-routing-set 'reset))
  "t" #'magic-routing-cutoff "i" #'magic-routing-inspect "b" #'magic-routing-bind
  "M-<up>" (lambda () (interactive) (magic-routing-move -1))
  "M-<down>" (lambda () (interactive) (magic-routing-move 1))
  "w" #'magic-routing-draft
  "p" #'magic-routing-placement
  "a" #'magic-routing-audit "?" #'magic-routing-detail "c" #'magic-routing-context
  "e" #'magic-routing-edit
  "RET" (lambda () (interactive)
          (let ((obj (plist-get (plist-get (magic-routing--cell) :row) :object)))
            (unless (magic-object-p obj) (user-error "This entry has no Emacs source"))
            (magic-object-visit obj)))
  "v" (lambda () (interactive)
        (let ((row (plist-get (magic-routing--cell) :row)))
          (magic-studio-value-open (plist-get row :label) (plist-get row :text)))))

(define-derived-mode magic-routing-mode special-mode "Magic inputs"
  "Review a Decision across several Holes. Only a and e request fresh inference."
  (setq-local header-line-format
              " TAB move  +/− choose  u reset  t cutoff  RET visit  b REPL  e edit  a audit  ? why  c context  p placement")
  (buffer-disable-undo))

(defun magic-show-routes (routing &optional minimum)
  "Open ROUTING at MINIMUM, keeping the original answer unchanged."
  (unless (and (eq (plist-get routing :kind) 'routes) (plist-get routing :decision))
    (user-error "Supply a completed routing Decision"))
  (setq minimum (or minimum (plist-get routing :minimum) .5))
  (magic-library--policy minimum nil)
  (let ((view (generate-new-buffer "*Magic inputs*")))
    (with-current-buffer view
      (magic-routing-mode)
      (setq magic-routing-result routing magic-routing-minimum minimum
            magic-routing-policy (if (plist-member routing :policy) (plist-get routing :policy)
                                   (and (equal (plist-get routing :tests) magic-routing-tests)
                                        #'magic-route-protect))
            magic-routing-overrides (cl-loop for l in (plist-get routing :links)
                                             when (plist-get l :override) collect (plist-get l :override)))
      (magic-routing--render))
    (save-current-buffer (pop-to-buffer view))
    view))

(defun magic-routing-example-group (&optional programming-file)
  "Prepare two readings without dispatch. PROGRAMMING-FILE can be a prior edition."
  (magic-routing-group
   (cl-loop for file in (or (cl-remove-if-not
                             #'file-readable-p
                             (list (expand-file-name "../docs/PAUSE.md" magic-library-directory)
                                   (or programming-file
                                       (expand-file-name "../docs/PROGRAMMING.md" magic-library-directory))))
                            (list (expand-file-name "../README.md" magic-library-directory)))
            append (magic-buffer-sections (find-file-noselect file)))
   '(("operator" "text" "How to cancel an unsent invocation, and how to withdraw delivery after handoff.")
     ("maintainer" "text" "What must be measured and what counts against the local call budget when a call is stopped?"))))

;;;###autoload
(defun magic-try-routing ()
  "Review one Decision over two guides, then explore both readings locally."
  (interactive)
  (let ((group (magic-routing-example-group)))
    (magic-show-routes (magic-studio-pause nil (magic-group-run group)))))


(provide 'magic-routing)
;;; magic-routing.el ends here
