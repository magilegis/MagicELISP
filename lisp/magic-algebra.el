;;; magic-algebra.el --- Reusable judgments on collections -*- lexical-binding:t -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

(require 'magic-distinctions)
(require 'magic-conventions)
(require 'magic-proof)

(magic-defatom magic-residual-claims :tier "generation" :system "residual_system" :template "residual")

(defconst magic-contribution-labels
  '(("new" . "A material proposition not established by the baseline.")
    ("refines" . "Adds precision, a qualification or a boundary to an existing proposition.")
    ("corrects" . "Explicitly replaces an earlier assertion with a correction.")
    ("conflicts" . "Incompatible claims with no established resolution.")
    ("supports" . "Adds independent evidence for an existing assertion.")
    ("repeats" . "Restates information already established.")
    ("irrelevant" . "Outside the purpose.")
    ("unclear" . "Insufficient evidence to decide.")))

(cl-defun magic-contribution (purpose known candidates &key describe text preview record)
  "Classify each candidate's principal contribution relative to KNOWN.
Use `magic-subtract' for separate claims within one mixed passage."
  (magic-relate (concat "Choose the principal contribution of the right item relative to the left baseline. Do not equate contradiction with correction. " purpose)
                (list known) candidates :labels magic-contribution-labels
                :describe-right describe :text-right text :preview preview :record record))

(cl-defun magic-contributed (report labels &key (minimum .5))
  "Select original candidates in REPORT locally, respecting manual judgments."
  (mapcar (lambda (link) (plist-get (plist-get link :right) :object))
          (magic-reviewed-links report labels :minimum minimum)))

(defun magic-common-ground (report &optional minimum)
  "Return items judged to repeat or independently corroborate the baseline."
  (magic-contributed report '("repeats" "supports") :minimum (or minimum .5)))

(defun magic-contradictions (report &optional minimum)
  "Return unresolved conflicts, keeping explicit corrections separate."
  (magic-contributed report '("conflicts") :minimum (or minimum .5)))

(defun magic-refinements (report &optional minimum)
  "Return candidates adding precision or qualifications."
  (magic-contributed report '("refines") :minimum (or minimum .5)))

(cl-defun magic-subtract (incoming known &key (purpose "Identify material contributions.")
                                   (mode 'extract) (minimum .5) preview record)
  "Account for KNOWN when reading INCOMING. No automatic knowledge updates.
MODE extract keeps original objects and one Decision per candidate in
a group. MODE generate returns grounded incremental claims from mixed text.
RECORD is a native Decision for extract or a generation record for generate."
  (magic-library--policy minimum nil)
  (when (bufferp known) (setq known (magic-objects-buffer known)))
  (let ((sources (cond ((eq mode 'generate) (magic-semantic--sources incoming))
                       ((or (stringp incoming) (bufferp incoming) (magic-object-p incoming))
                        (list incoming))
                       (t incoming))))
    (pcase mode
      ('extract
       (let ((out (magic-contribution purpose known sources :preview preview :record record)))
         (if preview out
           (append out (list :objects (magic-contributed out '("new" "refines") :minimum minimum)
                             :review (magic-contributed out '("corrects" "conflicts" "unclear") :minimum minimum))))))
      ('generate
       (let ((rows (magic-semantic--indexed sources))
             (base (magic-spans--body (magic-semantic--check known))))
         (magic-semantic--read
          'magic-residual-claims
          (list (cons "purpose" purpose) (cons "known" base) (cons "incoming" (magic-library--evidence rows)))
          preview record
          (lambda (answer)
            (mapc #'magic-semantic--check sources)
            (magic-semantic--check known)
            (append (magic-evidence--anchors answer rows '("new" "refines" "corrects" "conflicts" "supports" "unclear"))
                    (list :sources rows :known known))))))
      (_ (user-error "Choose extract or generate")))))

(defconst magic-preservation-labels
  '(("preserved" . "The proposition, source and force remain intact.")
    ("weakened" . "Its force or scope has diminished.")
    ("strengthened" . "The revision goes beyond the original commitment or certainty.")
    ("qualified" . "A specific condition, reservation or exception was added.")
    ("contradicted" . "The revised material asserts an incompatible proposition.")
    ("omitted" . "No counterpart remains in the supplied revision.")
    ("unclear" . "Cannot establish what became of this proposition.")))

(cl-defun magic-check-claims-preserved (claims revision &key text preview record)
  "Compare every original claim with REVISION in a single fixed panel.
Accept `magic-decompose' findings, original Texts or a custom TEXT projector.
Retain each original independently, even when quotations coincide."
  (magic-relate "For each left claim, what became of it in the entire right revision? Use the actual source wording over an unsupported interpretation."
                claims (list revision) :labels magic-preservation-labels :preview preview :record record
                :text-left (or text (lambda (c)
                                      (if (and (listp c) (plist-get c :finding))
                                          (concat "Quoted wording: " (plist-get c :quote)
                                                  "\nClaim: " (plist-get c :finding))
                                        (magic-spans--body (magic-semantic--check c)))))))

(defun magic-preservation-review (panel alignment revision)
  "Cross-check original claim judgments against wording and ALIGNMENT.
Return one row per original, even if re-extraction failed. A lost
quotation is a reason for review, not proof of semantic omission."
  (let ((text (magic-spans--body (magic-semantic--check revision)))
        (by-id (make-hash-table :test #'equal)))
    (dolist (group (plist-get alignment :groups))
      (dolist (left (plist-get group :left))
        (puthash (plist-get left :id) group by-id)))
    (cl-loop for link in (plist-get panel :links)
             for row = (plist-get link :left)
             for claim = (plist-get row :object)
             for quote = (and (listp claim) (plist-get claim :quote))
             for group = (gethash (plist-get row :id) by-id)
             for verdict = (or (plist-get link :manual) (plist-get link :winner))
             for reasons = (delq nil
                                 (list (unless (equal verdict "preserved") 'changed-or-unclear)
                                       (when (and quote (not (string-search quote text))) 'wording-changed)
                                       (unless group 'unaligned)
                                       (when (and group (not (eq (plist-get group :kind) :pair)))
                                         (plist-get group :kind))))
             collect (list :claim claim :judgment link :alignment group :review reasons))))

(defun magic-remainder (policy &optional minimum conflicts)
  "Return the original unmet or disputed requirements of a `magic-cover' policy."
  (cl-loop for item in (magic-coverage-plan policy :minimum (or minimum .5) :conflicts conflicts)
           unless (eq (plist-get item :status) 'ready)
           collect (plist-get (plist-get item :claim) :object)))

(cl-defun magic-discover-and-measure (purpose examples &key targets describe text preview)
  "Discover tests, then measure TARGETS, defaulting to the EXAMPLES.
Without distinct targets this is exploratory, not a held-out evaluation."
  (let ((result (magic-discover-dimensions purpose examples :describe describe :text text :preview preview)))
    (if (or preview (not (plist-get result :dimensions))) result
      (list :discovery result :measurement
            (magic-measure-dimensions result (or targets examples) :describe describe :text text)))))

(cl-defun magic-reconcile-claims (purpose check revision &key preview records)
  "Keep CHECK's original panel, re-extract from REVISION and align both.
A separate evidence check uses the original sources. No edit is applied.
RECORDS supplies :panel and :audit Decisions plus :decomposition and
:alignment generation records. Replay never falls back to live calls."
  (unless (plist-get check :findings) (user-error "Supply an original decomposition"))
  (when (bufferp revision) (setq revision (magic-objects-buffer revision)))
  (let* ((original (plist-get check :findings))
         (sources (mapcar (lambda (r) (plist-get r :object)) (plist-get (plist-get check :audit) :right)))
         (panel (progn
                  (when (and records (not preview)
                             (not (and (plist-get records :panel) (plist-get records :decomposition)
                                       (or (not sources) (plist-get records :audit)))))
                    (user-error "Incomplete claim replay"))
                  (magic-check-claims-preserved original revision :preview preview
                                                :record (plist-get records :panel)))))
    (if preview panel
      (let* ((decomposition (plist-get records :decomposition))
             (fresh (if sources (magic-check-claims purpose revision sources :record decomposition
                                                     :decision (plist-get records :audit))
                      (magic-decompose purpose revision :record decomposition)))
             (current (plist-get fresh :findings))
             (alignment (when current
                          (when (and records (not (plist-get records :alignment)))
                            (user-error "Missing alignment record"))
                          (condition-case err
                              (magic-correspond purpose original current :record (plist-get records :alignment)
                                                :text (lambda (c) (plist-get c :finding)))
                            (user-error (list :status :invalid :reason (error-message-string err)))))))
        (list :original check :panel panel :fresh fresh :alignment alignment
              :comparison (magic-preservation-review panel alignment revision)
              :additions (seq-filter (lambda (group) (eq (plist-get group :kind) :new))
                                     (plist-get alignment :groups))
              :status (if (and (eq (plist-get check :status) :ok) (eq (plist-get fresh :status) :ok)
                               (eq (plist-get alignment :status) :ok))
                          :review :incomplete))))))

(cl-defun magic-boundaries (purpose items &key describe text preview record)
  "Judge adjacent gaps, showing the entire ordered sequence once."
  (let* ((rows (magic-collections--rows items "s" describe text))
         (options '(("continue" . "The same undertaking continues.")
                    ("shift" . "A new undertaking begins.")
                    ("return" . "A subject from before the preceding item is resumed.")
                    ("unclear" . "The boundary is ambiguous.")))
         gaps questions)
    (cl-loop for (a b) on rows while b for i from 1
             for id = (format "gap%d" i) do
             (push (list :id id :index i :previous a :following b) gaps)
             (push (cons id (magic-decision-choice
                             (format "In source ID order, classify the gap after %s and before %s. Use earlier items to detect a return. %s"
                                     (plist-get a :id) (plist-get b :id) purpose)
                             (if (= i 1) (assoc-delete-all "return" (copy-sequence options)) options))) questions))
    (setq questions (nreverse questions))
    (let ((group (list :kind 'classify :items rows :rows (nreverse gaps)
                       :context (and questions (list (cons "questions" (magic-json questions))
                                                     (cons "evidence" (magic-library--evidence rows)))))))
      (cond ((null questions) (append group (list :status :no-gaps)))
            (preview (magic-group-prepare group))
            (record (magic-group-answer group record))
            (t (magic-group-run group))))))

(cl-defun magic-segments (report &key (minimum .5) (min-length 1))
  "Split REPORT locally. Keep short tails with the preceding segment."
  (magic-library--policy minimum nil)
  (unless (and (integerp min-length) (> min-length 0)) (user-error "Use a positive length"))
  (let* ((objects (mapcar (lambda (row) (plist-get row :object)) (plist-get report :items)))
         (n (length objects)) (start 0) cuts)
    (dolist (gap (plist-get report :rows))
      (let ((at (plist-get gap :index)) (dist (plist-get gap :distribution)))
        (when (and (>= (- at start) min-length) (>= (- n at) min-length)
                   (>= (+ (or (cdr (assoc "return" dist)) 0) (cdr (assoc "shift" dist))) minimum))
          (push (seq-subseq objects start at) cuts)
          (setq start at))))
    (nreverse (cons (nthcdr start objects) cuts))))

(cl-defun magic-segment (items purpose &key describe text preview record (minimum .5) (min-length 1))
  "Return ordered segments and retained boundary judgments."
  (magic-library--policy minimum nil)
  (unless (and (integerp min-length) (> min-length 0)) (user-error "Use a positive length"))
  (let ((report (magic-boundaries purpose items :describe describe :text text :preview preview :record record)))
    (if preview report
      (append report (list :segments (magic-segments report :minimum minimum :min-length min-length))))))

(defun magic-algebra--compare (query rows labels ordered preview record)
  ;; Reuse each projection. The two sides have disjoint wire IDs even
  ;; when the same object occurs several times in the input sequence.
  (let* ((side (lambda (prefix)
                 (cl-loop for row in rows for i from 1
                          collect (map-merge 'plist row
                                             (list :index i :id (format "%s%04d" prefix i))))))
         (group (magic-relation--group
                 query (funcall side "l") (funcall side "r") labels nil
                 (and ordered (lambda (a b) (< (plist-get a :index) (plist-get b :index)))))))
    (cond ((eq (plist-get group :status) :no-pairs) group)
          (preview (magic-group-prepare group))
          (record (magic-group-answer group record))
          (t (magic-group-run group)))))

(cl-defun magic-representatives (purpose objects &key (limit 3) budget cost describe text preview record)
  "Select by marginal coverage of the original collection.
Use `magic-cover' on :relation with the returned :labels to change policy."
  (magic-library--policy 0 limit)
  (when (and budget (not (and (numberp budget) (>= budget 0)))) (user-error "Invalid budget"))
  (let ((report (magic-algebra--compare
                 (concat "How well does the right example represent the distinctive content of the left? " purpose)
                 (magic-collections--rows objects "s" describe text)
                 '(("represents" . "Represents the essential distinction, including an identical example.")
                   ("different" . "Material differences would be lost.")
                   ("unclear" . "Not enough evidence.")) nil preview record)))
    (if preview report
      (magic-cover report :labels '("represents") :limit limit :budget budget :cost (or cost (lambda (_) 1))))))

(cl-defun magic-bind (requirements objects &key describe text preview record eligible (minimum .5))
  "Resolve named REQUIREMENTS against actual OBJECTS without invoking them.
Each requirement is a (NAME . DESCRIPTION) pair. Keep competing sources."
  (magic-library--policy minimum nil)
  (unless (and (cl-every (lambda (req) (and (car req) (stringp (cdr req)))) requirements)
               (length= requirements (length (delete-dups (mapcar #'car requirements)))))
    (user-error "Supply unique named requirements and Text descriptions"))
  (let ((report (magic-relate "Does the right object supply the particular role on the left?"
                              requirements objects :text-left #'cdr :describe-left (lambda (p) (format "%s" (car p)))
                              :text-right text :describe-right describe :preview preview :record record
                              :eligible eligible
                              :labels '(("fits" . "Can supply this precise role.")
                                        ("other" . "A different role or unsuitable source.")
                                        ("unclear" . "Insufficient evidence.")))))
    (if preview report (magic-bindings report minimum))))

(defun magic-bindings (report &optional minimum)
  "Resolve unambiguous bindings from REPORT without further inference."
  (magic-library--policy (or minimum .5) nil)
  (let (bindings unresolved)
    (dolist (row (plist-get report :left))
      (let* ((req (plist-get row :object))
             (options (magic-neighbours report req :labels '("fits") :minimum (or minimum .5))))
        (if (length= options 1) (push (cons (car req) (plist-get (car options) :object)) bindings)
          (push (list :name (car req) :alternatives options
                      :status (if options :ambiguous :unresolved)) unresolved))))
    (list :bindings (nreverse bindings) :unresolved (nreverse unresolved) :relation report)))

(cl-defun magic-select-function (purpose methods &key preview record report)
  "Choose a function or nil from (DESCRIPTION . FUNCTION) pairs.
With REPORT, return the whole choice including :function. Do not invoke."
  (unless (cl-every (lambda (m) (and (stringp (car m)) (functionp (cdr m)))) methods)
    (user-error "Provide described callable methods"))
  (let ((group (magic-library-group 'choose purpose methods :describe #'car :text #'car)))
    (if preview (magic-group-prepare group)
      (let ((result (if record (magic-group-answer group record) (magic-group-run group))))
        (let ((fn (cdr (magic-chosen-object result))))
          (if report (append result (list :function fn)) fn))))))

(cl-defun magic-make-predicate (assessment &key (minimum .5) unknown)
  "Return a local predicate over the actual objects in a retained assessment.
By default signal for unassessed objects. UNKNOWN may supply a fallback."
  (magic-library--policy minimum nil)
  (unless (eq (plist-get assessment :kind) 'assess) (user-error "Use a retained assessment"))
  (let ((table (make-hash-table :test #'eq)))
    (dolist (r (plist-get assessment :rows))
      (let ((key (plist-get r :object)) (score (plist-get r :probability)))
        (unless (numberp score) (user-error "Missing assessment"))
        (when (and (gethash key table) (/= score (gethash key table)))
          (user-error "Conflicting scores for one object"))
        (puthash key score table)))
    (lambda (obj)
      (let ((score (gethash obj table)))
        (cond (score (>= score minimum)) (unknown (funcall unknown obj))
              (t (user-error "Object was not assessed")))))))

(defun magic-projection (fields)
  "Make a Text projector from (NAME . READER) pairs.
Only the supplied readers run. Nil values are explicitly unavailable."
  (unless (and fields (cl-every (lambda (p) (and (stringp (car p)) (functionp (cdr p)))) fields)
               (= (length fields) (length (delete-dups (mapcar #'car fields)))))
    (user-error "Give distinct names to callable readers"))
  (lambda (object)
    (magic-json (cl-loop for (name . read) in fields
                         collect (cons name (magic-library--stage "project named property"
                                               (funcall read object)))))))

(cl-defun magic-order (objects purpose &key describe text preview record (minimum .5))
  "Compare each unordered pair once. Report unresolved dependency cycles.
Use `magic-ordered' to change the policy locally, including after review."
  (magic-library--policy minimum nil)
  (let* ((rows (magic-collections--rows objects "s" describe text))
         (labels '(("before" . "The left item should precede the right.")
                   ("after" . "The right item should precede the left.")
                   ("either" . "Either order works.")
                   ("unclear" . "The evidence is insufficient.")))
         (report (magic-algebra--compare
                  (concat "Which item should come first? Ignore input order. " purpose)
                  rows labels t preview record)))
    (if preview report (magic-ordered report minimum))))

(defun magic-ordered (report &optional minimum)
  "Use stable topological order on the retained comparisons, or report a cycle."
  (setq minimum (or minimum .5))
  (magic-library--policy minimum nil)
  (let ((rows (plist-get report :left)) edges)
    (dolist (link (plist-get report :links))
      (let* ((note (plist-get link :manual)) (winner (or note (plist-get link :winner)))
             (x (plist-get (plist-get link :left) :id))
             (y (format "l%04d" (plist-get (plist-get link :right) :index))))
        (when (and (member winner '("before" "after"))
                   (or note (>= (magic-relation-mass link (list winner)) minimum)))
          (when (equal winner "after") (cl-rotatef x y))
          (push (list :before x :after y :link link) edges))))
    (append (list :relation report :edges edges)
            (condition-case err
                (list :status :ok :objects
                      (mapcar (lambda (r) (plist-get r :object)) (magic-argument-order rows edges)))
              (user-error (list :status :cycle :reason (error-message-string err)))))))


(cl-defun magic-compose-functions (purpose methods &key steps preview record (minimum .5))
  "Bind an ordered list of STEPS to trusted unary METHODS and return a plan.
STEPS is an alist of names and descriptions. Omitting it requests one
method. When all steps resolve, :function holds a callable pipeline.
Inspect :steps before invocation. Callers own type and effect checks."
  (unless (and (stringp purpose) (not (string-blank-p purpose))
               (cl-every (lambda (m) (and (stringp (car m)) (functionp (cdr m)))) methods))
    (user-error "Supply a purpose and described methods"))
  (let* ((roles (if steps
                    (mapcar (lambda (step) (cons (car step)
                                                 (format "Goal: %s\nRequired step: %s" purpose (cdr step)))) steps)
                  (list (cons 'result purpose))))
         (bound (magic-bind roles methods :describe #'car :text #'car
                            :preview preview :record record :minimum minimum)))
    (if preview bound
      (let* ((resolved (plist-get bound :bindings))
             (pipeline (mapcar #'cddr resolved)))
        (append bound
                (list :steps resolved :status (if (plist-get bound :unresolved) :incomplete :ready)
                      :function (unless (plist-get bound :unresolved)
                                  (lambda (input)
                                    (dolist (fn pipeline input) (setq input (funcall fn input)))))))))))

(cl-defun magic-discover-projection (objective hypotheses failures operations
                                              &key describe text preview (question objective))
  "Suggest and prioritize observations without acquiring any values.
The resulting :readers are candidates for review. A file reader alone
does not implement every measurement that uses that file."
  (let* ((plan (magic-propose-observables objective hypotheses failures operations
                                         :describe describe :text text :preview preview))
         (observations (and (not preview) (plist-get plan :observations))))
    (if (not observations) plan
      (let* ((result (magic-request-evidence question observations :text (lambda (r) (plist-get r :text))))
             (requested (plist-get result :requested)))
        (list :plan plan :assessment result
              :readers (delete-dups (delq nil (mapcar (lambda (r) (plist-get r :operation)) requested)))
              :missing (seq-remove (lambda (r) (plist-get r :operation)) requested))))))

(cl-defun magic-read-contributions (purpose objects &key (minimum .5) preview)
  "Use the first object as a baseline. Inspect incremental claims in the rest.
First assess principal contributions, then extract new information from
selected passages and check each claim against its actual source. Keep
weak judgments and competing accounts visible. Never update the baseline."
  (let* ((sources (magic-semantic--sources objects))
         (initial (magic-subtract (cdr sources) (car sources) :purpose purpose
                                  :minimum minimum :preview preview)))
    (if preview initial
      (let* ((selected (plist-get initial :objects))
             (details (when selected (magic-subtract selected (car sources) :purpose purpose :mode 'generate)))
             (findings (plist-get details :findings))
             (audit
              (when findings
                (magic-relate
                 (concat "Does the supplied source support this reading with all qualifications? " purpose)
                 findings (plist-get details :sources)
                 :text-right (lambda (r) (plist-get r :text))
                 :text-left (lambda (claim) (plist-get claim :finding))
                 :eligible (lambda (a b)
                             (eq (plist-get (plist-get a :object) :source) (plist-get b :object)))
                 :labels '(("supported" . "This reading is supported without added commitments.")
                           ("stronger" . "The reading overstates the quoted source.")
                           ("conflict" . "This reading contradicts the source.")
                           ("unclear" . "The source alone cannot establish the reading."))))))
        (list :status (cond ((null selected) :no-selection) ((null findings) (plist-get details :status))
                            ((plist-get details :rejected) :partial) (t :review))
              :contribution initial :residual details :audit audit)))))


(magic-library-register
 'algebra
 '((magic-residual-claims . "Extract incremental claims anchored in incoming text."))
 '((magic-boundaries "Detect topic changes and returns in source order." "purpose items" () "purpose" procedure)
   (magic-representatives "Select complementary examples by marginal coverage." "purpose objects" () "purpose" procedure)
   (magic-read-contributions "Assess contributions, extract claims and audit them against their own sources."
                             "purpose objects" ("residual" "residual_system") "purpose")
   (magic-discover-and-measure "Discover distinctions and measure a collection."
                               "purpose examples" ("axes" "axes_system") "purpose")))

(provide 'magic-algebra)
;;; magic-algebra.el ends here
