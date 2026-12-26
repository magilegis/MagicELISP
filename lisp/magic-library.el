;;; magic-library.el --- Ask, compare, choose and revise in Emacs -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Ordinary Atoms plus Lisp over native Decisions.  Nothing here installs
;; a provider, saves answers, visits a target or changes a source buffer.

;;; Code:
(require 'map)
(require 'magic-decisions)
(require 'magic-objects)
(require 'magic-studio-prepared)

(defun magic-library--source-directory ()
  "Return the directory of this Magic source file."
  (file-name-directory
   (or load-file-name buffer-file-name
       (and (fboundp 'locate-library) (locate-library "magic-library"))
       default-directory)))

(defun magic-library--default-directory ()
  "Find the library directory for checkout or flattened package layouts."
  (let* ((here (magic-library--source-directory))
         (candidates (list (expand-file-name "library/" here)
                           (expand-file-name "../library/" here))))
    (or (cl-find-if (lambda (dir)
                      (file-directory-p (expand-file-name "templates" dir)))
                    candidates)
        (expand-file-name "../library/" here))))

(defvar magic-library-directory (magic-library--default-directory)
  "Local parent of the library templates.  Bind to try a private fork.")

(defun magic-library-root ()
  "Return the local template root used by the library."
  (when (file-remote-p magic-library-directory)
    (user-error "Use a local Magic library"))
  (file-name-as-directory (expand-file-name magic-library-directory)))

(defmacro magic-library--stage (stage &rest body)
  (declare (indent 1))
  `(magic-context--time ,stage (lambda () ,@body)))

(magic-defatom magic-ask
  :tier "generation" :system "ask_system" :template "ask")
(magic-defatom magic-summarize
  :tier "generation" :system "summarize_system" :template "summarize")
(magic-defatom magic-revise
  :tier "generation" :system "revise_system" :template "revise")
(magic-defatom magic-explain-source
  :tier "generation" :system "explain_source_system" :template "explain_source")
(magic-defatom magic-compare
  :tier "generation" :system "compare_system" :template "compare")
(magic-defatom magic-draft-reply
  :tier "generation" :system "draft_reply_system" :template "draft_reply")
(magic-defatom magic-read-evidence
  :tier "generation" :system "read_evidence_system" :template "read_evidence")
(magic-defatom magic-propose-edit
  :tier "generation" :system "propose_edit_system" :template "propose_edit")

(defconst magic-library--atoms
  '((magic-ask . "Answer a question with a quotation and flag missing facts.")
    (magic-summarize . "Brief a reader on decisions, constraints and open questions.")
    (magic-revise . "Return the complete revised passage for comparison.")
    (magic-explain-source . "Trace a behavior through calls, values and failure paths.")
    (magic-compare . "Explain consequential differences between two versions.")
    (magic-draft-reply . "Draft a reply without inventing commitments or sending it.")
    (magic-read-evidence . "Answer from ID-keyed sources with verbatim references as JSON.")
    (magic-propose-edit . "Propose one exact old/new substitution as JSON or abstain.")
    (magic-decision-atom . "Ask a native Decision group about one shared evidence Text.")))

(defconst magic-library--operations
  '((magic-assess "Ask one predicate per object together and keep every probability."
                  "query objects &key describe text" ("assess" "supports" "unrelated"))
    (magic-choose "Choose an original object or explicitly abstain."
                  "query objects &key describe text" ("choose" "abstain"))
    (magic-rank-and-read "Rank once, then answer with locally verified source quotations."
                         "query objects &key describe text minimum limit"
                         ("assess" "supports" "unrelated" "read_evidence_system" "read_evidence"))
    (magic-locate-then-revise "Choose a target, then verify one proposed edit without applying it."
                              "instruction objects &key describe text"
                              ("choose" "abstain" "propose_edit_system" "propose_edit"))))

(defun magic-library--env ()
  (cons :template-path (cons (magic-library-root) magic-env)))

(defvar magic-library--families nil
  "Additional installed families in display order. Registration runs no inference.")
(defvar magic-library-features '(magic-collections magic-emacs magic-development magic-research magic-work magic-sources magic-discovery magic-tools magic-evolution magic-inquiry magic-editor magic-reading
                                magic-macros magic-corrections magic-proof magic-agenda magic-evidence magic-passages magic-learning magic-routing magic-semantic magic-patterns magic-structure magic-demonstrations magic-conventions magic-distinctions magic-algebra magic-exploration magic-induction magic-derivation magic-editor-actions
                                magic-control magic-omissions magic-intervention magic-strategy)
  "Trusted library features to load on first catalog or operation lookup.")

(defun magic-library-register (family atoms molecules)
  "Register FAMILY, its ATOMS and MOLECULES without changing the Magic runtime.
ATOMS pairs declaration symbols with descriptions. MOLECULES lists the
function, description, signature, store names and primary input name."
  (let* ((other (assq-delete-all family (copy-sequence magic-library--families)))
         (known (append (mapcar #'car magic-library--atoms)
                        (mapcar #'car magic-library--operations)
                        (cl-loop for entry in other
                                 append (mapcar #'car (append (nth 1 entry) (nth 2 entry)))))))
    (dolist (item (append atoms molecules))
      (when (memq (car item) known) (user-error "Duplicate catalog entry %s" (car item)))
      (push (car item) known))
    (setf (alist-get family magic-library--families) (list atoms molecules))
    family))

(defun magic-library-load ()
  "Load configured families. Enable callers to use the ordinary functions."
  (dolist (feature magic-library-features) (require feature)))

(defun magic-library--families ()
  (magic-library-load)
  (cons (list 'general magic-library--atoms magic-library--operations)
        (sort (copy-sequence magic-library--families)
              (lambda (a b) (string< (symbol-name (car a)) (symbol-name (car b)))))))

(defun magic-library-catalog ()
  "Return authored Atoms, single-call operations and Molecules by family."
  (magic-library--stage "library catalog"
    (let ((magic-env (magic-library--env)))
      (cl-loop for (family atoms operations) in (magic-library--families)
        append
        (append
         (cl-loop for (name . description) in atoms
                  for spec = (funcall (get name 'magic-declaration))
                  for holes = (cl-loop for key in '(:system :template)
                                      for part = (plist-get spec key)
                                      when part append
                                      (append (magic-template-holes (magic--template part)) nil))
                  collect (append spec (list :kind 'atom :family family :description description
                                             :holes (delete-dups holes))))
         (cl-loop for (name description arguments templates input kind) in operations
                  collect (list :name name :family family
                                :kind (or kind (if (memq name '(magic-choose magic-assess)) 'procedure 'molecule))
                                :description description :arguments arguments
                                :input (or input (if (eq name 'magic-locate-then-revise)
                                                     "instruction" "query"))
                                :templates (copy-sequence templates))))))))

(defun magic-library--atom (name)
  (unless (cl-some (lambda (row) (assq name (nth 1 row))) (magic-library--families))
    (user-error "Unknown library Atom %S" name))
  name)

(defun magic-library-prepare (name context)
  "Prepare Atom NAME from string-keyed CONTEXT locally, without dispatch."
  (magic-library--stage "library prepare"
    (let ((magic-env (magic-library--env)))
      (magic-studio-prepare (magic-library--atom name) context))))

(defun magic-library-call (name context)
  "Call Atom NAME once through the current provider, returning raw Text.
Project string-keyed CONTEXT just as in `magic-library-prepare'."
  (let ((magic-env (magic-library--env)))
    (magic-from-context (magic-library--atom name) context)))

(defun magic-library--row (id object describe text)
  (magic-library--stage "project source"
    (let ((label (cond (describe (funcall describe object))
                       ((magic-object-p object) (magic-object-label object))
                       ((buffer-live-p object) (buffer-name object))
                       (t id)))
          (body (cond (text (funcall text object))
                      ((magic-object-p object) (magic-object-text object))
                      ((stringp object) object)
                      ((buffer-live-p object)
                       (with-current-buffer object
                         (buffer-substring-no-properties (point-min) (point-max)))))))
      (unless (and (stringp label) (stringp body))
        (user-error "Supply Text projections for %s with :describe and :text" id))
      (list :id id :object object :label (substring-no-properties label)
            :text (substring-no-properties body)))))

(defun magic-library--evidence (rows)
  (magic-library--stage "serialize sources"
    (magic-json (cl-loop for row in rows
                         collect (cons (plist-get row :id)
                                       `((label . ,(plist-get row :label))
                                         (text . ,(plist-get row :text))))))))

(defun magic-library--questions (kind query rows)
  (magic-library--stage "author questions"
    (let ((magic-env (magic-library--env))
          (bindings (list (cons "query" query))))
      (pcase kind
        ('assess
         (let ((predicate (magic--template "assess"))
               (yes (magic-template-render (magic--template "supports") nil))
               (no (magic-template-render (magic--template "unrelated") nil)))
           (cl-loop for row in rows for id = (plist-get row :id)
                    for instruction = (magic-template-render predicate (cons (cons "id" id) bindings))
                    collect (cons id (magic-decision-predicate instruction yes no)))))
        ('choose
         (let ((instructions (magic-template-render (magic--template "choose") bindings))
               (none (magic-template-render (magic--template "abstain") nil))
               (options (cl-loop for row in rows collect
                                 (cons (plist-get row :id) (plist-get row :label)))))
           (list (cons "pick" (magic-decision-choice instructions
                                                     (cons (cons "none" none) options))))))))))

(cl-defun magic-library-group (kind query objects &key describe text)
  "Build an unsent Decision group of KIND `assess' or `choose' for QUERY.
OBJECTS is a nonempty list or vector.  DESCRIBE and TEXT are unary
projections.  Only their strings and generated IDs enter the evidence.
Return :rows holding the original objects and :context for preparation."
  (magic-library--stage "project group"
    (unless (and (memq kind '(assess choose)) (stringp query) (not (string-blank-p query))
                 (or (consp objects) (and (vectorp objects) (> (length objects) 0))))
      (user-error "Expected assess or choose, a request and at least one source"))
    (let* ((rows (cl-loop for obj in (append objects nil) for n from 1
                          collect (magic-library--row (format "s%04d" n) obj describe text)))
           (questions (magic-library--questions kind query rows)))
      (list :kind kind :query (substring-no-properties query) :rows rows
            :context (list (cons "questions" (magic-json questions))
                           (cons "evidence" (magic-library--evidence rows)))))))

(defun magic-library--associate (group decision)
  "Join validated DECISION to GROUP by ID, never by order or label."
  (magic-library--stage "associate Decision"
    (let ((rows (plist-get group :rows)))
      (map-merge
       'plist group (list :decision decision)
       (if (eq (plist-get group :kind) 'assess)
           (list :status :ok :rows
                 (cl-loop for row in rows
                          for p = (magic-decision-noul decision (plist-get row :id))
                          collect (append row (list :probability p))))
         (let* ((winner (magic-decision-winner decision "pick"))
                (row (seq-find (lambda (r) (equal winner (plist-get r :id))) rows)))
           (unless (or row (equal winner "none"))
             (user-error "Decision refers to a missing source"))
           (list :status (if row :ok :abstained) :selected row
                 :selection (make-magic-selection :decision decision :label winner
                                                  :value (plist-get row :object)))))))))

(defun magic-library--decide (group)
  (let* ((context (plist-get group :context))
         (provider magic-provider)
         id
         (magic-provider (when provider
                           (lambda (bundle)
                             (setq id (alist-get 'call_id bundle))
                             (funcall provider bundle))))
         (raw (magic-library-call 'magic-decision-atom context))
         (decision (magic-library--stage "decode Decision"
                     (magic-decision-replay (cdr (assoc "questions" context)) raw
                                            (cdr (assoc "evidence" context)) id))))
    (magic-library--associate group decision)))

(cl-defun magic-assess (query objects &key describe text)
  "Ask one predicate per object in a single Decision for QUERY.
See `magic-library-group' for OBJECTS, DESCRIBE and TEXT.  Return a
plist with :decision and :rows in input order, each with :probability."
  (magic-library--decide (magic-library-group 'assess query objects :describe describe :text text)))

(cl-defun magic-choose (query objects &key describe text)
  "Ask one Decision for QUERY.  Return :selection and :selected row or nil.
See `magic-library-group' for OBJECTS, DESCRIBE and TEXT.  A selected
row can hold the original nil object.  Only an absent row means abstention."
  (magic-library--decide (magic-library-group 'choose query objects :describe describe :text text)))

(defun magic-chosen-object (choice)
  "Return the original selected object in CHOICE, or nil on abstention.
When nil is itself a candidate, inspect :selected to tell the two apart."
  (unless (eq (plist-get choice :kind) 'choose) (user-error "Expected a choice"))
  (plist-get (plist-get choice :selected) :object))

(defun magic-library--policy (minimum limit)
  (unless (and (numberp minimum) (<= 0 minimum 1)
               (or (null limit) (and (integerp limit) (>= limit 0))))
    (user-error "Expected a probability and a nonnegative limit or nil")))

(cl-defun magic-rank (assessment &key (minimum 0) limit)
  "Locally rank ASSESSMENT by probability, preserving source order on ties.
Keep rows at or above MINIMUM, then take LIMIT rows (nil means all)."
  (magic-library--stage "rank locally"
    (magic-library--policy minimum limit)
    (unless (eq (plist-get assessment :kind) 'assess) (user-error "Expected an assessment"))
    (let* ((rows (cl-loop for row in (plist-get assessment :rows)
                          when (>= (plist-get row :probability) minimum) collect row))
           (ranked (cl-stable-sort rows #'> :key (lambda (r) (plist-get r :probability)))))
      (if limit (seq-take ranked limit) ranked))))

(cl-defun magic-filter (assessment &key (minimum 0.5) predicate)
  "Return original ASSESSMENT objects in source order without new inference.
Select rows with probability >= MINIMUM, or pass each complete row to
PREDICATE when supplied. The caller retains the original ASSESSMENT."
  (unless (eq (plist-get assessment :kind) 'assess) (user-error "Expected an assessment"))
  (unless predicate (magic-library--policy minimum nil))
  (magic-library--stage "filter existing judgments"
    (cl-loop for row in (plist-get assessment :rows)
             when (if predicate (funcall predicate row) (>= (plist-get row :probability) minimum))
             collect (plist-get row :object))))

(defun magic-library--span (row span)
  "Verify a nonblank SPAN occurs exactly once, including overlapping matches."
  (let* ((text (plist-get row :text))
         (pos (and row (stringp span) (not (string-blank-p span)) (string-search span text))))
    (unless (and pos (not (string-search span text (1+ pos))))
      (user-error "Expected one unique verbatim span in a supplied source"))
    (list :id (plist-get row :id) :object (plist-get row :object)
          :start pos :end (+ pos (length span)))))

(defun magic-library--read (reply rows)
  (let ((answer (and (hash-table-p reply) (gethash "answer" reply)))
        (refs (and (hash-table-p reply) (gethash "references" reply))))
    (unless (and (vectorp refs) (= 2 (hash-table-count reply)))
      (user-error "Expected an answer and a references array"))
    (if (and (eq answer :null) (zerop (length refs))) '(:status :abstained)
      (unless (and (stringp answer) (not (string-blank-p answer)) (> (length refs) 0))
        (user-error "A substantive answer needs at least one reference"))
      (list :status :ok :answer answer :references
            (cl-loop for ref across refs
                     for id = (and (hash-table-p ref) (gethash "id" ref))
                     for row = (seq-find (lambda (r) (equal id (plist-get r :id))) rows)
                     for quote = (and row (gethash "quote" ref))
                     unless (and row (= 2 (hash-table-count ref)))
                     do (user-error "Expected a reference to a supplied ID")
                     collect (append (magic-library--span row quote) (list :quote quote)))))))

(defun magic-library--edit (reply row)
  (if (eq reply :null) '(:status :abstained)
    (let ((old (and (hash-table-p reply) (gethash "old" reply)))
          (new (and (hash-table-p reply) (gethash "new" reply))))
      (unless (and (stringp new) (not (equal old new)) (= 2 (hash-table-count reply)))
        (user-error "Expected a change with old and new strings"))
      (list :status :ok :edit
            (append (magic-library--span row old) (list :old old :new new))))))

(defun magic-library--checked (raw check sources)
  ;; Never lose or silently repair the reply.  The native parser also
  ;; checks for duplicate JSON keys, which json-parse-string could collapse.
  (let ((result
         (condition-case err
             (let ((reply (magic-library--stage "parse JSON" (magic-decision--parse raw))))
               (magic-library--stage "verify spans" (funcall check reply sources)))
           (user-error (list :status :invalid :problem (cadr err)))
           ((json-error magic-error) (list :status :invalid :problem "Invalid or ambiguous JSON")))))
    (append result (list :raw raw))))

(defun magic-library--first-step (result)
  "Keep the original judgment when trying a new continuation of RESULT."
  (cl-loop for (key value) on result by #'cddr
           unless (memq key '(:raw :answer :references :problem :sources :edit))
           append (list key value)))

(cl-defun magic-read-ranked (assessment &key (minimum 0.5) (limit 3))
  "Read the best rows of ASSESSMENT with one call, unless none qualify.
MINIMUM and LIMIT are local `magic-rank' policy.  Preserve the original
assessment, the submitted subset in :sources and verbatim reply in :raw."
  (let ((sources (magic-rank assessment :minimum minimum :limit limit)))
    (map-merge
     'plist (magic-library--first-step assessment) (list :sources sources)
     (if (null sources) '(:status :no-match)
       (let ((raw (magic-library-call 'magic-read-evidence
                    (list (cons "question" (plist-get assessment :query))
                          (cons "evidence" (magic-library--evidence sources))))))
         (magic-library--checked raw #'magic-library--read sources))))))

(cl-defun magic-rank-and-read (query objects &key describe text (minimum 0.5) (limit 3))
  "Assess QUERY against OBJECTS and read the selected sources.
DESCRIBE and TEXT project each object.  MINIMUM and LIMIT select evidence
locally.  Each verified reference retains its object and character offsets."
  (magic-library--policy minimum limit)
  (magic-read-ranked (magic-assess query objects :describe describe :text text)
                     :minimum minimum :limit limit))

(defun magic-revise-selected (choice)
  "Propose and verify one edit to CHOICE's selected row, unless abstained.
Use the original query as the instruction.  No buffer is changed."
  (unless (eq (plist-get choice :kind) 'choose) (user-error "Expected a choice"))
  (if-let ((row (plist-get choice :selected)))
      (let ((raw (magic-library-call 'magic-propose-edit
                   (list (cons "instruction" (plist-get choice :query))
                         (cons "text" (plist-get row :text))))))
        (map-merge 'plist (magic-library--first-step choice)
                   (magic-library--checked raw #'magic-library--edit row)))
    choice))

(cl-defun magic-locate-then-revise (instruction objects &key describe text)
  "Choose among OBJECTS for INSTRUCTION and verify a single replacement.
DESCRIBE and TEXT are optional projections.  Return the original choice
alongside the proposal.  Neither step visits or modifies a source."
  (magic-revise-selected (magic-choose instruction objects :describe describe :text text)))

(defun magic-revised-text (result current)
  "Apply RESULT's proposed substitution to a copy of CURRENT Text.
Reject changed source text, changed offsets and ambiguous matches.
Offsets are zero-based character offsets within the projected source."
  (magic-library--stage "preview replacement"
    (let* ((row (plist-get result :selected))
           (edit (plist-get result :edit))
           (start (plist-get edit :start)) (end (plist-get edit :end))
           (old (plist-get edit :old)) (new (plist-get edit :new)))
      (unless (and (eq :ok (plist-get result :status)) row edit
                   (eq (plist-get row :object) (plist-get edit :object))
                   (equal (plist-get row :id) (plist-get edit :id))
                   (equal current (plist-get row :text))
                   (stringp new) (not (equal new old))
                   (= start (plist-get (magic-library--span row old) :start))
                   (= end (+ start (length old))))
        (user-error "No verified edit for this source revision"))
      (concat (substring current 0 start) new (substring current end)))))

(provide 'magic-library)
;;; magic-library.el ends here
