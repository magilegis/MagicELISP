;;; magic-research.el --- Investigate questions against original Emacs objects -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Keep source objects and exact spans in Lisp.  Generated requirements,
;; citations and search hints are data, never operations to execute.
;;; Code:
(require 'magic-library)

(magic-defatom magic-research-requirements
  :tier "generation" :system "research_requirements_system" :template "research_requirements")
(magic-defatom magic-research-followup
  :tier "generation" :system "research_followup_system" :template "research_followup")
(magic-defatom magic-research-expand
  :tier "generation" :system "research_expand_system" :template "research_expand")
(magic-defatom magic-research-passages
  :tier "generation" :system "research_passages_system" :template "research_passages")
(magic-defatom magic-research-claims
  :tier "generation" :system "research_claims_system" :template "research_claims")
(magic-defatom magic-research-synthesis
  :tier "generation" :system "research_synthesis_system" :template "research_synthesis")
(magic-defatom magic-research-conflicts
  :tier "generation" :system "research_conflicts_system" :template "research_conflicts")
(magic-defatom magic-research-resolve
  :tier "generation" :system "research_resolve_system" :template "research_resolve")
(magic-defatom magic-research-assertions
  :tier "generation" :system "research_assertions_system" :template "research_assertions")
(magic-defatom magic-research-citations
  :tier "generation" :system "research_citations_system" :template "research_citations")

(defvar magic-research--observations)
(defvar magic-research--findings)

(defun magic-research--raw (atom context)
  "Collect the actual call ID and raw reply before any interpretation."
  (let* ((provider magic-provider)
         id
         (magic-provider (when provider
                           (lambda (bundle)
                             (setq id (alist-get 'call_id bundle))
                             (funcall provider bundle))))
         (raw (magic-library-call atom context)))
    (push (list :atom atom :call-id id :context context :raw raw) magic-research--observations)
    raw))

(defun magic-research--json (atom context)
  (let ((raw (magic-research--raw atom context)))
    (magic-library--stage "parse research reply"
      (condition-case nil (magic-decision--parse raw)
        ((json-error magic-error) (user-error "Invalid or ambiguous JSON in %s" atom))))))

(defun magic-research--keep (key value)
  "Keep intermediate findings even if a later validation fails."
  (setq magic-research--findings (plist-put magic-research--findings key value))
  value)

(defun magic-research--run (first query objects describe text preview continuation)
  "Project OBJECTS, prepare FIRST or pass its parsed data and rows to CONTINUATION."
  (unless (and (stringp query) (not (string-blank-p query))
               (or (consp objects) (and (vectorp objects) (> (length objects) 0))))
    (user-error "Supply a research question or draft, and at least one source"))
  (let* ((rows (magic-library--stage "project research sources"
                 (cl-loop for obj in (append objects nil) for n from 1
                          collect (magic-library--row (format "s%04d" n) obj describe text))))
         (input (if (eq first 'magic-research-assertions) "draft" "question"))
         (context (list (cons input query))))
    (when (memq first '(magic-research-claims magic-research-conflicts))
      (setq context (append context (list (cons "evidence" (magic-library--evidence rows))))))
    (if preview (magic-library-prepare first context)
      (let* ((magic-research--observations nil) (magic-research--findings nil)
             (result (condition-case err
                         (funcall continuation (magic-research--json first context) rows)
                       (user-error (list :status :invalid :problem (cadr err)))
                       (magic-decision-decode-error
                        (list :status :invalid :problem "Invalid Decision reply")))))
        (append result magic-research--findings
                (unless (or (plist-get result :answer) (plist-get result :summary))
                  (list :summary (or (plist-get result :problem) "The reader abstained.")))
                (list :query query :rows rows :observations (nreverse magic-research--observations)))))))

(defun magic-research--array (value)
  (unless (vectorp value) (user-error "Expected a JSON array"))
  (append value nil))

(defun magic-research--strings (value)
  (let ((items (magic-research--array value)))
    (unless (and (cl-every (lambda (s) (and (stringp s) (not (string-blank-p s)))) items)
                 (= (length items) (length (delete-dups (copy-sequence items)))))
      (user-error "Expected distinct nonempty strings"))
    items))

(defun magic-research--fields (obj &rest keys)
  (unless (and (hash-table-p obj) (= (length keys) (hash-table-count obj))
               (cl-every (lambda (k) (gethash k obj)) keys))
    (user-error "Expected precisely the fields %s" (string-join keys ", "))))

(defun magic-research--field (obj name &optional choices)
  (let ((s (gethash name obj)))
    (unless (and (stringp s) (not (string-blank-p s)) (or (not choices) (member s choices)))
      (user-error "Unexpected or missing %s" name))
    s))

(defun magic-research--index (items prefix)
  (cl-loop for item in items for n from 1 collect (cons (format "%s%02d" prefix n) item)))

(defun magic-research--join (value inputs)
  "Return (ID . OBJECT) pairs in INPUTS order with exact one-to-one coverage."
  (let ((records (make-hash-table :test 'equal)))
    (dolist (obj (magic-research--array value))
      (let ((id (and (hash-table-p obj) (gethash "id" obj))))
        (unless (and (assoc id inputs) (not (gethash id records)))
          (user-error "Repeated or unknown result ID"))
        (puthash id obj records)))
    (cl-loop for (id . _) in inputs
             collect (cons id (or (gethash id records) (user-error "Missing result for %s" id))))))

(defun magic-research--coverage (query requirements rows)
  "One native choice per requirement, all in a single Decision."
  (let* ((context
          (magic-library--stage "author coverage questions"
            (let* ((magic-env (magic-library--env))
                   (prompt (magic--template "research_coverage"))
                   (labels (cl-loop for label in '("covered" "partial" "missing" "conflict")
                                    collect (cons label (magic-template-render
                                                         (magic--template (concat "research_" label))
                                                         nil))))
                   (questions
                    (cl-loop for (id . need) in requirements
                             for instructions = (magic-template-render
                                                 prompt (list (cons "question" query) (cons "need" need)))
                             collect (cons id (magic-decision-choice instructions labels)))))
              (list (cons "questions" (magic-json questions))
                    (cons "evidence" (magic-library--evidence rows))))))
         (raw (magic-research--raw 'magic-decision-atom context))
         (decision (magic-library--stage "decode coverage assessment"
                     (magic-decision-replay (cdar context) raw (cdadr context)
                                            (plist-get (car magic-research--observations) :call-id)))))
    (magic-research--keep :decision decision)
    (magic-library--stage "associate requirements"
      (cl-loop for (id . need) in requirements
               collect (list :id id :need need :verdict (magic-decision-winner decision id)
                             :probabilities (magic-decision-distribution decision id))))))

(defun magic-research--coverage-text (coverage &optional reads)
  (mapconcat
   (lambda (item)
     (let* ((id (plist-get item :id))
            (read (seq-find (lambda (r) (equal (plist-get r :id) id)) reads)))
       (concat id " · " (plist-get item :verdict) " · " (plist-get item :need)
               (when read (concat "\n  " (plist-get read :seek) "\n  " (plist-get read :why))))))
   coverage "\n"))

(cl-defun magic-research-coverage (question objects &key describe text preview)
  "Derive requirements from QUESTION, then assess coverage of OBJECTS.
DESCRIBE and TEXT project each object. PREVIEW prepares only the first call."
  (magic-research--run
   'magic-research-requirements question objects describe text preview
   (lambda (value rows)
     (let ((needs (magic-library--stage "check requirements"
                    (magic-research--index (magic-research--strings value) "r"))))
       (magic-research--keep :requirements needs)
       (if (not needs) '(:status :abstained :summary "No checkable requirements identified.")
         (let* ((coverage (magic-research--coverage question needs rows))
                (gaps (seq-remove (lambda (r) (equal (plist-get r :verdict) "covered")) coverage)))
           (list :status :ok :coverage coverage :gaps gaps
                 :answer (magic-research--coverage-text coverage))))))))

(defun magic-research-plan (assessment &optional preview)
  "Extend an existing ASSESSMENT with a plan, without rerunning coverage.
PREVIEW returns a prepared request or nil when there are no gaps.
With no gaps and no PREVIEW return ASSESSMENT itself.  The plan is
plain data.  This function never fetches a source."
  (unless (and (eq (plist-get assessment :status) :ok)
               (plist-get assessment :coverage) (magic-decision-p (plist-get assessment :decision)))
    (user-error "Expected a successful research coverage result"))
  (let* ((gaps (plist-get assessment :gaps))
         (inputs (cl-loop for gap in gaps
                          collect (cons (plist-get gap :id)
                                        `((need . ,(plist-get gap :need))
                                          (verdict . ,(plist-get gap :verdict))))))
         (context (when inputs (list (cons "question" (plist-get assessment :query))
                                     (cons "gaps" (magic-json inputs))))))
    (cond
     ((null inputs) (unless preview assessment))
     (preview (magic-library-prepare 'magic-research-followup context))
     (t
      (let* ((magic-research--observations nil)
             (result
              (condition-case err
                  (let* ((value (magic-research--json 'magic-research-followup context))
                         (reads (magic-library--stage "check reading plan"
                                  (cl-loop for (id . item) in (magic-research--join value inputs)
                                           do (magic-research--fields item "id" "seek" "why")
                                           collect (list :id id :seek (magic-research--field item "seek")
                                                         :why (magic-research--field item "why"))))))
                    (list :reads reads :answer
                          (magic-research--coverage-text (plist-get assessment :coverage) reads)))
                (user-error (list :status :invalid :problem (cadr err)
                                  :summary (cadr err) :reads nil :answer nil)))))
        (map-merge 'plist assessment result
                   (list :observations (append (plist-get assessment :observations)
                                               (nreverse magic-research--observations)))))))))

(cl-defun magic-research-next-reads (question objects &key describe text preview)
  "Check QUESTION against OBJECTS and plan readings for unresolved needs.
DESCRIBE and TEXT project each object. PREVIEW prepares only the first call.
The plan is returned as data. No additional sources are fetched."
  (let ((assessment (magic-research-coverage question objects :describe describe :text text
                                              :preview preview)))
    (if (or preview (not (eq (plist-get assessment :status) :ok))) assessment
      (magic-research-plan assessment))))

(defun magic-research--reference (rows id quote)
  (let ((row (seq-find (lambda (r) (equal (plist-get r :id) id)) rows)))
    (unless row (user-error "Unknown source ID"))
    (append (magic-library--span row quote) (list :quote quote :label (plist-get row :label)))))

(defun magic-research--quote (rows item)
  (magic-research--fields item "id" "quote")
  (magic-research--reference rows (gethash "id" item) (gethash "quote" item)))

(defun magic-research--windows (row terms radius)
  "Collect all literal hits and merge overlapping windows in a single ROW."
  (magic-library--stage "search one source"
    (with-temp-buffer
      (insert (plist-get row :text))
      (let ((case-fold-search t) hits windows)
        (dolist (term terms)
          (goto-char (point-min))
          (while (search-forward term nil t)
            (push (list :term term :start (1- (match-beginning 0)) :end (1- (match-end 0))) hits)
            (goto-char (1+ (match-beginning 0)))))
        (setq hits (cl-stable-sort hits #'< :key (lambda (hit) (plist-get hit :start))))
        (dolist (hit hits)
          (let ((start (max 0 (- (plist-get hit :start) radius)))
                (end (min (buffer-size) (+ (plist-get hit :end) radius))))
            (if (and windows (<= start (cdar windows)))
                (setcdr (car windows) (max end (cdar windows)))
              (push (cons start end) windows))))
        (when hits (append row (list :matches hits :windows (nreverse windows))))))))

(defun magic-research--passages (hits)
  (magic-library--stage "project search windows"
    (magic-json
     (cl-loop for row in hits for text = (plist-get row :text)
              collect (cons (plist-get row :id)
                            `((label . ,(plist-get row :label))
                              (excerpts . ,(vconcat
                                            (cl-loop for (start . end) in (plist-get row :windows)
                                                     collect (substring text start end))))))))))

(cl-defun magic-research-find (question objects &key describe text preview (radius 240))
  "Expand QUESTION into terms, search OBJECTS locally, then read the excerpts.
RADIUS is the number of characters either side of every literal hit.
DESCRIBE and TEXT project objects. PREVIEW prepares only the expansion."
  (unless (natnump radius) (user-error "Use a nonnegative search radius"))
  (magic-research--run
   'magic-research-expand question objects describe text preview
   (lambda (value rows)
     (let* ((terms (magic-library--stage "check search terms" (magic-research--strings value)))
            (hits (delq nil (mapcar (lambda (row) (magic-research--windows row terms radius)) rows))))
       (magic-research--keep :terms terms)
       (magic-research--keep :hits hits)
       (if (not hits) '(:status :no-match :summary "No literal matches for the proposed terms.")
         (let ((reply (magic-research--json 'magic-research-passages
                        (list (cons "question" question)
                              (cons "passages" (magic-research--passages hits))))))
           (magic-library--stage "verify search citations"
             (let ((answer (magic-library--read reply hits)))
               (dolist (ref (plist-get answer :references))
                 (let ((row (seq-find (lambda (r) (equal (plist-get r :id) (plist-get ref :id))) hits)))
                   (unless (cl-loop for (a . b) in (plist-get row :windows)
                                    thereis (<= a (plist-get ref :start) (plist-get ref :end) b))
                     (user-error "Citation outside submitted excerpts"))))
               answer))))))))

(defun magic-research--claims (value rows)
  (magic-library--stage "verify original claims"
    (cl-loop for item in (magic-research--array value)
             do (magic-research--fields item "id" "claim" "quote")
             collect (append (magic-research--reference rows (gethash "id" item) (gethash "quote" item))
                             (list :claim (magic-research--field item "claim"))))))

(defun magic-research--paragraphs (value claims)
  (magic-library--stage "resolve paragraph citations"
    (cl-loop for item in (magic-research--array value)
             collect
             (progn
               (magic-research--fields item "text" "citations")
               (let ((ids (magic-research--strings (gethash "citations" item))))
                 (unless (and ids (cl-every (lambda (id) (assoc id claims)) ids))
                   (user-error "Missing or unknown claim citation"))
                 (list :text (magic-research--field item "text") :citations ids))))))

(cl-defun magic-research-brief (question objects &key describe text preview)
  "Extract claims from OBJECTS, check quotes and write a cited answer to QUESTION.
DESCRIBE and TEXT project each object. PREVIEW prepares the extraction."
  (magic-research--run
   'magic-research-claims question objects describe text preview
   (lambda (value rows)
     (let ((claims (magic-research--index (magic-research--claims value rows) "c")))
       (magic-research--keep :claims claims)
       (if (not claims) '(:status :no-match :summary "No supported claims extracted.")
         (let* ((evidence
                 (magic-library--stage "project checked claims"
                   (magic-json
                    (cl-loop for (id . fact) in claims collect
                             (cons id `((source . ,(plist-get fact :id))
                                        (label . ,(plist-get fact :label))
                                        (claim . ,(plist-get fact :claim))
                                        (quote . ,(plist-get fact :quote))))))))
                (reply (magic-research--json 'magic-research-synthesis
                         (list (cons "question" question) (cons "claims" evidence))))
                (paragraphs (magic-research--paragraphs reply claims))
                (used (delete-dups (cl-loop for p in paragraphs append
                                            (copy-sequence (plist-get p :citations))))))
           (if (not paragraphs) '(:status :abstained :summary "No supported synthesis.")
             (list :status :ok :paragraphs paragraphs
                   :references (mapcar (lambda (id) (append (cdr (assoc id claims))
                                                            (list :claim-id id))) used)
                   :answer
                   (mapconcat (lambda (p)
                                (format "%s [%s]" (plist-get p :text)
                                        (string-join (plist-get p :citations) ", ")))
                              paragraphs "\n\n")))))))))

(defun magic-research--pairs (value rows)
  "Partition independent pairs by exact provenance, retaining their IDs."
  (magic-library--stage "verify conflict pairs"
    (let (verified rejected)
      (pcase-dolist (`(,id . ,item) (magic-research--index (magic-research--array value) "p"))
        (condition-case err
            (magic-library--stage "verify one pair"
              (magic-research--fields item "issue" "left" "right")
              (let ((left (magic-research--quote rows (gethash "left" item)))
                    (right (magic-research--quote rows (gethash "right" item))))
                (when (eq (plist-get left :object) (plist-get right :object))
                  (user-error "A conflict needs two distinct original objects"))
                (push (cons id (list :issue (magic-research--field item "issue")
                                     :left left :right right)) verified)))
          (user-error (push (list :id id :problem (cadr err)) rejected))))
      (cons (nreverse verified) (nreverse rejected)))))

(defun magic-research--project-quote (ref)
  `((id . ,(plist-get ref :id)) (label . ,(plist-get ref :label)) (quote . ,(plist-get ref :quote))))

(defun magic-research--project-pairs (issues)
  (magic-library--stage "project paired quotations"
    (magic-json
     (cl-loop for (id . pair) in issues
              collect (cons id `((issue . ,(plist-get pair :issue))
                                 (left . ,(magic-research--project-quote (plist-get pair :left)))
                                 (right . ,(magic-research--project-quote (plist-get pair :right)))))))))

(defun magic-research--resolve (question issues)
  (let* ((evidence (magic-research--project-pairs issues))
         (reply (magic-research--json 'magic-research-resolve
                  (list (cons "question" question) (cons "conflicts" evidence)))))
    (magic-library--stage "join conflict findings"
      (cl-loop for (id . item) in (magic-research--join reply issues)
               do (magic-research--fields item "id" "verdict" "explanation")
               collect (append (list :id id :verdict
                                     (magic-research--field item "verdict"
                                      '("contradiction" "scope" "change" "uncertain"))
                                     :explanation (magic-research--field item "explanation"))
                               (cdr (assoc id issues)))))))

(defun magic-research--report (checks field)
  (mapconcat (lambda (item)
               (format "%s · %s · %s\n%s" (plist-get item :id) (plist-get item :verdict)
                       (plist-get item field) (plist-get item :explanation)))
             checks "\n\n"))

(defun magic-research--adjudicate (question value rows)
  (pcase-let ((`(,issues . ,rejected) (magic-research--pairs value rows)))
    (magic-research--keep :issues issues)
    (magic-research--keep :rejected rejected)
    (cond
     ((and rejected (not issues)) (user-error "No pair had two verified quotations"))
     ((not issues) '(:status :no-match :summary "No apparent disagreement was identified."))
     (t
      (let ((checks (magic-research--resolve question issues)))
        (list :status (if rejected :partial :ok) :checks checks
              :answer (concat (when rejected
                                (format "Omitted unverified pairs %s.\n\n"
                                        (mapconcat (lambda (item) (plist-get item :id)) rejected ", ")))
                              (magic-research--report checks :issue))
              :references (cl-loop for pair in checks
                                   append (list (plist-get pair :left) (plist-get pair :right)))))))))

(cl-defun magic-research-reconcile (question objects &key describe text preview)
  "Find conflicts about QUESTION in OBJECTS and adjudicate paired quotations.
DESCRIBE and TEXT project each object. PREVIEW prepares the first call.
Each pair stands alone. Return :partial if any pairs were withheld."
  (when (< (length objects) 2) (user-error "Supply at least two sources to compare"))
  (magic-research--run
   'magic-research-conflicts question objects describe text preview
   (lambda (value rows) (magic-research--adjudicate question value rows))))

(defun magic-research--audit-input (assertions rows)
  (list (cons "assertions" (magic-json assertions))
        (cons "evidence" (magic-library--evidence rows))))

(defun magic-research--audit (assertions rows)
  (magic-research--check-citations
   assertions rows (magic-research--json 'magic-research-citations
                                         (magic-research--audit-input assertions rows))))

(defun magic-research--check-citations (assertions rows reply)
    (magic-library--stage "verify each assertion's citations"
      (cl-loop for (id . item) in (magic-research--join reply assertions)
               collect
               (progn
                 (magic-research--fields item "id" "verdict" "explanation" "references")
                 (let* ((verdict (magic-research--field item "verdict"
                                   '("supported" "partial" "contradicted" "missing")))
                        (refs (cl-loop for ref in (magic-research--array (gethash "references" item))
                                       collect (magic-research--quote rows ref))))
                   (unless (eq (equal verdict "missing") (null refs))
                     (user-error "Citation count disagrees with verdict for %s" id))
                   (list :id id :assertion (cdr (assoc id assertions)) :verdict verdict
                         :references refs :explanation (magic-research--field item "explanation")))))))

(cl-defun magic-research-audit (draft objects &key describe text preview)
  "Extract exact assertions from DRAFT and check each against OBJECTS.
DESCRIBE and TEXT project the originals. PREVIEW prepares only extraction."
  (magic-research--run
   'magic-research-assertions draft objects describe text preview
   (lambda (value rows)
     (let* ((assertions (magic-research--index (magic-research--strings value) "a"))
            (spans (magic-library--stage "locate draft assertions"
                     (cl-loop for (id . claim) in assertions
                              collect (append (magic-library--span
                                               (list :id id :object draft :text draft) claim)
                                              (list :quote claim))))))
       (magic-research--keep :assertions spans)
       (if (not assertions) '(:status :abstained :summary "No checkable assertions extracted.")
         (let ((checks (magic-research--audit assertions rows)))
           (list :status :ok :checks checks :answer (magic-research--report checks :assertion)
                 :references (cl-loop for item in checks append (plist-get item :references)))))))))

(defun magic-research-sources (result &optional subset)
  "Return original objects in input order without another inference.
SUBSET defaults to `cited'.  Use `matched' for the literal search hits,
or `all' for all supplied objects.  Repeated citations count once per
source ID.  Distinct input occurrences keep their distinct IDs."
  (magic-library--stage "select research originals"
    (let ((rows (plist-get result :rows)))
      (pcase (or subset 'cited)
        ('all (mapcar (lambda (r) (plist-get r :object)) rows))
        ((or 'cited 'matched)
         (let ((chosen (make-hash-table :test 'equal)))
           (dolist (item (plist-get result (if (eq subset 'matched) :hits :references)))
             (puthash (plist-get item :id) t chosen))
           (cl-loop for row in rows when (gethash (plist-get row :id) chosen)
                    collect (plist-get row :object))))
        (_ (user-error "Choose cited, matched or all sources"))))))

(defun magic-research-visit (result reference)
  "Visit REFERENCE in an unchanged Magic source object from RESULT.
Use only when the projected text is the original accessible buffer span.
Return the original object.  Never follow a generated path or command."
  (magic-library--stage "visit research citation"
    (let* ((object (plist-get reference :object))
           (id (plist-get reference :id))
           (row (seq-find (lambda (r) (equal (plist-get r :id) id)) (plist-get result :rows)))
           (text (plist-get row :text))
           (start (plist-get reference :start)) (end (plist-get reference :end)))
      (unless (and (memq reference (plist-get result :references))
                   row (eq object (plist-get row :object)) (magic-object-p object)
                   (not (eq (magic-object-kind object) 'dired))
                   (equal (magic-object-text object) text)
                   (natnump start) (natnump end) (< start end) (<= end (length text))
                   (equal (substring text start end) (plist-get reference :quote)))
        (user-error "Need an original citation into an unchanged Magic buffer span"))
      (magic-object-check object)
      (let ((base (magic-object-start object)))
        (with-current-buffer (magic-object-buffer object)
          (unless (equal text (buffer-substring-no-properties base (magic-object-end object)))
            (user-error "Source text differs from the original projection")))
        (magic-object-visit object)
        (goto-char (+ base start)))
      object)))

(magic-library-register
 'research
 '((magic-research-requirements . "Decompose a question into independently checkable requirements.")
   (magic-research-followup . "Specify a decisive additional observation for each open requirement.")
   (magic-research-expand . "Expand a question into literal search phrases and identifier fragments.")
   (magic-research-passages . "Answer from incomplete search excerpts with exact quotations.")
   (magic-research-claims . "Extract attributed claims and the passages that support them.")
   (magic-research-synthesis . "Write a brief with explicit claim citations for each paragraph.")
   (magic-research-conflicts . "Locate apparent disagreements across pairs of original sources.")
   (magic-research-resolve . "Distinguish contradictions from changes, scope differences and uncertainty.")
   (magic-research-assertions . "Split a draft into verbatim assertions to check.")
   (magic-research-citations . "Review each assertion against primary evidence and cite the source."))
 '((magic-research-coverage "Which parts of this question do the supplied sources answer?"
    "question objects &key describe text preview"
    ("research_requirements_system" "research_requirements" "research_coverage"
     "research_covered" "research_partial" "research_missing" "research_conflict") "question")
   (magic-research-next-reads "Identify gaps, then plan the next readings without fetching them."
    "question objects &key describe text preview"
    ("research_requirements_system" "research_requirements" "research_coverage"
     "research_covered" "research_partial" "research_missing" "research_conflict"
     "research_followup_system" "research_followup") "question")
   (magic-research-find "Expand terms, locate literal hits in Lisp, then read the excerpts."
    "question objects &key describe text preview radius"
    ("research_expand_system" "research_expand" "research_passages_system" "research_passages") "question")
   (magic-research-brief "Write a cited brief from claims anchored in unique source passages."
    "question objects &key describe text preview"
    ("research_claims_system" "research_claims" "research_synthesis_system" "research_synthesis") "question")
   (magic-research-reconcile "Check paired quotations and explain how their claims differ."
    "question objects &key describe text preview"
    ("research_conflicts_system" "research_conflicts" "research_resolve_system" "research_resolve") "question")
   (magic-research-audit "Check draft assertions against the originals and return evidence by claim."
    "draft objects &key describe text preview"
    ("research_assertions_system" "research_assertions" "research_citations_system" "research_citations") "draft")))

(provide 'magic-research)
;;; magic-research.el ends here
