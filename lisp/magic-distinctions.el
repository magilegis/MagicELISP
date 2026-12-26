;;; magic-distinctions.el --- Discover tests, observations and contrasts -*- lexical-binding:t -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

(require 'magic-structure)

(magic-defatom magic-dimension-list :tier "generation" :system "axes_system" :template "axes")
(magic-defatom magic-case-proposal :tier "generation" :system "witness_case_system" :template "witness_case")
(magic-defatom magic-pair-proposal :tier "generation" :system "minimal_pair_system" :template "minimal_pair")
(magic-defatom magic-observation-list :tier "generation" :system "observables_system" :template "observables")

(defun magic-distinction--basis (item rows minimum)
  (let ((ids (magic-research--strings (gethash "basis" item))))
    (unless (>= (length ids) minimum) (user-error "Insufficient evidence IDs"))
    (mapcar (lambda (id)
              (or (cl-find id rows :key (lambda (r) (plist-get r :id)) :test #'equal)
                  (user-error "Unknown evidence ID %s" id))) ids)))

(cl-defun magic-discover-dimensions (purpose examples &key describe text preview record)
  "Propose independent tests grounded in at least two EXAMPLES each.
Use `magic-measure-dimensions' on new objects. No global registration."
  (magic-distinction--discover 'magic-dimension-list purpose examples describe text preview record))

(defun magic-distinction--discover (atom purpose examples describe text preview record)
  (let ((rows (magic-collections--rows examples "s" describe text)))
    (unless (cdr rows) (user-error "Compare at least two examples"))
    (magic-semantic--read
     atom
     (list (cons "purpose" purpose) (cons "examples" (magic-library--evidence rows)))
     preview record
     (lambda (answer)
       (when (> (length answer) 5) (user-error "Too many dimensions"))
       (let (names dimensions)
         (cl-loop for item across answer for i from 1 do
                  (magic-research--fields item "name" "question" "positive" "negative" "basis")
                  (let ((name (magic-research--field item "name"))
                        (yes (magic-research--field item "positive"))
                        (no (magic-research--field item "negative")))
                    (when (or (member name names) (equal yes no)) (user-error "Indistinct dimension"))
                    (push name names)
                    (push (list :id (format "d%d" i) :name name :question (magic-research--field item "question")
                                :positive yes :negative no :basis (magic-distinction--basis item rows 2))
                          dimensions)))
         (list :status (if dimensions :ok :abstained) :dimensions (nreverse dimensions) :sources rows))))))

(defun magic-dimension-references (discovery)
  "Find training IDs carried in the operational fields of DISCOVERY.
Return both resolved and unknown mentions, without touching any sources."
  (let ((case-fold-search nil) result)
    (dolist (test (plist-get discovery :dimensions))
      (dolist (slot '(:question :positive :negative))
        (let ((body (plist-get test slot)) (pos 0))
          (while (string-match "\\_<s[0-9]\\{4,\\}\\_>" body pos)
            (let* ((id (match-string 0 body))
                   (source (cl-find id (plist-get discovery :sources)
                                    :key (lambda (r) (plist-get r :id)) :test #'equal)))
              (setq pos (match-end 0))
              (push (list :test test :slot slot :id id :source source) result))))))
    (nreverse result)))

(cl-defun magic-measure-dimensions (discovery objects &key describe text preview record
                                              (references 'separate))
  "Measure DISCOVERY on OBJECTS and retain every distribution.
For tests mentioning training IDs, use distinct target IDs. REFERENCES
defaults to separate, withholding training material. Use include to
send cited training rows or reject to require self-contained questions.
Historical IDs are available only for preview or exact recorded replay."
  (unless (memq references '(separate include reject historical))
    (user-error "Unknown training reference policy"))
  (when (and (eq references 'historical) (not (or record preview)))
    (user-error "Historical identifiers are for preview and replay only"))
  (let* ((tests (plist-get discovery :dimensions))
         (refs (magic-dimension-references discovery))
         (scoped (and refs (not (eq references 'historical))))
         (training (when (and refs (eq references 'include))
                     (let ((rows (mapcar (lambda (r) (plist-get r :source)) refs)))
                       (when (memq nil rows) (user-error "Missing training reference"))
                       (seq-filter (lambda (r) (memq r rows)) (plist-get discovery :sources)))))
         (rows (magic-collections--rows objects (if scoped "target" "s") describe text))
         (instruction
          (cond (training "IDs beginning with s are training examples only. Judge the named target from its own evidence. ")
                (scoped "IDs beginning with s refer to withheld training examples, never to targets. Judge the named target from its own evidence. ")
                (t "")))
         questions links)
    (unless tests (user-error "Select at least one dimension"))
    (when (and refs (eq references 'reject))
      (user-error "A dimension still refers to training examples"))
    (dolist (test tests)
      (dolist (row rows)
        (let ((id (concat (plist-get test :id) "_" (plist-get row :id))))
          (push (cons id (magic-decision-choice
                         (format "%sConsider only source %s. %s" instruction (plist-get row :id) (plist-get test :question))
                         (list (cons "yes" (plist-get test :positive)) (cons "no" (plist-get test :negative))
                               '("unclear" . "Insufficient evidence to apply this test.")))) questions)
          (push (list :id id :left test :right row) links))))
    (let ((group (list :kind 'relation :left tests :right rows :links (nreverse links)
                       :references refs :reference-policy references :training training
                       :query tests :labels '(("yes" . "Positive") ("no" . "Negative") ("unclear" . "Unclear"))
                       :context (list (cons "questions" (magic-json (nreverse questions)))
                                      (cons "evidence" (magic-library--evidence (append training rows)))))))
      (cond (preview (magic-group-prepare group))
            (record (magic-group-answer group record))
            (t (magic-group-run group))))))

(cl-defun magic-propose-observables (objective hypotheses failures operations
                                               &key describe text preview record)
  "Associate suggested measurements with a trusted repertoire.
OPERATIONS pairs descriptions with local values. A missing operation
stays visible. Nothing is invoked. HYPOTHESES is Text or a list of Text."
  (let* ((rows (magic-collections--rows failures "f" describe text))
         (methods (cl-loop for entry in operations for i from 1
                           collect (cons (format "op%d" i) entry))))
    (unless (cl-every (lambda (m) (stringp (cadr m))) methods)
      (user-error "Describe each operation"))
    (magic-semantic--read
     'magic-observation-list
     (list (cons "objective" objective)
           (cons "hypotheses" (if (stringp hypotheses) hypotheses (magic-json (vconcat hypotheses))))
           (cons "failures" (magic-library--evidence rows))
           (cons "operations" (magic-json (mapcar (lambda (p) (cons (car p) (cadr p))) methods))))
     preview record
     (lambda (answer)
       (when (> (length answer) 5) (user-error "Too many observation proposals"))
       (list :status (if (zerop (length answer)) :abstained :ok)
             :observations
             (cl-loop for item across answer
                      for id = (magic-research--field item "operation" (cons "missing" (mapcar #'car methods)))
                      do (magic-research--fields item "observation" "reason" "basis" "operation")
                      collect (list :text (magic-research--field item "observation")
                                    :reason (magic-research--field item "reason")
                                    :basis (magic-distinction--basis item rows 1)
                                    :operation (cdr (assoc id methods)) :id id)))))))

(cl-defun magic-distinguishing-case (first second &key (context "") (form "A brief observable situation.")
                                          preview record)
  "Propose a hypothetical witness for FIRST and SECOND, or abstain.
The predictions are proposals. Neither procedure is executed."
  (magic-semantic--read
   'magic-case-proposal (list (cons "first" first) (cons "second" second)
                              (cons "context" context) (cons "form" form))
   preview record
   (lambda (answer)
     (pcase (length answer)
       (0 (list :status :abstained))
       (1 (let ((item (aref answer 0)))
            (magic-research--fields item "case" "difference" "first" "second")
            (let ((a (magic-research--field item "first")) (b (magic-research--field item "second")))
              (when (equal a b) (user-error "Identical predictions"))
              (list :status :hypothetical :case (magic-research--field item "case")
                    :difference (magic-research--field item "difference") :first a :second b))))
       (_ (user-error "Expected one distinguishing case")))) t))

(cl-defun magic-minimal-pair (example dimension &key preview record)
  "Generate a single anchored variation of EXAMPLE on DIMENSION.
The source is unchanged. Semantic minimality is not assumed."
  (let* ((examples (magic-semantic--sources example))
         (source (car examples))
         (body (magic-spans--body source)))
    (when (cdr examples) (user-error "Vary one example at a time"))
    (magic-semantic--read
     'magic-pair-proposal (list (cons "dimension" dimension) (cons "example" body))
     preview record
     (lambda (answer)
       (pcase (length answer)
         (0 (list :status :abstained))
         (1 (let* ((item (aref answer 0))
                   (old (magic-research--field item "old")) (new (gethash "new" item))
                   (target (magic-library--span (list :text body) old))
                   (a (plist-get target :start)) (b (plist-get target :end)))
              (magic-research--fields item "old" "new" "change" "preserve")
              (unless (and (stringp new) (not (equal old new))) (user-error "Expected a changed phrase"))
              (list :status :proposed :original source :span (magic-semantic--span source a b)
                    :old old :new new :text (concat (substring body 0 a) new (substring body b))
                    :change (magic-research--field item "change")
                    :preserve (magic-research--field item "preserve"))))
         (_ (user-error "Expected one variation")))) t)))

(magic-library-register
 'distinctions
 '((magic-dimension-list . "Propose distinctions with supporting example IDs.")
   (magic-case-proposal . "Construct a hypothetical case separating two rules.")
   (magic-pair-proposal . "Vary one property by a single anchored change.")
   (magic-observation-list . "Propose informative properties and possible readers."))
 '((magic-discover-dimensions "Discover independently measurable differences in a collection."
                              "purpose examples" ("axes" "axes_system") "purpose" procedure)))

(provide 'magic-distinctions)
;;; magic-distinctions.el ends here
