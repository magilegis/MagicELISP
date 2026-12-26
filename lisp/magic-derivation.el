;;; magic-derivation.el --- Derive field providers and executable checks -*- lexical-binding:t -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

(require 'magic-exploration)

(magic-defatom magic-field-sources :tier "generation" :system "field_sources_system" :template "field_sources")
(magic-defatom magic-preservation-tests :tier "generation" :system "preservation_tests_system" :template "preservation_tests")

(defun magic-derivation--pair (pair)
  (unless (and (consp pair) (stringp (car pair)) (stringp (cdr pair)))
    (user-error "Use (INPUT-TEXT . OUTPUT-TEXT) pairs"))
  (magic-json (list (cons "before" (car pair)) (cons "after" (cdr pair)))))

(cl-defun magic-discover-invariants (purpose pairs &key preview record)
  "Suggest independent preservation tests grounded in actual PAIRS.
Use `magic-test-invariants' to check new transformations."
  (magic-distinction--discover 'magic-preservation-tests purpose pairs nil
                               #'magic-derivation--pair preview record))

(cl-defun magic-test-invariants (discovery pairs &key preview record)
  "Measure the earlier DISCOVERY on PAIRS, retaining original pairs."
  (magic-measure-dimensions discovery pairs :text #'magic-derivation--pair :preview preview :record record))

(defun magic-derivation--links (pattern)
  "Group fields with identical recorded bindings, without linking yet."
  (let ((groups nil))
    (dolist (name (plist-get pattern :holes))
      (let ((values (mapcar (lambda (row) (cdr (assoc name row))) (plist-get pattern :bindings))))
        (push name (alist-get values groups nil nil #'equal))))
    (cl-loop for group in (reverse groups) when (cddr group) collect (reverse (cdr group)))))

(defun magic-derivation--values (field pattern)
  (mapcar (lambda (row) (cdr (assoc field row))) (plist-get pattern :bindings)))

(defun magic-derivation--readers (inputs readers)
  (unless (and (= (length readers) (length (delete-dups (mapcar #'car readers))))
               (cl-every (lambda (r) (and (stringp (car r)) (functionp (cdr r)))) readers))
    (user-error "Supply uniquely named unary field readers"))
  (cl-loop for entry in readers
           collect (cons entry (mapcar (lambda (input)
                                         (magic-library--stage "test field reader" (funcall (cdr entry) input)))
                                       inputs))))

(defun magic-derivation--anchors (item name rows)
  "Resolve each demonstrated value inside its own verified context."
  (let ((cites (gethash "basis" item)) seen)
    (unless (and (vectorp cites) (>= (length cites) 2)) (user-error "Need two citations"))
    (cl-loop for cite across cites
             for id = (magic-research--field cite "id")
             for row = (cl-find id rows :key (lambda (r) (plist-get r :id)) :test #'equal)
             for value = (cdr (assoc name (plist-get row :bindings)))
             do (magic-research--fields cite "id" "anchor")
             when (or (not value) (member id seen)) do (user-error "Unknown or duplicate example")
             do (push id seen)
             collect
             (let* ((anchor (magic-evidence-resolve row (magic-research--field cite "anchor")))
                    (inner (magic-library--span (list :text (plist-get anchor :quote)) value))
                    (start (+ (plist-get anchor :start) (plist-get inner :start))))
               (list :id id :anchor anchor :quote value :start start :end (+ start (length value)))))))

(defun magic-derivation--roles (purpose rows fields record)
  (magic-semantic--read
   'magic-field-sources
   (list (cons "purpose" purpose) (cons "fields" (magic-json (vconcat fields)))
         (cons "examples" (magic-json
                           (cl-loop for row in rows
                                    collect (cons (plist-get row :id)
                                                  (list (cons "input" (plist-get row :text))
                                                        (cons "bindings" (plist-get row :bindings))))))))
   nil record
   (lambda (answer)
     (let (roles basis rejected)
       (cl-loop for item across answer do
                (condition-case err
                    (let ((name (magic-research--field item "field" fields))
                          (question (magic-research--field item "question")))
                      (magic-research--fields item "field" "question" "basis")
                      (when (assoc name roles) (user-error "Repeated field"))
                      (let ((anchors (magic-derivation--anchors item name rows)))
                        (push (cons name anchors) basis)
                        (push (cons name question) roles)))
                  (user-error (push (list :item item :problem (error-message-string err)) rejected))))
       (list :roles (nreverse roles) :basis (nreverse basis) :rejected (nreverse rejected))))))

(cl-defun magic-apply-transformation (plan input &key bindings capture preview record validate)
  "Render INPUT with PLAN. Explicit BINDINGS win over inferred readers.
Only CAPTURE, PREVIEW or RECORD opts into semantic field recovery.
Ambiguous fields stay open. VALIDATE takes INPUT and the completed Text.
No edits, evaluations or user-interface effects are performed."
  (unless (and (stringp input) (plist-get plan :pattern)) (user-error "Supply a plan and input Text"))
  (let* ((pattern (plist-get plan :pattern))
         (providers (cl-loop for (name . method) in (plist-get plan :readers)
                             collect (cons name (let ((fn (cdr method)))
                                                  (lambda (text _bindings) (funcall fn text))))))
         (local (magic-construct pattern providers :bindings bindings :context input))
         (roles (seq-filter (lambda (r) (member (car r) (plist-get local :missing)))
                            (plist-get (plist-get plan :semantic) :roles)))
         (captured (and roles (or capture preview record)
                        (magic-capture-roles input roles :preview preview :record record))))
    (if (and preview captured) captured
      (let ((values (copy-tree (plist-get local :bindings))) ambiguous)
        (pcase-dolist (`(,name . ,_) roles)
          (let ((hits (magic-fields captured name)))
            (cond ((cdr hits) (push name ambiguous))
                  (hits (push (cons name (magic-spans--body (car hits))) values)))))
        (let* ((result (magic-construct pattern nil :bindings values))
               (text (plist-get result :text)))
          (when (and text validate (not (funcall validate input text)))
            (setq result (map-merge 'plist result (list :status :rejected :text nil :rejected text))))
          (map-merge 'plist result (list :computed (plist-get local :computed)
                                         :captures captured :ambiguous (nreverse ambiguous))))))))

(cl-defun magic-derive-transformation (purpose pairs &key readers link preview pattern-record records)
  "Infer a reusable transformation from (INPUT-TEXT . OUTPUT-TEXT) PAIRS.
Factor outputs exactly, test local READERS on the inputs, then induce
extraction roles only for unresolved fields with literal evidence.
Set LINK to approve tying fields that agree on all examples. RECORDS
takes :pattern and, when needed, :roles. PATTERN-RECORD alone reuses
just the first call and permits fresh role induction. Preview shows the
first call."
  (mapc #'magic-derivation--pair pairs)
  (when (and records pattern-record) (user-error "Choose full or partial replay"))
  (when (and records (not (plist-get records :pattern))) (user-error "Missing pattern record"))
  (let* ((factored (magic-factor-examples (mapcar #'cdr pairs) :purpose purpose
                                          :preview preview :record (or pattern-record (plist-get records :pattern)))))
    (if (or preview (not (eq (plist-get factored :status) :ok))) factored
      (let* ((inputs (mapcar #'car pairs)) (pattern factored)
             (links (magic-derivation--links pattern))
             (observed (magic-derivation--readers inputs readers))
             chosen ambiguous missing capturable)
        (when link
          (dolist (group links) (setq pattern (magic-pattern-link pattern group))))
        (dolist (name (plist-get pattern :holes))
          (let* ((expected (magic-derivation--values name pattern))
                 (matched (cl-loop for (reader . actual) in observed when (equal actual expected) collect reader)))
            (cond ((cdr matched) (push (cons name matched) ambiguous))
                  (matched (push (cons name (car matched)) chosen))
                  ((cl-every (lambda (ok) ok)
                             (cl-mapcar (lambda (v input)
                                          (and (not (string-blank-p v)) (string-search v input))) expected inputs))
                   (push name capturable))
                  (t (push name missing)))))
        (let* ((rows (cl-loop for input in inputs for values in (plist-get pattern :bindings) for i from 1
                              collect (list :id (format "d%d" i) :text input :object input
                                            :bindings (seq-filter (lambda (v) (member (car v) capturable)) values))))
               (semantic (when capturable
                           (when (and records (not (plist-get records :roles))) (user-error "Missing field record"))
                           (magic-derivation--roles purpose rows (reverse capturable) (plist-get records :roles))))
               (open (append (reverse missing) (mapcar #'car ambiguous)
                             (seq-remove (lambda (name) (assoc name (plist-get semantic :roles))) capturable)))
               (plan (list :status (cond (open :incomplete) (semantic :semantic) (t :local))
                           :pattern pattern :original factored :links links :readers (nreverse chosen)
                           :semantic semantic :alternatives (nreverse ambiguous) :unresolved open)))
          (if (or open semantic) plan
            (append plan (list :function (lambda (input)
                                           (let ((result (magic-apply-transformation plan input)))
                                             (unless (plist-get result :text)
                                               (user-error "A local field could not be populated"))
                                             (plist-get result :text)))))))))))

(cl-defun magic-bind-procedure (proposal methods &key (minimum .5) preview record)
  "Match retained steps to available METHODS without executing any.
Rebind a fixed proposal against a different repertoire independently."
  (let* ((steps (or (plist-get proposal :steps) (user-error "No steps to bind")))
         (slots (cl-loop for step in steps for i from 1
                         collect (cons i (format "Kind: %s\nWhen: %s\nStep: %s"
                                                 (plist-get step :kind) (plist-get step :when) (plist-get step :step)))))
         (bound (magic-bind slots methods :describe #'car :text #'car
                            :minimum minimum :preview preview :record record)))
    (if preview bound
      (list :status :review :procedure proposal :bindings bound
            :steps (cl-loop for step in steps for i from 1
                            for method = (cdr (assq i (plist-get bound :bindings)))
                            collect (append step (list :id i :method method
                                                       :requires-review
                                                       (or (null method)
                                                           (and (member (plist-get step :kind) '("branch" "review"))
                                                                t)))))))))

(cl-defun magic-bootstrap-procedure (purpose sources methods &key preview records)
  "Infer steps and propose available implementations, leaving control flow open.
No step runs. Use `magic-bind-procedure' to try another repertoire."
  (when (and records (not (plist-get records :procedure))) (user-error "Missing procedure record"))
  (let ((proposal (magic-generalize-procedure purpose sources :preview preview
                                              :record (plist-get records :procedure))))
    (if (or preview (null (plist-get proposal :steps))) proposal
      (magic-bind-procedure proposal methods
                            :record (when records (or (plist-get records :decision)
                                                      (user-error "Missing binding Decision")))))))

(cl-defun magic-check-next-revision (purpose objects &key describe text preview records)
  "Learn protections from prior changes and check the last change separately.
Supply at least four ordered OBJECTS. Each adjacent pair before the last
is one demonstration. The new revision never enters induction. RECORDS
contains :tests and :decision for local reuse."
  (unless (>= (length objects) 4) (user-error "Supply at least four revisions in chronological order"))
  (when (and records (not (plist-get records :tests))) (user-error "Missing invariant record"))
  (let* ((rows (magic-collections--rows (butlast (append objects nil)) "v" describe text))
         (pairs (cl-loop for (left right) on rows while right
                         collect (cons (plist-get left :text) (plist-get right :text))))
         (rules (magic-discover-invariants purpose pairs :preview preview :record (plist-get records :tests))))
    (if (or preview (not (plist-get rules :dimensions))) rules
      (let* ((last (magic-library--row (format "v%04d" (length objects))
                                       (elt objects (1- (length objects))) describe text))
             (change (cons (plist-get (car (last rows)) :text) (plist-get last :text)))
             (measured (magic-test-invariants rules (list change)
                                              :record (when records (or (plist-get records :decision)
                                                                        (user-error "Missing assessment"))))))
        (list :status :review :training rows :revision last :tests rules :assessment measured)))))

(magic-library-register
 'derivation
 '((magic-field-sources . "Infer extraction roles for unresolved demonstrated fields.")
   (magic-preservation-tests . "Propose independent checks for properties retained across edits."))
 '((magic-check-next-revision "Infer preservation tests, then check the final change."
                              "purpose objects" ("preservation_tests" "preservation_tests_system") "purpose")))

(provide 'magic-derivation)
;;; magic-derivation.el ends here
