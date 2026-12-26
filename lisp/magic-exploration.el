;;; magic-exploration.el --- Discover representations and compare alternatives -*- lexical-binding:t -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

(require 'magic-algebra)

(magic-defatom magic-schema-fields :tier "generation" :system "schema_fields_system" :template "schema_fields")
(magic-defatom magic-variation-list :tier "generation" :system "variations_system" :template "variations")
(magic-defatom magic-capability-ideas :tier "generation" :system "affordances_system" :template "affordances")

(cl-defun magic-factor (purpose examples &key describe text preview record)
  "Infer a set of semantic roles from EXAMPLES for `magic-capture-roles'."
  (let ((rows (magic-collections--rows examples "s" describe text)))
    (unless (cdr rows) (user-error "Supply at least two examples"))
    (magic-semantic--read
     'magic-schema-fields (list (cons "purpose" purpose) (cons "examples" (magic-library--evidence rows)))
     preview record
     (lambda (answer)
       (when (> (length answer) 5) (user-error "Too many proposed fields"))
       (let (roles evidence)
         (cl-loop for item across answer do
                  (magic-research--fields item "name" "question" "basis")
                  (let ((name (magic-research--field item "name")))
                    (when (assoc name roles) (user-error "Repeated field name"))
                    (push (cons name (magic-research--field item "question")) roles)
                    (push (cons name (magic-distinction--basis item rows 2)) evidence)))
         (list :status (if roles :ok :abstained) :roles (nreverse roles)
               :basis (nreverse evidence) :examples rows))))))

(cl-defun magic-discover-representation (purpose examples &key targets preview schema-record capture-record)
  "Discover a schema and fill it on TARGETS, defaulting to EXAMPLES.
Each cell contains all verified spans. Nil cells remain unresolved."
  (let ((schema (magic-factor purpose examples :preview preview :record schema-record)))
    (if (or preview (not (plist-get schema :roles))) schema
      (let* ((roles (plist-get schema :roles))
             (matches (magic-capture-roles (or targets examples) roles :record capture-record))
             (cells (make-hash-table :test #'equal)))
        (dolist (span (plist-get matches :matches))
          (push span (gethash (cons (plist-get span :id) (plist-get span :role)) cells)))
        (list :status (plist-get matches :status) :schema schema :captures matches
              :rows (cl-loop for row in (plist-get matches :sources)
                             collect (append row
                                             (list :cells
                                                   (cl-loop for (name . _) in roles
                                                            collect
                                                            (cons name (reverse (gethash (cons (plist-get row :id) name)
                                                                                        cells))))))))))))

(cl-defun magic-variations (operation purpose materials &key (preserve "") (count 1)
                                      describe text preview record)
  "Create bounded alternatives, keeping original objects and explicit risks.
Every item is a proposal. Treat its description of preservation as unverified."
  (unless (and (integerp count) (> count 0)) (user-error "Choose a positive count"))
  (let ((rows (magic-collections--rows materials "s" describe text)))
    (magic-semantic--read
     'magic-variation-list
     (list (cons "operation" operation) (cons "purpose" purpose) (cons "preserve" preserve)
           (cons "count" (number-to-string count)) (cons "materials" (magic-library--evidence rows)))
     preview record
     (lambda (answer)
       (when (> (length answer) count) (user-error "Too many alternatives"))
       (let (seen items)
         (cl-loop for item across answer do
                  (magic-research--fields item "text" "difference" "risk" "basis")
                  (let ((body (magic-research--field item "text")))
                    (when (member body seen) (user-error "Repeated alternative"))
                    (push body seen)
                    (push (list :text body :difference (magic-research--field item "difference")
                                :risk (magic-research--field item "risk")
                                :basis (magic-distinction--basis item rows (min 2 (length rows))))
                          items)))
         (setq items (nreverse items))
         (append (list :status (if items :proposed :abstained) :items items :sources rows)
                 (when (length= items 1) (car items))))))))

(cl-defun magic-transpose (&key pattern subject preserve (purpose "Realize the pattern on the new subject.")
                                preview record)
  "Transfer relationships to SUBJECT without copying source facts."
  (magic-variations "Transpose the relational structure of the first material onto the second."
                    purpose (list pattern subject) :preserve (if (stringp preserve) preserve
                                                              (mapconcat #'symbol-name preserve ", "))
                    :preview preview :record record))

(cl-defun magic-invert (&key operation result (constraints "") (count 3) preview record)
  "Propose possible inputs or preconditions, without asserting a unique cause."
  (magic-variations "Reason backwards from the observed result to possible preconditions."
                    operation (list result) :preserve constraints :count count :preview preview :record record))

(cl-defun magic-interpolate (first second &key (position .5) (preserve "") preview record)
  "Request an intermediate formulation at the given target POSITION."
  (magic-library--policy position nil)
  (magic-variations "Interpolate between the first and second materials."
                    (format "Aim for position %s on a scale from 0 (first) to 1 (second)." position)
                    (list first second) :preserve preserve :preview preview :record record))

(cl-defun magic-hybridize (&key objects retain purpose preview record)
  "Develop one hybrid retaining the requested qualities of OBJECTS."
  (unless (> (length objects) 1) (user-error "Supply multiple materials"))
  (magic-variations "Combine selected properties into a single coherent proposal."
                    purpose objects :preserve (if (stringp retain) retain (string-join retain "\n"))
                    :preview preview :record record))

(cl-defun magic-vary (original &key change (preserve "") preview record)
  "Change one dimension of ORIGINAL under explicit constraints."
  (magic-variations "Change the requested dimension only." change (list original)
                    :preserve preserve :preview preview :record record))

(cl-defun magic-diversify (original count &key (purpose "Explore substantively different alternatives.")
                                    (preserve "") preview record)
  "Seek variations on independent dimensions. Return at most COUNT."
  (magic-variations "Vary independent properties, not just vocabulary." purpose (list original)
                    :count count :preserve preserve :preview preview :record record))

(cl-defun magic-extrapolate (purpose sequence &key (preserve "") preview record)
  "Propose one continuation of the development shown in SEQUENCE."
  (magic-variations "Extrapolate the observed trend. State the extrapolation as a hypothesis."
                    purpose sequence :preserve preserve :preview preview :record record))

(cl-defun magic-invert-property (original property &key (preserve "") preview record)
  "Reverse one specified PROPERTY."
  (magic-variations "Reverse the specified property." property (list original)
                    :preserve preserve :preview preview :record record))

(cl-defun magic-extremize (original property &key (preserve "") preview record)
  "Increase PROPERTY as far as the constraints permit."
  (magic-variations "Maximize the named property within the supplied constraints."
                    property (list original) :preserve preserve :preview preview :record record))

(cl-defun magic-simplify (purpose objects &key (preserve "") preview record)
  "Reduce complexity while retaining the specified capabilities."
  (magic-variations "Produce a simpler realization of the materials." purpose objects
                    :preserve preserve :preview preview :record record))

(cl-defun magic-reframe (purpose objects &key (preserve "") preview record)
  "Describe OBJECTS through a different conceptual representation."
  (magic-variations "Reframe the problem in another vocabulary." purpose objects
                    :preserve preserve :preview preview :record record))

(cl-defun magic-analogy (&key subject domain (count 3) preview record)
  "Construct proposed correspondences and identify limits of the analogy."
  (magic-variations "Map specific relationships from the first material to the second."
                    "One proposed correspondence per item. Identify where each analogy breaks."
                    (list subject domain) :count count :preview preview :record record))

(cl-defun magic-discover-affordances (object methods context &key describe text preview record)
  "Propose uses for OBJECT with actual METHODS, never invoking them.
METHODS is an alist of descriptions and local capabilities."
  (let ((rows (magic-collections--rows methods "m" #'car #'car))
        (subject (magic-library--row "s" object describe text)))
    (magic-semantic--read
     'magic-capability-ideas
     (list (cons "object" (plist-get subject :text)) (cons "methods" (magic-library--evidence rows))
           (cons "context" context))
     preview record
     (lambda (answer)
       (when (> (length answer) 5) (user-error "Too many capability proposals"))
       (list :status (if (> (length answer) 0) :proposed :abstained) :object object
             :ideas
             (cl-loop for item across answer
                      for ids = (magic-research--strings (gethash "capabilities" item))
                      do (magic-research--fields item "goal" "why" "capabilities" "check")
                      unless ids do (user-error "No supporting capability")
                      collect (list :goal (magic-research--field item "goal")
                                    :why (magic-research--field item "why")
                                    :check (magic-research--field item "check")
                                    :methods (cl-loop for id in ids
                                                      for row = (cl-find id rows :key (lambda (r) (plist-get r :id))
                                                                         :test #'equal)
                                                      unless row do (user-error "Unknown capability")
                                                      collect (plist-get row :object)))))))))

(cl-defun magic-specialize-function (function &key examples (key #'identity) (test 'eq))
  "Specialize unary FUNCTION on reviewed (INPUT . VALUE) pairs.
Use actual identity by default. Choose immutable keys for structural reuse.
Unknown inputs call FUNCTION. Never use for effects that must run each time."
  (unless (and (functionp function) (functionp key)) (user-error "Expected callable functions"))
  (let ((table (make-hash-table :test test)) (absent (make-symbol "unseen")))
    (pcase-dolist (`(,input . ,value) examples)
      (let* ((id (funcall key input)) (prior (gethash id table absent)))
        (unless (or (eq prior absent) (equal value prior)) (user-error "Conflicting example values"))
        (puthash id value table)))
    (lambda (input)
      (let ((value (gethash (funcall key input) table absent)))
        (if (eq absent value) (funcall function input) value)))))

(cl-defun magic-explore-alternatives (purpose original &key (count 3) (minimum .5) (preserve "")
                                               preview records)
  "Propose variants, assess them and combine the two highest passing items.
A single proposal cannot justify a hybrid. RECORDS supplies the retained
:variants and :hybrid generations and :scores Decision for local replay."
  (magic-library--policy minimum nil)
  (when (and records (not (plist-get records :variants))) (user-error "Missing variants"))
  (let* ((variants (magic-diversify original count :purpose purpose :preserve preserve
                                    :preview preview :record (plist-get records :variants)))
         (items (and (not preview) (plist-get variants :items))))
    (if (or preview (not items)) variants
      (when (and records (not (plist-get records :scores))) (user-error "Missing scores"))
      (let* ((group (magic-library-group 'assess purpose items :text (lambda (item) (plist-get item :text))))
             (scores (if records (magic-group-answer group (plist-get records :scores)) (magic-group-run group)))
             (chosen (magic-rank scores :minimum minimum :limit 2))
             (hybrid (when (cdr chosen)
                       (when (and records (not (plist-get records :hybrid))) (user-error "Missing hybrid"))
                       (magic-hybridize :objects (mapcar (lambda (r) (plist-get r :text)) chosen)
                                        :purpose purpose :retain preserve :record (plist-get records :hybrid)))))
        (list :status (if hybrid (plist-get hybrid :status) :insufficient)
              :variants variants :assessment scores :selected chosen :hybrid hybrid)))))


(magic-library-register
 'exploration
 '((magic-schema-fields . "Infer reusable semantic fields from examples.")
   (magic-variation-list . "Generate alternatives with explicit changes, risks and sources.")
   (magic-capability-ideas . "Discover possible uses for available capabilities."))
 '((magic-factor "Find semantic fields shared by the supplied examples." "purpose examples" ("schema_fields" "schema_fields_system") "purpose" procedure)
   (magic-simplify "Reduce complexity subject to a purpose." "purpose objects" ("variations" "variations_system") "purpose" procedure)
   (magic-reframe "Represent a problem in a different vocabulary." "purpose objects" ("variations" "variations_system") "purpose" procedure)
   (magic-discover-representation "Discover a schema and resolve its fields to source spans."
                                  "purpose examples" ("schema_fields" "schema_fields_system" "roles" "roles_system") "purpose")))

(provide 'magic-exploration)
;;; magic-exploration.el ends here
