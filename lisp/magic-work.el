;;; magic-work.el --- Documents, commitments and continuity -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

(require 'magic-library)

(magic-defatom magic-work-tasks
  :tier "generation" :system "work_tasks_system" :template "work_tasks")
(magic-defatom magic-work-dependencies
  :tier "generation" :system "work_dependencies_system" :template "work_dependencies")
(magic-defatom magic-work-commitments
  :tier "generation" :system "work_commitments_system" :template "work_commitments")
(magic-defatom magic-work-followups
  :tier "generation" :system "work_followups_system" :template "work_followups")
(magic-defatom magic-work-edit-sites
  :tier "generation" :system "work_edit_sites_system" :template "work_edit_sites")
(magic-defatom magic-work-replacements
  :tier "generation" :system "work_replacements_system" :template "work_replacements")
(magic-defatom magic-work-prose
  :tier "generation" :system "work_prose_system" :template "work_prose")
(magic-defatom magic-work-translations
  :tier "generation" :system "work_translations_system" :template "work_translations")
(magic-defatom magic-work-checkpoints
  :tier "generation" :system "work_checkpoints_system" :template "work_checkpoints")
(magic-defatom magic-work-briefing
  :tier "generation" :system "work_briefing_system" :template "work_briefing")

(defconst magic-work--atoms
  '((magic-work-tasks . "Find concrete work and distinguish completed or externally blocked steps.")
    (magic-work-dependencies . "Identify necessary direct dependencies among extracted tasks.")
    (magic-work-commitments . "Separate actual promises, explicit requests and unresolved requirements.")
    (magic-work-followups . "Find later evidence of fulfillment, withdrawal, change or partial progress.")
    (magic-work-edit-sites . "Locate exact passages needing a specific change to a note.")
    (magic-work-replacements . "Draft targeted replacements against verified source anchors.")
    (magic-work-prose . "Identify translatable fragments around code, names and protected literals.")
    (magic-work-translations . "Translate individually anchored passages in context.")
    (magic-work-checkpoints . "Identify completed work, unresolved risks and the current direction.")
    (magic-work-briefing . "Write a re-entry brief tied to specific checkpoints.")))

(defconst magic-work--molecules
  '((magic-work-frontier "Compute ready work, cycle members and the immediate effect of one completion."
     "query objects &key describe text preview"
     ("work_tasks_system" "work_tasks" "work_dependencies_system" "work_dependencies") "instruction")
    (magic-work-reconcile "Match obligations to later evidence, retaining unresolved items."
     "query objects &key describe text preview"
     ("work_commitments_system" "work_commitments" "work_followups_system" "work_followups") "instruction")
    (magic-work-revise "Propose disjoint edits to notes and assemble complete source-preserving drafts."
     "query objects &key describe text preview keep"
     ("work_edit_sites_system" "work_edit_sites" "work_replacements_system" "work_replacements") "instruction")
    (magic-work-translate "Translate selected prose while protecting literals and line endings."
     "query objects &key describe text preview keep"
     ("work_prose_system" "work_prose" "work_translations_system" "work_translations") "instruction")
    (magic-work-resume "Build a dated re-entry brief with the original supporting passages."
     "query objects &key describe text preview"
     ("work_checkpoints_system" "work_checkpoints" "work_briefing_system" "work_briefing") "instruction")))

(defun magic-work--fields (obj &rest names)
  "Read exactly NAMES from one JSON object.  Keep untrusted keys as strings."
  (unless (and (hash-table-p obj) (= (length names) (hash-table-count obj)))
    (user-error "Expected fields %s" (string-join names ", ")))
  (mapcar (lambda (name)
            (let ((text (gethash name obj)))
              (unless (and (stringp text) (not (string-blank-p text)))
                (user-error "Expected nonempty text for %s" name))
              text))
          names))

(defun magic-work--array (value)
  (unless (vectorp value) (user-error "Expected a JSON array"))
  (append value nil))

(defun magic-work--lookup (rows key id)
  (or (seq-find (lambda (row) (equal (plist-get row key) id)) rows)
      (user-error "Unknown source or passage %S" id)))

(defun magic-work--anchor (rows id quote)
  (let ((row (magic-work--lookup rows :id id)))
    (append (magic-library--span row quote)
            (list :quote quote :order (plist-get row :order)
                  :direct (let ((obj (plist-get row :object)))
                            (and (magic-object-p obj)
                                 (equal (magic-object-text obj) (plist-get row :text)) obj))))))

(defun magic-work--items (value rows kinds)
  (let (seen)
    (cl-loop for entry in (magic-work--array value) for n from 1
             for (id quote kind note) = (magic-work--fields entry "id" "quote" "kind" "note")
             for span = (magic-work--anchor rows id quote)
             do (unless (member kind kinds) (user-error "Unexpected passage category %S" kind))
             (when (member (cons id quote) seen) (user-error "Repeated source passage"))
             (push (cons id quote) seen)
             collect (append span (list :key (format "p%d" n) :kind kind :note note)))))

(defun magic-work--project (items)
  (vconcat (cl-loop for item in items
                    collect `((item . ,(plist-get item :key)) (id . ,(plist-get item :id))
                              (kind . ,(plist-get item :kind)) (quote . ,(plist-get item :quote))
                              (note . ,(plist-get item :note))))))

(defun magic-work--context (query rows keep &optional items)
  (magic-library--stage "work project evidence"
    (list
     (cons "instruction" query)
     (cons "evidence"
           (magic-json
            `((sources . ,(vconcat
                           (cl-loop for row in rows
                                    collect `((id . ,(plist-get row :id))
                                              (label . ,(plist-get row :label))
                                              (text . ,(plist-get row :text))))))
              (protected . ,(vconcat keep))
              ,@(when items `((items . ,(magic-work--project items))))))))))

(defun magic-work--run (query objects describe text preview first second kinds finish
                              &optional keep)
  (magic-library--stage "work program"
    (unless (and (stringp query) (not (string-blank-p query))
                 (or (consp objects) (and (vectorp objects) (> (length objects) 0)))
                 (sequencep keep) (not (stringp keep))
                 (seq-every-p (lambda (x) (and (stringp x) (> (length x) 0))) keep))
      (user-error "Supply a request, sources and optional nonempty protected strings"))
    (let* ((rows (cl-loop for obj in (append objects nil) for n from 1
                          collect (append (list :order n)
                                          (magic-library--row (format "s%04d" n) obj describe text))))
           (context (magic-work--context query rows keep)))
      (if preview (magic-library-prepare first context)
        (let ((raw (magic-library-call first context)) items next result)
          (setq result
                (condition-case err
                    (progn
                      (setq items
                            (magic-library--stage "work resolve passages"
                              (magic-work--items (magic-decision--parse raw) rows kinds)))
                      (when (and items (memq second '(magic-work-replacements magic-work-translations)))
                        (magic-work--check-sites items rows keep (eq second 'magic-work-translations)))
                      (unless items '(:status :abstained)))
                  ((user-error json-error magic-error)
                   (list :status :invalid :problem (error-message-string err)))))
          (unless result
            ;; Provider errors propagate normally, including an exhausted budget.
            (setq next (magic-library-call second (magic-work--context query rows keep items))
                  result
                  (condition-case err
                      (magic-library--stage "work verify continuation"
                        (funcall finish (magic-decision--parse next) items rows))
                    ((user-error json-error magic-error)
                     (list :status :invalid :problem (error-message-string err))))))
          (append result (list :query query :sources rows :items items
                               :observations (cons (cons first raw)
                                                   (when next (list (cons second next)))))))))))

(defun magic-work--graph (value items _rows)
  "Compute the effect of completing one ready task without cascading it."
  (magic-library--stage "work analyze dependencies"
    (let ((incoming (make-hash-table :test 'equal)) edges ready cycles)
      (dolist (entry (magic-work--array value))
        (pcase-let* ((`(,before ,after ,reason) (magic-work--fields entry "before" "after" "reason"))
                     (a (magic-work--lookup items :key before))
                     (b (magic-work--lookup items :key after)))
          (when (or (eq a b) (seq-some (lambda (edge) (and (eq a (car edge))
                                                           (eq b (cadr edge)))) edges))
            (user-error "Self or repeated dependency"))
          (push (list a b reason) edges)
          (unless (or (equal (plist-get a :kind) "done") (equal (plist-get b :kind) "done"))
            (push before (gethash after incoming)))))
      (dolist (item items)
        (let* ((id (plist-get item :key)) (todo (copy-sequence (gethash id incoming))) seen)
          (when (and (null todo) (equal (plist-get item :kind) "task")) (push item ready))
          ;; A task downstream of a cycle is not itself a cycle member.
          (while todo
            (let ((key (pop todo)))
              (cond ((equal key id) (push item cycles) (setq todo nil))
                    ((not (member key seen))
                     (push key seen)
                     (setq todo (append (gethash key incoming) todo))))))))
      (setq ready (nreverse ready) cycles (nreverse cycles))
      (let ((effects
             (cl-loop for row in ready
                      collect (cons row
                                    (seq-filter
                                     (lambda (item)
                                       (and (equal (plist-get item :kind) "task")
                                            (equal (gethash (plist-get item :key) incoming)
                                                   (list (plist-get row :key))))) items)))))
        (list :status :ok :ready ready :cycles cycles :edges (nreverse edges) :unlocks effects
              :summary (concat
                        (format "Conditional on the inferred dependencies · %d ready · %d in cycles"
                                (length ready) (length cycles))
                        (mapconcat (lambda (effect)
                                     (concat "\n" (plist-get (car effect) :note)
                                             (mapconcat (lambda (r) (concat "\n  → " (plist-get r :note)))
                                                        (cdr effect) "")))
                                   effects "")
                        (mapconcat (lambda (item)
                                     (cond ((memq item cycles)
                                            (concat "\nCycle · " (plist-get item :note)))
                                           ((equal (plist-get item :kind) "waiting")
                                            (concat "\nWaiting · " (plist-get item :note)))
                                           (t "")))
                                   items "")))))))

(cl-defun magic-work-frontier (query objects &key describe text preview)
  "Find candidate steps for QUERY and calculate immediate dependency effects."
  (magic-work--run query objects describe text preview
                   'magic-work-tasks 'magic-work-dependencies '("task" "waiting" "done")
                   #'magic-work--graph))

(defun magic-work-ready-after (plan completed)
  "Return ready task items if COMPLETED were finished, using PLAN locally.
Supply original items from PLAN.  This changes no task or inference result.
External waits still block progress unless explicitly included in COMPLETED."
  (magic-library--stage "work hypothetical completions"
    (let ((items (plist-get plan :items)) (blocked (make-hash-table :test 'eq)))
      (unless (and (eq (plist-get plan :status) :ok) (plist-member plan :edges)
                   (cl-every (lambda (item) (memq item items)) completed))
        (user-error "Expected a frontier and original items from the same observation"))
      (dolist (edge (plist-get plan :edges))
        (unless (or (memq (car edge) completed) (equal (plist-get (car edge) :kind) "done"))
          (puthash (cadr edge) t blocked)))
      (cl-loop for item in items
               when (and (equal (plist-get item :kind) "task")
                         (not (memq item completed)) (not (gethash item blocked)))
               collect item))))

(defun magic-work--ledger (value items rows)
  (magic-library--stage "work reconcile later evidence"
    (let (updates)
      (dolist (entry (magic-work--array value))
        (pcase-let* ((`(,key ,status ,id ,quote ,note)
                      (magic-work--fields entry "item" "status" "id" "quote" "note"))
                     (item (magic-work--lookup items :key key))
                     (span (magic-work--anchor rows id quote)))
          (unless (and (> (plist-get span :order) (plist-get item :order))
                       (member status '("fulfilled" "withdrawn" "partial" "changed"))
                       (not (assoc key updates)))
            (user-error "Expected one later update per commitment"))
          (push (cons key (append span (list :status status :note note))) updates)))
      (let* ((ledger (cl-loop for item in items
                              collect (cons item (cdr (assoc (plist-get item :key) updates)))))
             (open (cl-loop for (item . update) in ledger
                            unless (member (plist-get update :status) '("fulfilled" "withdrawn"))
                            collect item)))
        (list :status :ok :ledger ledger :open open
              :summary (mapconcat
                        (lambda (row)
                          (let ((obligation (car row)) (update (cdr row)))
                            (concat (plist-get obligation :key) " · "
                                    (plist-get obligation :id) " · " (plist-get obligation :note)
                                    (if update
                                        (format "\n  Later %s · %s · %s\n  %s"
                                                (plist-get update :id) (plist-get update :status)
                                                (plist-get update :note) (plist-get update :quote))
                                      "\n  Unresolved in these records"))))
                        ledger "\n"))))))

(cl-defun magic-work-reconcile (query objects &key describe text preview)
  "Reconcile obligations against later OBJECTS, supplied oldest first."
  (magic-work--run query objects describe text preview
                   'magic-work-commitments 'magic-work-followups '("promise" "request" "requirement")
                   #'magic-work--ledger))

(defun magic-work--brief (value items _rows)
  (let* ((answer (and (hash-table-p value) (gethash "answer" value)))
         (basis (and answer (magic-work--array (gethash "basis" value)))))
    (unless (and (stringp answer) (not (string-blank-p answer))
                 (= (hash-table-count value) 2) basis
                 (= (length basis) (length (delete-dups (copy-sequence basis)))))
      (user-error "Expected a brief with distinct passage IDs"))
    (list :status :ok :answer answer
          :references (mapcar (lambda (id) (magic-work--lookup items :key id)) basis))))

(cl-defun magic-work-resume (query objects &key describe text preview)
  "Extract checkpoints and brief a returning reader.  Supply oldest sources first."
  (magic-work--run query objects describe text preview
                   'magic-work-checkpoints 'magic-work-briefing '("done" "open" "constraint" "risk")
                   #'magic-work--brief))

(defun magic-work--sites (items row)
  (sort (cl-loop for item in items
                 when (equal (plist-get item :id) (plist-get row :id)) collect item)
        (lambda (a b) (< (plist-get a :start) (plist-get b :start)))))

(defun magic-work--check-sites (items rows keep translate)
  "Reject ambiguous or forbidden changes before asking for replacements."
  (magic-library--stage "work protect anchors"
    (dolist (row rows)
      (let ((last 0) (text (plist-get row :text)))
        (dolist (site (magic-work--sites items row))
          (let ((start (plist-get site :start)) (end (plist-get site :end)))
            (when (< start last) (user-error "Overlapping passages"))
            (when (and translate (string-match-p "[\r\n]" (plist-get site :quote)))
              (user-error "A translation crosses a line ending"))
            (dolist (literal keep)
              ;; Include partial overlaps across either edge of a site.
              (let ((pos (string-search literal text (max 0 (1+ (- start (length literal)))))))
                (when (and pos (< pos end)) (user-error "Protected literal intersects an edit"))))
            (setq last end)))))))

(defun magic-work--drafts (value items rows translate)
  "Match edits by local key, then splice original Text in source order."
  (magic-library--stage "work assemble drafts"
    (let ((edits (make-hash-table :test 'equal)) drafts)
      (dolist (entry (magic-work--array value))
        (pcase-let* ((`(,key ,new) (magic-work--fields entry "item" "replacement"))
                     (site (magic-work--lookup items :key key)))
          (when (or (gethash key edits) (equal (plist-get site :quote) new)
                    (and translate (string-match-p "[\r\n]" new)))
            (user-error "Duplicate, unchanged or invalid replacement for %s" key))
          (puthash key new edits)))
      (cond
       ((zerop (hash-table-count edits)) '(:status :abstained))
       ((/= (hash-table-count edits) (length items)) (user-error "Incomplete replacement set"))
       (t
        (dolist (row rows)
          (let ((pos 0) (original (plist-get row :text)) changes parts)
            (dolist (site (magic-work--sites items row))
              (let ((new (gethash (plist-get site :key) edits)))
                (push (substring original pos (plist-get site :start)) parts)
                (push new parts)
                (push (append site (list :replacement new)) changes)
                (setq pos (plist-get site :end))))
            (push (substring original pos) parts)
            (push (list :id (plist-get row :id) :object (plist-get row :object)
                        :edits (nreverse changes) :text (mapconcat #'identity (nreverse parts) ""))
                  drafts)))
        (setq drafts (nreverse drafts))
        (list :status :ok :drafts drafts
              :answer (mapconcat (lambda (d) (plist-get d :text)) drafts "\n\n")))))))

(cl-defun magic-work-revise (query objects &key describe text preview keep)
  "Identify exact note passages, then propose complete drafts, preserving KEEP."
  (magic-work--run query objects describe text preview
                   'magic-work-edit-sites 'magic-work-replacements '("clarify" "correct" "condense")
                   (lambda (value items rows) (magic-work--drafts value items rows nil)) keep))

(cl-defun magic-work-translate (query objects &key describe text preview keep)
  "Translate prose within lines.  KEEP is a sequence of protected literals."
  (magic-work--run query objects describe text preview
                   'magic-work-prose 'magic-work-translations '("heading" "prose" "caption")
                   (lambda (value items rows) (magic-work--drafts value items rows t)) keep))

(defun magic-work-visit (passage)
  "Visit PASSAGE in its original native Emacs span after rechecking the quote.
Only direct, untransformed buffer ranges have source coordinates."
  (magic-library--stage "work visit passage"
    (let* ((object (plist-get passage :object)) (quote (plist-get passage :quote))
           (start (plist-get passage :start)) (end (plist-get passage :end)))
      (unless (and (magic-object-p object) (not (eq (magic-object-kind object) 'dired))
                   (integerp start) (integerp end) (<= 0 start end (length (magic-object-text object)))
                   (equal quote (substring (magic-object-text object) start end))
                   (eq object (plist-get passage :direct)))
        (user-error "Passage requires the original untransformed buffer capture"))
      (magic-object-visit object)
      (goto-char (+ (magic-object-start object) start))
      (cons (point) (+ (magic-object-start object) end)))))

(magic-library-register 'work magic-work--atoms magic-work--molecules)
(provide 'magic-work)
;;; magic-work.el ends here
