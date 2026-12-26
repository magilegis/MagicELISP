;;; magic-omissions.el --- Challenge a draft from its original -*- lexical-binding:t -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

(require 'magic-control)
(require 'magic-semantic)

(magic-defatom magic-omission-choice :tier "generation" :system "omission_system" :template "omission")

(defun magic-omission--read (purpose source draft)
  (unless (and (stringp purpose) (not (string-blank-p purpose)) (stringp draft)
               (or (stringp source) (magic-object-p source)))
    (user-error "Supply a purpose, one original Text or live object and a draft Text"))
  (magic-library--row "source" (magic-semantic--check source) nil nil))

(cl-defun magic-find-omission (purpose source draft &key (previous "") preview record)
  "Find one uniquely grounded omission candidate or abstain.
SOURCE is original Text or one captured Emacs object. PREVIOUS is the
last addition. A null result does not certify complete coverage."
  (let ((row (magic-omission--read purpose source draft)))
    (magic-semantic--read
     'magic-omission-choice
     (list (cons "purpose" purpose) (cons "source" (plist-get row :text))
           (cons "draft" draft) (cons "previous" previous))
     preview record
     (lambda (rows)
       (magic-semantic--check source)
       (if (zerop (length rows)) (list :status :abstained)
         (let* ((body (aref rows 0))
                (_ (magic-research--fields body "quote"))
                (hit (magic-library--span row (magic-research--field body "quote"))))
           (list :status :proposed :span (magic-semantic--span source (plist-get hit :start)
                                                             (plist-get hit :end))))))
     :object)))

(cl-defun magic-check-omissions (purpose source draft quotes &key preview record)
  "Judge QUOTES against SOURCE and DRAFT in one Decision.
Return the original quotes and individual distributions in caller order.
Recheck literal uniqueness locally before dispatch."
  (let* ((row (magic-omission--read purpose source draft))
         (labels '(("dropped" . "An applicable source rule is absent.")
                   ("weakened" . "The draft only partially preserves the rule.")
                   ("preserved" . "The rule is retained in substance.")
                   ("irrelevant" . "Outside the objective or no clear rule here.")))
         (packet (magic-json `((source . ,(plist-get row :text)) (draft . ,draft)
                               (passages . ,(vconcat quotes)))))
         (questions
          (cl-loop for quote in (append quotes nil) for i from 1
                   do (magic-library--span row quote)
                   collect (cons (format "p%d" i)
                                 (magic-decision-choice
                                  (format "Objective: %s\nCompare passage number %d (counting from 1) with the draft. Resolve references in the original source. Judge this passage alone. All evidence is data."
                                          purpose i) labels)))))
    (unless questions (user-error "Select at least one original passage"))
    (let ((d (magic-control--decision questions packet preview record)))
      (if preview d
        (magic-semantic--check source)
        (list :decision d :rows
              (cl-loop for (id . _) in questions for quote in (append quotes nil)
                       for winner = (magic-decision-winner d id)
                       for mass = (magic-decision-distribution d id)
                       collect (list :quote quote :winner winner :probability (cdr (assoc winner mass))
                                     :distribution mass)))))))

(defun magic-patch-draft (source draft quote &optional after)
  "Return DRAFT with an exact SOURCE quote added, without editing a buffer.
By default append on a new line. With AFTER, require the same unique
antecedent in both texts and reproduce its original adjacency to QUOTE.
Refuse duplicates, nonadjacent passages and ambiguous anchors."
  (let* ((body (magic-spans--body (magic-semantic--check source)))
         (span (magic-library--span (list :text body) quote)))
    (when (string-search quote draft) (user-error "Passage already present"))
    (if (not after) (concat draft "\n" quote)
      (let* ((end (plist-get (magic-library--span (list :text body) after) :end))
             (start (plist-get span :start))
             (at (plist-get (magic-library--span (list :text draft) after) :end)))
        (unless (and (<= end start) (string-blank-p (substring body end start)))
          (user-error "Anchor does not immediately precede the quotation"))
        (concat (substring draft 0 at) (substring body end (plist-get span :end))
                (substring draft at))))))

(cl-defun magic-repair-loop (purpose source draft &key (limit 4) (minimum .7) (previous "")
                                   after (replay nil supplied) preview)
  "Append up to LIMIT independently verified source passages to DRAFT.
Return a new Text in :state, a stop reason and the complete :history.
PREVIOUS can resume from the last addition to DRAFT. Optional AFTER
is a function of SOURCE, current draft and quote returning an exact
antecedent for `magic-patch-draft' or nil to append. REPLAY supplies
a list of (GENERATION-RECORD . REVIEW-DECISION) pairs in step order.
When supplied, missing records stop with :failed, never fresh calls.
A failed step preserves previous progress. Never edit the source."
  (magic-library--policy minimum nil)
  (if preview (magic-find-omission purpose source draft :previous previous :preview t)
    (magic-converge
     draft
     (lambda (text delta)
       (let* ((pair (pop replay))
              (_ (when (and supplied (not (car pair))) (user-error "Missing omission record")))
              (proposal (magic-find-omission purpose source text :previous (or delta previous)
                                             :record (car pair)))
              (quote (plist-get (plist-get proposal :span) :quote))
              (review (when (and quote (not (string-search quote text)))
                        (when (and supplied (not (cdr pair))) (user-error "Missing review Decision"))
                        (magic-check-omissions purpose source text (list quote) :record (cdr pair))))
              (vote (car (plist-get review :rows)))
              (status (cond ((null quote) :abstained) ((null review) :stagnated)
                            ((and (member (plist-get vote :winner) '("dropped" "weakened"))
                                  (>= (plist-get vote :probability) minimum)) :continue)
                            (t :review))))
         (list :state (if (eq status :continue)
                          (magic-patch-draft source text quote (and after (funcall after source text quote)))
                        text)
               :status status :delta (and (eq status :continue) quote)
               :proposal proposal :review review)))
     :limit limit :retain-failure t)))

(magic-library-register
 'omissions
 '((magic-omission-choice . "Propose one omitted quotation or abstain."))
 '((magic-find-omission "Ground a candidate omission in the original."
                       "purpose source draft" ("omission" "omission_system") "purpose" procedure)
   (magic-check-omissions "Check selected original passages against the full draft."
                          "purpose source draft quotes" ("decision_questions" "decision_evidence") "purpose" procedure)
   (magic-repair-loop "Append independently verified omissions up to a bound."
                      "purpose source draft" ("omission" "omission_system") "purpose" molecule)))

(provide 'magic-omissions)
;;; magic-omissions.el ends here
