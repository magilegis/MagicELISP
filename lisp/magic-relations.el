;;; magic-relations.el --- Join two directions of one Decision -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; The caller chooses two sets of IDs and the meaning of abstention.
;; All calculations are local. Keep objects, choices and their original
;; distributions available to ordinary Lisp alongside the derived scores.
;;; Code:
(require 'magic-decisions)
(require 'cl-lib)
(require 'ring)

(defvar magic-relations-events (make-ring 128)
  "Recent [stage wall-seconds Emacs-CPU-seconds completed] samples.
Join time includes preparation and aggregation. No inference takes place.")

(defmacro magic-relations--time (stage &rest body)
  (declare (indent 1))
  (let ((wall (gensym)) (cpu (gensym)) (ok (gensym)))
    `(let ((,wall (current-time)) (,cpu (current-cpu-time)) ,ok)
       (unwind-protect (prog1 (progn ,@body) (setq ,ok t))
         (ring-insert magic-relations-events
                      (vector ,stage (float-time (time-since ,wall))
                              (float-time (time-subtract (current-cpu-time) ,cpu))
                              ,ok))))))

(defun magic-relations--ids (collection)
  (let ((ids (if (hash-table-p collection)
                 (sort (hash-table-keys collection) #'string-version-lessp)
               collection)))
    (unless (and (consp ids) (proper-list-p ids) (cl-every #'stringp ids)
                 (= (length ids) (length (delete-dups (copy-sequence ids)))))
      (user-error "Supply distinct string IDs as a nonempty list or hash table"))
    ids))

(defun magic-relations--choice (decision id collection)
  (list :id id :object (if (hash-table-p collection) (gethash id collection) id)
        :winner (magic-decision-winner decision id)
        :distribution (magic-decision-distribution decision id)))

(defun magic-relations--probability (decision id label)
  (or (gethash label (gethash "probabilities" (magic-decision-answer decision id)))
      (user-error "Choice %s does not offer %s" id label)))

(defun magic-relations-options (decision id &optional hide)
  "Order the original probabilities of choice ID in DECISION, largest first.
HIDE is a list of labels to omit from this display only. Never renormalize."
  (magic-relations--time 'options
    (magic-decision-winner decision id)
    (cl-stable-sort
     (cl-remove-if (lambda (entry) (member (car entry) hide))
                   (magic-decision-distribution decision id))
     #'> :key #'cdr)))

(defun magic-relations (decision forward reverse labels &optional abstain)
  "Join FORWARD classifications and REVERSE nominations in one DECISION.
Each collection is a list of question IDs or a hash table from string ID
to original object. Each forward question must offer all selected LABELS.
Each reverse question must offer each forward ID and, if supplied, the
ABSTAIN label. Other options remain in the full distributions.

Return one plist per forward ID with :id, :object, :winner, :distribution,
:mass for LABELS, winning :nominations, :max and :sum of reverse support,
and :links in reverse ID order. Each link retains the reverse question's
ID, object, winner and distribution plus :probability for this forward
ID, :abstention probability and :abstained flag. A sum across questions
is a score, not a probability. Treat shared objects as read-only."
  (magic-relations--time 'join
    (let* ((ids (magic-relations--ids forward))
           (questions (magic-relations--ids reverse))
           (selected (magic-relations--ids labels))
           (choices
            (magic-relations--time 'reverse
              (when (or (member abstain ids) (cl-intersection ids questions :test #'equal))
                (user-error "Forward IDs must be distinct from reverse IDs and abstention"))
              (cl-loop for q in questions
                       for row = (magic-relations--choice decision q reverse)
                       collect (append row
                                       (list :abstained (equal (plist-get row :winner) abstain)
                                             :abstention (and abstain
                                                              (magic-relations--probability
                                                               decision q abstain))))))))
      (magic-relations--time 'aggregate
        (cl-loop for id in ids
                 for row = (magic-relations--choice decision id forward)
                 for mass = (cl-loop for key in selected
                                     sum (magic-relations--probability decision id key))
                 for links = (cl-loop for choice in choices
                                      for q = (plist-get choice :id)
                                      for p = (magic-relations--probability decision q id)
                                      collect (cons :probability (cons p choice)))
                 collect (append row
                                 (list :mass mass :links links
                                       :nominations (cl-loop for link in links
                                                             when (equal id (plist-get link :winner))
                                                             collect (plist-get link :id))
                                       :max (cl-loop for link in links maximize (plist-get link :probability))
                                       :sum (cl-loop for link in links sum (plist-get link :probability)))))))))

(defun magic-relations-rank (rows &optional objective)
  "Return ROWS in descending order, without changing their original order.
OBJECTIVE is a numeric plist key (default :mass) or a unary function
scored once per row. Ties keep input order. Also works on :links."
  (magic-relations--time 'rank
    (let ((scored
           (cl-loop for row in rows
                    for score = (if (or (not objective) (keywordp objective))
                                    (plist-get row (or objective :mass))
                                  (funcall objective row))
                    unless (numberp score) do (user-error "Expected a numeric objective")
                    collect (cons score row))))
      (mapcar #'cdr (cl-stable-sort scored #'> :key #'car)))))

(provide 'magic-relations)
;;; magic-relations.el ends here
