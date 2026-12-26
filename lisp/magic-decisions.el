;;; magic-decisions.el --- Decisions over ordinary Magic Atoms -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

(require 'magic)
(require 'subr-x)

(magic-defatom magic-decision-atom
  :tier "decision" :system "decision_questions" :template "decision_evidence"
  :on-unsupported "reject")

(cl-defstruct magic-decision
  "One explicit question group, its unmodified reply and decoded answers."
  questions text answers wire evidence call-id)

(defun magic-decision--fail (message &rest details)
  (signal 'magic-error (cons message details)))

(defun magic-decision-predicate (instructions positive negative)
  "Construct a binary question with POSITIVE and NEGATIVE descriptions."
  `((type . "noul") (instructions . ,instructions)
    (criteria (true_description . ,positive) (false_description . ,negative))))

(defun magic-decision-score (instructions levels)
  "Construct a score question with ordered LEVELS starting at zero."
  (unless (and (or (consp levels) (vectorp levels)) (> (length levels) 0)
               (cl-every #'stringp levels))
    (magic-decision--fail "Specify score levels in ascending order"))
  `((type . "score") (instructions . ,instructions) (criteria . ,(vconcat levels))))

(defun magic-decision-choice (instructions criteria)
  "Construct a choice question with an alist of label to description pairs."
  (unless (and (consp criteria)
               (cl-every (lambda (item)
                           (and (consp item) (stringp (car item))
                                (not (string-empty-p (car item))) (stringp (cdr item))))
                         criteria))
    (magic-decision--fail "Expected choice labels and descriptions"))
  `((type . "choice") (instructions . ,instructions) (criteria . ,criteria)))

(defun magic-decision--probability-p (p)
  (and (numberp p) (<= 0 p 1)))

(defun magic-decision--unique (value)
  ;; Native JSON parsers can silently keep only the last repeated key.
  (cond ((vectorp value) (mapc #'magic-decision--unique value))
        ((consp value)
         (let ((seen (make-hash-table :test 'equal :size (max 1 (length value)))))
           (dolist (item value)
             (when (gethash (car item) seen)
               (magic-decision--fail "Duplicate member" (car item)))
             (puthash (car item) t seen)
             (magic-decision--unique (cdr item)))))))

(defun magic-decision--parse (text &optional indexed)
  (let ((parsed (json-parse-string text :object-type 'hash-table))
        (json-object-type 'alist) (json-key-type 'string) (json-array-type 'vector))
    (let ((members (json-read-from-string text)))
      (magic-decision--unique members)
      (if indexed (cons parsed members) parsed))))

(defun magic-decision--validate (id question reply)
  (unless (and (hash-table-p question) (hash-table-p reply)
               (stringp (gethash "type" question))
               (equal (gethash "type" question) (gethash "type" reply)))
    (magic-decision--fail "Missing or mismatched answer type" id))
  (let ((confidence (gethash "confidence" reply :absent)))
    (unless (or (eq confidence :absent) (magic-decision--probability-p confidence))
      (magic-decision--fail "Invalid confidence" id)))
  (let ((kind (gethash "type" question)) (criteria (gethash "criteria" question)))
    (pcase kind
      ("noul"
       (unless (magic-decision--probability-p (gethash "noul" reply))
         (magic-decision--fail "Invalid predicate probability" id)))
      ((or "choice" "score")
       (let* ((mass (gethash "probabilities" reply))
              (keys (if (equal kind "choice")
                        (and (hash-table-p criteria) (hash-table-keys criteria))
                      (and (vectorp criteria)
                           (cl-loop for i below (length criteria) collect (number-to-string i)))))
              (total 0.0))
         (unless (and keys (hash-table-p mass) (= (length keys) (hash-table-count mass)))
           (magic-decision--fail "Incomplete distribution" id))
         (dolist (key keys)
           (let ((p (gethash key mass)))
             (unless (magic-decision--probability-p p)
               (magic-decision--fail "Missing or invalid probability" id key))
             (cl-incf total p)))
         (unless (<= (abs (- total 1)) 1e-6)
           (magic-decision--fail "Distribution does not sum to one" id))
         (if (equal kind "choice")
             (let ((legend (gethash "legend" reply :absent)))
               (unless (member (gethash "choice" reply) keys)
                 (magic-decision--fail "Unknown choice" id))
               (unless (or (eq legend :absent)
                           (and (hash-table-p legend) (= (hash-table-count legend) (length keys))
                                (cl-every (lambda (key)
                                            (and (stringp (gethash key criteria))
                                                 (equal (gethash key criteria) (gethash key legend))))
                                          keys)))
                 (magic-decision--fail "Choice legend differs from criteria" id)))
           (let ((score (gethash "score" reply))
                 (legend (gethash "legend" reply)))
             (unless (and (hash-table-p legend) (= (hash-table-count legend) (length keys))
                          (cl-loop for desc across criteria for i from 0
                                   always (and (stringp desc)
                                               (equal desc (gethash (number-to-string i) legend)))))
               (magic-decision--fail "Score legend differs from criteria" id))
             (unless (and (numberp score) (<= 0 score (1- (length keys))))
               (magic-decision--fail "Invalid score" id))))))
      (_ (magic-decision--fail "Unknown question type" id)))))

(define-error 'magic-decision-decode-error "Decision decoding failed" 'magic-error)

(defun magic-decision-error-text (condition)
  "Return the original reply from a `magic-decision-decode-error' CONDITION."
  (when (eq (car-safe condition) 'magic-decision-decode-error)
    (get (nth 2 condition) 'text)))

(defun magic-decision-replay (questions text &optional evidence call-id)
  "Decode retained TEXT against the original QUESTIONS without dispatch.
QUESTIONS may be the original system JSON string or the authored alist.
EVIDENCE and CALL-ID identify the retained observation when known.
On failure, recover TEXT with `magic-decision-error-text'."
  (car (magic-decision-index questions text evidence call-id)))

(defun magic-decision-index (questions text &optional evidence call-id)
  "Return (DECISION QUESTION-TABLE ORDERED-MEMBERS) from one validated read.
QUESTION-TABLE supports lookup, while ORDERED-MEMBERS preserves the
order of question and alternative keys. No inference takes place."
  (condition-case err
      (magic-decision--decode questions text evidence call-id)
    (error
     ;; Keep private reply text off the printed error and out of global state.
     (let ((ref (make-symbol "retained-reply")))
       (put ref 'text text)
       (signal 'magic-decision-decode-error
               (list (if (eq (car err) 'magic-error) (cadr err) (car err)) ref))))))

(defun magic-decision--decode (questions text evidence call-id)
  (let* ((wire (if (stringp questions) questions (magic-json questions)))
         (index (magic-decision--parse wire t))
         (group (car index))
         (answers (magic-decision--parse text)))
    (unless (and (hash-table-p group) (> (hash-table-count group) 0)
                 (hash-table-p answers) (= (hash-table-count answers) (hash-table-count group)))
      (magic-decision--fail "Answer IDs or answer shapes differ from request"))
    (maphash (lambda (id question)
               (magic-decision--validate id question (gethash id answers))) group)
    (list (make-magic-decision :questions questions :wire wire :text text :answers answers
                               :evidence evidence :call-id call-id)
          group (cdr index))))

(defun magic-decision--wire (questions)
  "Keep explicit JSON QUESTIONS verbatim.  Project alists canonically."
  (let* ((wire (cond ((stringp questions) questions)
                     ((and (consp questions)
                           (cl-every (lambda (entry)
                                       (and (consp entry) (stringp (car entry))
                                            (consp (cdr entry))))
                                     questions))
                      (magic-json questions))
                     (t (magic-decision--fail "Expected questions alist or JSON text"))))
         (group (magic-decision--parse wire)))
    (unless (and (hash-table-p group) (> (hash-table-count group) 0))
      (magic-decision--fail "Expected nonempty question object"))
    (maphash (lambda (id question)
               (unless (and (not (string-empty-p id)) (hash-table-p question))
                 (magic-decision--fail "Expected question ID and object" id)))
             group)
    wire))

(defun magic-decision-ask (questions evidence)
  "Ask QUESTIONS together about EVIDENCE in exactly one Atom call.
Pass a string containing ordered JSON for verbatim dispatch, or a nonempty
alist of string IDs and native questions for canonical `magic-json' order.
Return a `magic-decision'.  Do not split, retry or interpret its answers."
  (unless (stringp evidence) (magic-decision--fail "Expected text evidence"))
  (let* ((wire (magic-decision--wire questions))
         (provider magic-provider)
         call-id
         (magic-provider
          (when provider
            (lambda (bundle)
              (setq call-id (alist-get 'call_id bundle))
              (funcall provider bundle))))
         (text (magic-decision-atom :questions wire :evidence evidence))
         (decision (magic-decision-replay wire text evidence call-id)))
    (setf (magic-decision-questions decision) questions)
    decision))

(defun magic-decision-answer (decision id)
  "Get the full native answer for ID in DECISION, including distributions."
  (or (gethash id (magic-decision-answers decision))
      (magic-decision--fail "Missing question" id)))

(defun magic-decision-noul (decision id)
  "Read the native NOUL probability for ID without applying a threshold."
  (let ((p (gethash "noul" (magic-decision-answer decision id))))
    (unless (and (numberp p) (<= 0 p 1))
      (magic-decision--fail "Invalid noul probability" id))
    p))

(defun magic-decision-predicates (decision)
  "Return (ID . P) pairs for NOUL answers in recorded question order.
Skip other answer types. No sorting, threshold or normalization is applied."
  (let ((json-object-type 'alist) (json-key-type 'string) (json-array-type 'vector))
    (cl-loop for (id . _) in (json-read-from-string (magic-decision-wire decision))
             when (equal "noul" (gethash "type" (magic-decision-answer decision id)))
             collect (cons id (magic-decision-noul decision id)))))

(defun magic-decision-distribution (decision id)
  "Return the full label-to-probability alist of choice or score ID."
  (let ((mass (gethash "probabilities" (magic-decision-answer decision id))))
    (unless (hash-table-p mass) (magic-decision--fail "No distribution" id))
    (cl-loop for label being the hash-keys of mass using (hash-values p)
             collect (cons label p))))

(defun magic-decision--ordinal (decision id)
  (unless (equal (gethash "type" (magic-decision-answer decision id)) "score")
    (magic-decision--fail "Expected ordinal question" id))
  (magic-decision-distribution decision id))

(defun magic-decision-expectation (decision id)
  "Compute the mean ordinal level for ID from its original probabilities."
  (cl-loop for (key . p) in (magic-decision--ordinal decision id)
           sum (* (string-to-number key) p)))

(defun magic-decision-mass-at-least (decision id level)
  "Sum original probabilities at or above ordinal LEVEL, including LEVEL."
  (let ((distribution (magic-decision--ordinal decision id)))
    (unless (and (integerp level) (<= 0 level) (< level (length distribution)))
      (magic-decision--fail "Threshold outside score levels" id level))
    (cl-loop for (key . p) in distribution when (>= (string-to-number key) level) sum p)))

(defun magic-decision-winner (decision id)
  "Read the validated winning label for choice ID."
  (or (gethash "choice" (magic-decision-answer decision id))
      (magic-decision--fail "Expected choice" id)))

(cl-defstruct magic-selection
  "A choice plus the original host value and all evidence for the choice."
  decision label value)

(defun magic-decision-choose (instructions evidence options)
  "Choose among OPTIONS given INSTRUCTIONS and EVIDENCE.
Each option is (LABEL DESCRIPTION VALUE).  Only the two strings LABEL and
DESCRIPTION travel as criteria.  The returned `magic-selection' holds the
exact original VALUE, even when nil.  Supply an abstention option if desired."
  (unless (and (stringp instructions) (consp options))
    (magic-decision--fail "Expected instructions and nonempty options"))
  (let* ((criteria
          (mapcar (lambda (option)
                    (pcase option
                      (`(,(and label (pred stringp)) ,(and desc (pred stringp)) ,_)
                       (when (string-empty-p label)
                         (magic-decision--fail "Empty label"))
                       (cons label desc))
                      (_ (magic-decision--fail "Invalid choice option"))))
                  options))
         (decision (magic-decision-ask
                    `(("pick" . ,(magic-decision-choice instructions criteria))) evidence))
         (label (magic-decision-winner decision "pick"))
         (option (and (stringp label) (assoc label options))))
    (unless option (magic-decision--fail "Unknown choice" label))
    (make-magic-selection :decision decision :label label :value (nth 2 option))))

(defun magic-selection-probability (selection label)
  "Read LABEL's native choice probability, without renormalizing."
  (let* ((answer (magic-decision-answer (magic-selection-decision selection) "pick"))
         (mass (gethash "probabilities" answer))
         (p (and (hash-table-p mass) (gethash label mass))))
    (unless (and (numberp p) (<= 0 p 1))
      (magic-decision--fail "Missing or invalid choice probability" label))
    p))

(provide 'magic-decisions)
;;; magic-decisions.el ends here
