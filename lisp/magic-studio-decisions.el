;;; magic-studio-decisions.el --- Local readings of observed decisions -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; One recorded response.  Never invoke the Atom or modify the observation.
;;; Code:
(require 'magic-decisions)
(require 'magic-studio-value)
(autoload 'magic-studio-consequences "magic-studio-consequences" nil t)
(autoload 'magic-studio-related "magic-studio-related" nil t)
(defvar-local magic-studio-decisions--collection nil)
(require 'cl-lib)
(require 'subr-x)

(defvar magic-studio-decisions-events nil
  "Local stages [name wall-seconds Emacs-CPU-seconds success], newest first.
Outer stages include substeps.  No provider or inference time is implied.")

(defmacro magic-studio-decisions--time (name &rest body)
  (declare (indent 1))
  (let ((wall (gensym)) (cpu (gensym)) (ok (gensym)))
    `(let ((,wall (current-time)) (,cpu (current-cpu-time)) ,ok)
       (unwind-protect (prog1 (progn ,@body) (setq ,ok t))
         (push (vector ,name (float-time (time-since ,wall))
                       (float-time (time-subtract (current-cpu-time) ,cpu))
                       (or ,ok :false))
               magic-studio-decisions-events)))))

(defvar-local magic-studio-decisions--record nil)
(defvar-local magic-studio-decisions--wire nil)
(defvar-local magic-studio-decisions--evidence nil)
(defvar-local magic-studio-decisions--batch nil)
(defvar-local magic-studio-decisions--questions nil)
(defvar-local magic-studio-decisions--ids nil)
(defvar-local magic-studio-decisions--menus nil)

(defun magic-studio-decisions--ordered-ids (members)
  "Keep question and choice order from the validated request Text."
  (progn
    (setq magic-studio-decisions--menus (make-hash-table :test 'eq))
    (cl-loop for (id . definition) in members
             for question = (gethash id magic-studio-decisions--questions)
             when (equal (gethash "type" question) "choice")
             do (puthash question (mapcar #'car (cdr (assoc "criteria" definition)))
                         magic-studio-decisions--menus)
             collect id)))
(defvar-local magic-studio-decisions--id nil)
(defvar-local magic-studio-decisions--rules nil)
(defvar-local magic-studio-decisions--rows nil)
(defvar-local magic-studio-decisions--problem nil)

(defun magic-studio-decisions--text (key role)
  "Prefer a single materialized ROLE, then a component, then the named Hole."
  (let ((values (plist-get magic-studio-decisions--record :values)))
    (or (cl-loop for field in '(:messages :components)
                 for parts = (cl-loop for p in (plist-get magic-studio-decisions--record field)
                                      when (equal role (plist-get p :role))
                                      collect (plist-get p :text))
                 when parts return (if (cdr parts) :multiple (car parts)))
        (and (hash-table-p values) (gethash key values)))))

(defun magic-studio-decisions--decode ()
  (let ((answer (plist-get magic-studio-decisions--record :text)))
    (setq magic-studio-decisions--wire (magic-studio-decisions--text "questions" "system")
          magic-studio-decisions--evidence (magic-studio-decisions--text "evidence" "user")
          magic-studio-decisions--problem
          (cond
           ((not (stringp magic-studio-decisions--wire)) "No single retained question group.")
           ((not (stringp answer)) "No retained answer Text.")
           (t
            (condition-case err
                (let ((index
                       (magic-studio-decisions--time "validate-retained-answer"
                         (magic-decision-index magic-studio-decisions--wire answer
                                               magic-studio-decisions--evidence
                                               (plist-get magic-studio-decisions--record :id)))))
                  (setq magic-studio-decisions--batch (car index)
                        magic-studio-decisions--questions (cadr index)
                        magic-studio-decisions--ids
                        (magic-studio-decisions--time "index-questions"
                          (magic-studio-decisions--ordered-ids (nth 2 index)))
                        magic-studio-decisions--id (car magic-studio-decisions--ids))
                  nil)
              (magic-decision-decode-error
               (format "Cannot interpret this observation (%s)." (cadr err)))))))))

(defun magic-studio-decisions--answer ()
  (magic-decision-answer magic-studio-decisions--batch magic-studio-decisions--id))

(defun magic-studio-decisions--options (question)
  (let ((criteria (gethash "criteria" question)))
    (pcase (gethash "type" question)
      ("choice" (cl-loop for k in (or (and magic-studio-decisions--menus
                                            (gethash question magic-studio-decisions--menus))
                                       (hash-table-keys criteria))
                         collect (cons k (gethash k criteria))))
      ("score" (cl-loop for v across criteria for i from 0 collect (cons (number-to-string i) v)))
      ("noul" (cl-loop for k in '("true" "false")
                       collect (cons k (and (hash-table-p criteria)
                                            (gethash (concat k "_description") criteria))))))))

(defun magic-studio-decisions--rule ()
  (gethash magic-studio-decisions--id magic-studio-decisions--rules))

(defun magic-studio-decisions--project (answer rule)
  "Return the local calculation without changing ANSWER or RULE."
  (let* ((kind (gethash "type" answer))
         (cut (plist-get rule :cut))
         (excluded (plist-get rule :exclude))
         (mass (gethash "probabilities" answer))
         (remaining (and mass (cl-set-difference (hash-table-keys mass) excluded :test #'equal))))
    (cond
     ((and mass (null remaining)) "No eligible labels remain.")
     (cut
      (let* ((label (car cut)) (threshold (cdr cut))
             (probability
              (pcase kind
                ("noul" (gethash "noul" answer))
                ("score" (cl-loop for k in remaining
                                  when (>= (string-to-number k) (string-to-number label))
                                  sum (gethash k mass)))
                ("choice" (unless (member label excluded) (gethash label mass))))))
        (if (null probability) (format "%s is excluded." label)
          (let ((pass (>= probability threshold)))
            (concat (format "P(%s%s) = %s  %s  %s    %s"
                            (if (equal kind "score") "level ≥ " "") label probability
                            (if pass "≥" "<") threshold (if pass "passes" "below cutoff"))
                    (when (equal kind "choice")
                      (if (eq pass (equal label (gethash "choice" answer)))
                          " · agrees with winner test" " · differs from winner test")))))))
     ((and mass excluded)
      (let* ((best (cl-loop for k in remaining maximize (gethash k mass)))
             (leaders (cl-remove-if-not (lambda (k) (= (gethash k mass) best)) remaining)))
        (format "Highest remaining probability %s    %s%s" best
                (if (cdr leaders) "tie  " "") (string-join leaders ", "))))
     (t "No local rule applied."))))

(defun magic-studio-decisions--question ()
  (let* ((id magic-studio-decisions--id)
         (q (gethash id magic-studio-decisions--questions))
         (a (magic-studio-decisions--answer))
         (kind (gethash "type" a))
         (winner (gethash "choice" a))
         (rule (magic-studio-decisions--rule))
         (excluded (plist-get rule :exclude)))
    (insert (propertize (format "%s    %s    %d/%d" id kind
                                (1+ (cl-position id magic-studio-decisions--ids :test #'equal))
                                (length magic-studio-decisions--ids)) 'face 'bold)
            "\n" (format "%s" (or (gethash "instructions" q) "Instructions unavailable")) "\n\n"
            (propertize "Recorded   " 'face 'font-lock-keyword-face)
            (pcase kind
              ("choice" (format "winner %s" winner))
              ("score" (format "score %s" (gethash "score" a)))
              ("noul" (format "P(true) %s" (gethash "noul" a))))
            (if-let* ((c (gethash "confidence" a))) (format "    confidence %s" c) "") "\n"
            (propertize "Local      " 'face 'font-lock-keyword-face)
            (magic-studio-decisions--time "project"
              (magic-studio-decisions--project a rule))
            (if excluded "\nExcluded rows retain their original probabilities. No renormalization." "")
            "\n\n")
    (dolist (entry (magic-studio-decisions--options q))
      (let* ((start (point)) (key (car entry))
             (p (if (equal kind "noul")
                    (and (equal key "true") (gethash "noul" a))
                  (gethash key (gethash "probabilities" a)))))
        (push (cons key start) magic-studio-decisions--rows)
        (insert (propertize (format "%s %-12s  %s" (if (equal winner key) "★" " ")
                                    (or p "—") key)
                            'face (if (member key excluded) 'shadow 'bold))
                (if (member key excluded) "  [excluded]" "")
                "\n    " (format "%s" (or (cdr entry) "Description unavailable")) "\n")
        (put-text-property start (point) 'magic-decision-label key)))
    (setq magic-studio-decisions--rows (nreverse magic-studio-decisions--rows))))

(defun magic-studio-decisions--render (&optional label)
  (magic-studio-decisions--time "render"
    (let ((inhibit-read-only t))
      (erase-buffer)
      (setq magic-studio-decisions--rows nil)
      (insert (propertize "Decision   " 'face 'bold)
              (format "%s   %s\n" (plist-get magic-studio-decisions--record :atom)
                      (plist-get magic-studio-decisions--record :id))
              (if (stringp magic-studio-decisions--evidence)
                  "e  Retained evidence" "No single evidence Text retained")
              "     i  Questions     a  Answer     q  Quit\n\n")
      (if magic-studio-decisions--problem
          (insert magic-studio-decisions--problem "\nNo local calculation available.\n")
        (magic-studio-decisions--question))
      (goto-char (or (cdr (assoc label magic-studio-decisions--rows)) (point-min)))
      (set-buffer-modified-p nil))))

(defun magic-studio-decisions--require ()
  (when magic-studio-decisions--problem (user-error "%s" magic-studio-decisions--problem)))

(defun magic-studio-decisions-move (step)
  "Move STEP questions, or select by ID for zero STEP."
  (interactive (list (pcase (key-description (this-command-keys-vector))
                       ("n" 1) ("p" -1) (_ 0))))
  (magic-studio-decisions--require)
  (let* ((ids magic-studio-decisions--ids)
         (pos (cl-position magic-studio-decisions--id ids :test #'equal)))
    (setq magic-studio-decisions--id
          (if (zerop step) (completing-read "Question: " ids nil t nil 'no-history)
            (nth (mod (+ pos step) (length ids)) ids)))
    (magic-studio-decisions--render)))

(defun magic-studio-decisions-next-label ()
  "Move to the next recorded option, wrapping at the end."
  (interactive)
  (magic-studio-decisions--require)
  (goto-char (cdr (or (cl-find-if (lambda (r) (> (cdr r) (point))) magic-studio-decisions--rows)
                      (car magic-studio-decisions--rows)))))

(defun magic-studio-decisions--label ()
  (magic-studio-decisions--require)
  (or (get-text-property (point) 'magic-decision-label)
      (completing-read "Label: " magic-studio-decisions--rows nil t nil 'no-history)))

(defun magic-studio-decisions--set (key value label)
  (puthash magic-studio-decisions--id
           (plist-put (copy-sequence (magic-studio-decisions--rule)) key value)
           magic-studio-decisions--rules)
  (magic-studio-decisions--render label))

(defun magic-studio-decisions-threshold (label probability)
  "Test LABEL against PROBABILITY.  Scores use the inclusive upper tail."
  (interactive
   (progn (magic-studio-decisions--require)
          (let ((key (if (gethash "noul" (magic-studio-decisions--answer)) "true"
                       (magic-studio-decisions--label))))
            (list key (read-number (format "Minimum probability for %s (0–1): " key))))))
  (magic-studio-decisions--require)
  (unless (and (assoc label magic-studio-decisions--rows) (numberp probability)
               (or (not (gethash "noul" (magic-studio-decisions--answer))) (equal label "true"))
               (<= 0 probability 1))
    (user-error "Choose a recorded label and a probability in [0,1]"))
  (magic-studio-decisions--set :cut (cons label probability) label))

(defun magic-studio-decisions-exclude (label)
  "Toggle LABEL in this question's local exclusion set."
  (interactive (list (magic-studio-decisions--label)))
  (magic-studio-decisions--require)
  (when (gethash "noul" (magic-studio-decisions--answer))
    (user-error "A predicate has one reported probability. Use t"))
  (unless (assoc label magic-studio-decisions--rows) (user-error "Unknown label"))
  (let ((excluded (plist-get (magic-studio-decisions--rule) :exclude)))
    (magic-studio-decisions--set :exclude
      (if (member label excluded) (remove label excluded) (cons label excluded)) label)))

(defun magic-studio-decisions-reset (&optional cutoff-only)
  "Clear this question's local rule, or just its cutoff when CUTOFF-ONLY."
  (interactive)
  (magic-studio-decisions--require)
  (let ((key (get-text-property (point) 'magic-decision-label)))
    (if cutoff-only (magic-studio-decisions--set :cut nil key)
      (remhash magic-studio-decisions--id magic-studio-decisions--rules)
      (magic-studio-decisions--render key))))

(defun magic-studio-decisions-inspect (part)
  "Inspect retained PART in the value viewer."
  (interactive (list (pcase (key-description (this-command-keys-vector))
                       ("e" "evidence") ("i" "questions") (_ "answer"))))
  (let ((text (pcase part
                ("evidence" magic-studio-decisions--evidence)
                ("questions" magic-studio-decisions--wire)
                ("answer" (plist-get magic-studio-decisions--record :text)))))
    (unless (stringp text) (user-error "No single retained %s Text" part))
    (magic-studio-value-open part text)))

(defvar-keymap magic-studio-decisions-mode-map
  :parent special-mode-map
  "n" #'magic-studio-decisions-move "p" #'magic-studio-decisions-move
  "c" #'magic-studio-consequences "o" #'magic-studio-related
  "j" #'magic-studio-decisions-move "TAB" #'magic-studio-decisions-next-label
  "t" #'magic-studio-decisions-threshold "x" #'magic-studio-decisions-exclude
  "w" (lambda () (interactive) (magic-studio-decisions-reset t))
  "r" #'magic-studio-decisions-reset "i" #'magic-studio-decisions-inspect
  "e" #'magic-studio-decisions-inspect "a" #'magic-studio-decisions-inspect)

(define-derived-mode magic-studio-decisions-mode special-mode "Magic Decisions"
  "Explore one retained decision, with separate rules per question."
  (setq-local truncate-lines nil
              header-line-format
              " n/p question   TAB label   o related   c consequences   t cutoff   x exclude   w clear cutoff   r reset"))

(defun magic-studio-decisions-open (record &optional collection)
  "Display retained history RECORD and return its local decision buffer.
COLLECTION supplies related records from the current reading or history."
  (magic-studio-decisions--time "open"
    (let ((buf (generate-new-buffer "*Magic Decisions*")) ok)
      (unwind-protect
          (progn
            (with-current-buffer buf
              (magic-studio-decisions-mode)
              (setq magic-studio-decisions--collection (or collection (list record))
                    magic-studio-decisions--record record
                    magic-studio-decisions--rules (make-hash-table :test 'equal))
              (magic-studio-decisions--time "read-observation" (magic-studio-decisions--decode))
              (magic-studio-decisions--render))
            (magic-studio-decisions--time "display" (pop-to-buffer buf))
            (setq ok t)
            buf)
        (unless ok (kill-buffer buf))))))

(provide 'magic-studio-decisions)
;;; magic-studio-decisions.el ends here
