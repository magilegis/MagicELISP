;;; magic-studio-consequences.el --- Explore cuts on one retained Decision -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

(require 'magic-studio-decisions)
(require 'crm)

(defvar-local magic-studio-consequences--source nil)
(defvar-local magic-studio-consequences--batch nil)
(defvar-local magic-studio-consequences--questions nil)
(defvar-local magic-studio-consequences--origin nil)
(defvar-local magic-studio-consequences--groups nil)
(defvar-local magic-studio-consequences--group nil)
(defvar-local magic-studio-consequences--subset nil)
(defvar-local magic-studio-consequences--options nil)
(defvar-local magic-studio-consequences--base nil)
(defvar-local magic-studio-consequences--policy nil)
(defvar-local magic-studio-consequences--verdict nil)
(defvar-local magic-studio-consequences--original-order nil)
(defvar-local magic-studio-consequences--positions nil)

(defun magic-studio-consequences--signature (question)
  "Group predicates by type and choices by exact label/description pairs."
  (pcase (gethash "type" question)
    ("noul" 'noul)
    ("choice"
     (let ((options (magic-studio-decisions--options question)))
       (when (cl-every (lambda (item) (stringp (cdr item))) options)
         (sort options (lambda (a b) (string< (car a) (car b)))))))))

(defun magic-studio-consequences--groups (ids questions)
  "Group questions in the validated request order supplied by Decisions."
  (magic-studio-decisions--time "consequences-group"
    (let ((table (make-hash-table :test 'equal)) order)
      (dolist (id ids)
        (let ((signature (magic-studio-consequences--signature (gethash id questions))))
          (when signature
            (unless (gethash signature table) (push signature order))
            (push id (gethash signature table)))))
      (mapcar (lambda (k) (cons k (nreverse (gethash k table)))) (nreverse order)))))

(defun magic-studio-consequences--activate (family focus)
  (let* ((answer (magic-decision-answer magic-studio-consequences--batch focus))
         (winner (or (gethash "choice" answer) "true")))
    (setq magic-studio-consequences--group (cdr family)
          magic-studio-consequences--subset (cdr family)
          magic-studio-consequences--options (and (listp (car family)) (car family))
          magic-studio-consequences--base (cons (list winner) 0.5)
          magic-studio-consequences--policy magic-studio-consequences--base
          magic-studio-consequences--verdict nil)
    (magic-studio-consequences--render focus)))

(defun magic-studio-consequences-next-group ()
  "Switch to the next compatible family with its own starting policy."
  (interactive)
  (let* ((groups magic-studio-consequences--groups)
         (index (cl-position magic-studio-consequences--group groups :key #'cdr))
         (next (nth (mod (1+ index) (length groups)) groups)))
    (unless (cdr groups) (user-error "Only one compatible group in this call"))
    (magic-studio-consequences--activate next (cadr next))))

(defun magic-studio-consequences--mass (id labels)
  (let ((answer (magic-decision-answer magic-studio-consequences--batch id)))
    (or (gethash "noul" answer)
        (cl-loop for k in labels sum (gethash k (gethash "probabilities" answer))))))

(defun magic-studio-consequences--rank (policy &optional verdict)
  "Rank included questions first, then by mass, preserving ties in wire order.
Each row is (ID MASS INCLUDED).  A local VERDICT changes only membership."
  (magic-studio-decisions--time "consequences-rank"
    (let ((labels (car policy)) (cut (cdr policy)))
      (cl-stable-sort
       (cl-loop for id in magic-studio-consequences--subset
                for p = (magic-studio-consequences--mass id labels)
                collect (list id p (if (equal id (car verdict))
                                       (and (member (cdr verdict) labels) t)
                                     (>= p cut))))
       (lambda (a b)
         (if (eq (nth 2 a) (nth 2 b)) (> (cadr a) (cadr b)) (nth 2 a)))))))

(defun magic-studio-consequences--index (rows)
  (let ((table (make-hash-table :test 'equal)))
    (cl-loop for row in rows for i from 1 do (puthash (car row) (cons i (cdr row)) table))
    table))

(defun magic-studio-consequences--id ()
  (or (get-text-property (point) 'magic-consequence-id)
      (caar magic-studio-consequences--positions)))

(defun magic-studio-consequences--policy-label (rule)
  (format "P(%s) ≥ %s" (string-join (car rule) " or ") (cdr rule)))

(defun magic-studio-consequences--render (focus)
  (magic-studio-decisions--time "consequences-render"
    (let* ((inhibit-read-only t)
           (verdict magic-studio-consequences--verdict)
           (before (magic-studio-consequences--rank magic-studio-consequences--base))
           (after (magic-studio-consequences--rank magic-studio-consequences--policy verdict))
           (base (magic-studio-consequences--index before))
           (local (magic-studio-consequences--index after))
           (delta (cl-loop for (id _ selected) in after
                           unless (eq selected (nth 2 (gethash id base))) collect id)))
      (erase-buffer)
      (setq magic-studio-consequences--positions nil)
      (insert (propertize "Local selection" 'face 'bold)
              (format "    %s\n" magic-studio-consequences--origin)
              (format "Group %d/%d · %d of %d compatible questions · %d in call · local\n"
                      (1+ (cl-position magic-studio-consequences--group
                                       magic-studio-consequences--groups :key #'cdr))
                      (length magic-studio-consequences--groups)
                      (length after) (length magic-studio-consequences--group)
                      (hash-table-count magic-studio-consequences--questions))
              (format "Base   %-40s %d in\n"
                      (magic-studio-consequences--policy-label magic-studio-consequences--base)
                      (cl-count-if #'caddr before))
              (format "Local  %-40s %d in · %d changed\n"
                      (magic-studio-consequences--policy-label magic-studio-consequences--policy)
                      (cl-count-if #'caddr after) (length delta))
              (if verdict (propertize
                           (format "Provisional verdict   %s → %s   ·   membership only\n"
                                   (car verdict) (cdr verdict)) 'face 'warning)
                "No provisional verdict.\n")
              (if magic-studio-consequences--options
                  "Exact choice labels and descriptions match.\n"
                "NOUL · each probability refers to its own predicate.\n")
              (format "\n%s order · selected first, then mass · ties in request order\n"
                      (if magic-studio-consequences--original-order "Base" "Local"))
              "        Base      mass   in?      Local     mass   in?    Question · recorded choice\n")
      (dolist (entry (if magic-studio-consequences--original-order before after))
        (let* ((id (car entry)) (start (point))
               (old (gethash id base)) (new (gethash id local))
               (changed (not (eq (nth 2 old) (nth 2 new))))
               (choice (gethash "choice" (magic-decision-answer magic-studio-consequences--batch id))))
          (push (cons id start) magic-studio-consequences--positions)
          (insert (propertize (cond ((not changed) "     ") ((nth 2 new) "+ in ") (t "− out"))
                              'face (if (nth 2 new) 'success 'warning))
                  (format "  %5d   %8.5f  %-3s   →  %5d   %8.5f  %-3s   "
                          (car old) (cadr old) (if (nth 2 old) "yes" "no")
                          (car new) (cadr new) (if (nth 2 new) "yes" "no"))
                  (propertize id 'face 'bold)
                  (if choice (concat " · " choice) "")
                  (if (equal id (car verdict)) (format "   [local %s]" (cdr verdict)) "")
                  "\n")
          (add-text-properties start (point)
                               (list 'magic-consequence-id id
                                     'help-echo (format "Exact mass   %s → %s" (cadr old) (cadr new))))))
      (setq magic-studio-consequences--positions (nreverse magic-studio-consequences--positions))
      (insert "\nDisplayed mass is rounded. Press = for exact values. Cutoffs use full precision.\n"
              "s subset   l labels   t cutoff   v verdict   u clear verdict   b pin base   r reset\n")
      (goto-char (or (cdr (assoc focus magic-studio-consequences--positions))
                     (cdar magic-studio-consequences--positions)))
      (set-buffer-modified-p nil))))

(defun magic-studio-consequences--select (prompt choices)
  (completing-read-multiple prompt choices nil t nil 'no-history))

(defun magic-studio-consequences-subset (ids)
  "Restrict both policies to compatible IDS.  An empty list selects all."
  (interactive (list (magic-studio-consequences--select
                      "Questions, comma separated (empty for all): "
                      magic-studio-consequences--group)))
  (let ((focus (magic-studio-consequences--id))
        (all magic-studio-consequences--group))
    (when (cl-set-difference ids all :test #'equal) (user-error "Incompatible question"))
    (setq magic-studio-consequences--subset
          (if ids (cl-remove-if-not (lambda (id) (member id ids)) all) all))
    (unless (member (car magic-studio-consequences--verdict) magic-studio-consequences--subset)
      (setq magic-studio-consequences--verdict nil))
    (magic-studio-consequences--render focus)))

(defun magic-studio-consequences-labels (labels)
  "Sum recorded probability mass for a nonempty set of choice LABELS."
  (interactive (list (if magic-studio-consequences--options
                         (magic-studio-consequences--select
                          "Count these labels, comma separated: "
                          (mapcar #'car magic-studio-consequences--options))
                       (user-error "NOUL reports P(true). Use t for the cutoff"))))
  (let ((valid (mapcar #'car magic-studio-consequences--options)))
    (unless (and labels (not (cl-set-difference labels valid :test #'equal)))
      (user-error "Select one or more labels from this choice group"))
    (setq magic-studio-consequences--policy
          (cons (cl-remove-if-not (lambda (k) (member k labels)) valid)
                (cdr magic-studio-consequences--policy)))
    (magic-studio-consequences--render (magic-studio-consequences--id))))

(defun magic-studio-consequences-threshold (cut)
  "Use inclusive probability CUT for the local policy."
  (interactive (list (read-number "Minimum mass (0–1): " (cdr magic-studio-consequences--policy))))
  (unless (and (numberp cut) (<= 0 cut 1)) (user-error "Enter a cutoff from zero to one"))
  (setq magic-studio-consequences--policy (cons (car magic-studio-consequences--policy) cut))
  (magic-studio-consequences--render (magic-studio-consequences--id)))

(defun magic-studio-consequences--labels ()
  (or (mapcar #'car magic-studio-consequences--options) '("true" "false")))

(defun magic-studio-consequences-verdict (label)
  "Replace the one provisional decision with LABEL for this row, or clear with nil."
  (interactive (list (completing-read "Provisional verdict (replaces previous): "
                                      (magic-studio-consequences--labels) nil t nil 'no-history)))
  (when (and label (not (member label (magic-studio-consequences--labels))))
    (user-error "Verdict must be a label from this group"))
  (let ((id (magic-studio-consequences--id)))
    (setq magic-studio-consequences--verdict (and label (cons id label)))
    (magic-studio-consequences--render id)))

(defun magic-studio-consequences-pin ()
  "Make the local labels and cutoff the new base, excluding any verdict."
  (interactive)
  (setq magic-studio-consequences--base magic-studio-consequences--policy)
  (magic-studio-consequences--render (magic-studio-consequences--id)))

(defun magic-studio-consequences-reset ()
  "Restore the base labels and cutoff and remove the provisional verdict."
  (interactive)
  (setq magic-studio-consequences--policy magic-studio-consequences--base
        magic-studio-consequences--verdict nil)
  (magic-studio-consequences--render (magic-studio-consequences--id)))

(defun magic-studio-consequences-order ()
  "Switch between the two ranked orders."
  (interactive)
  (setq magic-studio-consequences--original-order (not magic-studio-consequences--original-order))
  (magic-studio-consequences--render (magic-studio-consequences--id)))

(defun magic-studio-consequences-move (step)
  "Move STEP rows in the displayed order, or choose by ID for zero STEP."
  (interactive "p")
  (let* ((rows magic-studio-consequences--positions)
         (index (cl-position (magic-studio-consequences--id) rows :key #'car :test #'equal)))
    (goto-char (cdr (if (zerop step)
                        (assoc (completing-read "Question: " rows nil t nil 'no-history) rows)
                      (nth (mod (+ index step) (length rows)) rows))))))

(defun magic-studio-consequences-exact ()
  "Show both unrounded masses for this question."
  (interactive)
  (let ((id (magic-studio-consequences--id)))
    (message "%s   %s" id (get-text-property
                           (cdr (assoc id magic-studio-consequences--positions)) 'help-echo))))

(defun magic-studio-consequences-visit ()
  "Show this question in the exact originating Decisions buffer."
  (interactive)
  (let ((id (magic-studio-consequences--id)) (batch magic-studio-consequences--batch)
        (source magic-studio-consequences--source))
    (unless (and (buffer-live-p source)
                 (eq (buffer-local-value 'magic-studio-decisions--batch source) batch))
      (user-error "The original Decision is no longer open"))
    (pop-to-buffer source)
    (setq magic-studio-decisions--id id)
    (magic-studio-decisions--render)))

(defvar-keymap magic-studio-consequences-mode-map
  :parent special-mode-map
  "n" #'magic-studio-consequences-move
  "p" (lambda () (interactive) (magic-studio-consequences-move -1))
  "j" (lambda () (interactive) (magic-studio-consequences-move 0))
  "=" #'magic-studio-consequences-exact
  "g" #'magic-studio-consequences-next-group
  "s" #'magic-studio-consequences-subset "l" #'magic-studio-consequences-labels
  "t" #'magic-studio-consequences-threshold "v" #'magic-studio-consequences-verdict
  "u" (lambda () (interactive) (magic-studio-consequences-verdict nil))
  "b" #'magic-studio-consequences-pin "r" #'magic-studio-consequences-reset
  "o" #'magic-studio-consequences-order "RET" #'magic-studio-consequences-visit
  "q" (lambda () (interactive) (quit-window t)))

(define-derived-mode magic-studio-consequences-mode special-mode "Magic Consequences"
  "Explore two local selection policies over one retained group."
  (setq-local header-line-format
              " n/p rows   e formula   l labels   t cutoff   v verdict   RET question   ? actions"
              buffer-auto-save-file-name nil)
  (buffer-disable-undo))

(defun magic-studio-consequences ()
  "Compare local cuts for compatible questions in the current Decision."
  (interactive)
  (unless (derived-mode-p 'magic-studio-decisions-mode)
    (user-error "Use this command inside Magic Decisions"))
  (magic-studio-decisions--require)
  (magic-studio-decisions--time "consequences-open"
    (let* ((source (current-buffer)) (batch magic-studio-decisions--batch)
           (questions magic-studio-decisions--questions) (id magic-studio-decisions--id)
           (record magic-studio-decisions--record)
           (groups (magic-studio-consequences--groups magic-studio-decisions--ids questions))
           (family (cl-find-if (lambda (g) (member id (cdr g))) groups)))
      (unless family (user-error "Start from a choice with descriptions or a NOUL question"))
      (let ((view (generate-new-buffer "*Magic Consequences*")) ready)
        (unwind-protect
            (progn
              (with-current-buffer view
                (magic-studio-consequences-mode)
                (setq magic-studio-consequences--source source
                      magic-studio-consequences--batch batch
                      magic-studio-consequences--questions questions
                      magic-studio-consequences--origin
                      (format "%s · %s" (plist-get record :atom) (plist-get record :id))
                      magic-studio-consequences--groups groups)
                (magic-studio-consequences--activate family id))
              (prog1 (pop-to-buffer-same-window view) (setq ready t)))
          (unless ready (kill-buffer view)))))))

(provide 'magic-studio-consequences)
;;; magic-studio-consequences.el ends here
