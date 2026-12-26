;;; magic-investigation.el --- Stay with a caller or a passage across changes -*- lexical-binding:t -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; A view over ordinary investigation and Watch values. No runtime registry.
;; Keep the exact objects and previous versions, including rejected revisions.
;;; Code:
(require 'magic-repl)
(require 'magic-values)
(require 'magic-inquiry)
(require 'magic-evolution)
(require 'magic-studio-value)
(require 'pp)

(defvar-local magic-investigation-value nil "The actual Lisp value in this view.")
(defvar-local magic-investigation--steps nil)
(defvar-local magic-investigation--open nil)
(defvar-local magic-investigation--session nil)
(defvar-local magic-investigation--purpose nil)

(defun magic-investigation--trial-p () (plist-get magic-investigation-value :trials))
(defun magic-investigation--items ()
  (or (magic-investigation--trial-p) (plist-get magic-investigation-value :subjects)))
(defun magic-investigation--row ()
  (or (get-text-property (point) 'magic-investigation-row)
      (user-error "Move to a program or caller with n or p")))
(defun magic-investigation--id (row) (or (plist-get row :id) (plist-get row :index)))

(defun magic-investigation--text (text)
  (insert (propertize text 'face 'font-lock-function-name-face)))

(defun magic-investigation--finding (result)
  (let ((winner (plist-get result :winner)))
    (format "%s %.1f%%" winner (* 100 (cdr (assoc winner (plist-get result :distribution)))))))

(defun magic-investigation--caller (s expanded)
  (magic-investigation--text (or (and (magic-object-p (plist-get s :object)) (magic-sources--declared-name (plist-get s :object)))
                                 (plist-get s :label)))
  (let* ((id (plist-get s :id)) (choice (plist-get s :choice))
         (selected (assoc choice (plist-get s :menu)))
         (witness (plist-get s :witness)))
    (insert (propertize (format "    %s\n" id) 'face 'shadow))
    (cl-loop for initial in (plist-get s :initial) for i from 0
             for new = (nth i (plist-get s :revised))
             do (insert "  " (if (> (length (plist-get s :initial)) 1) (format "%d   " (1+ i)) "")
                        (magic-investigation--finding initial)
                        (if new (concat "  →  " (magic-investigation--finding new)) "") "\n")
             when (and expanded (not (equal (plist-get initial :check) (plist-get magic-investigation-value :goal))))
             do (insert "      " (plist-get initial :check) "\n"))
    (insert "  " (cond ((null selected) "No further reading")
                       ((not (plist-member s :source)) (concat "Proposed    " (cadr selected)))
                       ((not (plist-get s :evidence)) (concat "No material found    " (cadr selected)))
                       (t (let ((n (length (plist-get s :evidence))))
                            (format "%s    ·    %d source%s" (cadr selected) n (if (= n 1) "" "s")))))
            "\n")
    (when expanded
      (dolist (r (plist-get s :evidence))
        (insert (if (equal witness (plist-get r :id)) "    ★ " "      ")
                (plist-get r :label) "\n"))
      (when (equal witness "none") (insert "      No witness chosen\n"))
      (let ((first (plist-get magic-investigation-value :first)))
        (when (plist-get s :menu)
          (insert "    Original choice    " (magic-decision-winner first id) "\n")
          (dolist (m (plist-get s :menu))
            (insert (format "    %s   %s\n" (car m) (cadr m)))))))))

(defun magic-investigation--trial (v expanded)
  (let* ((value magic-investigation-value) (i (plist-get v :index))
         (best (eq v (plist-get value :best))) (measure (plist-get v :measure)))
    (magic-investigation--text (format "%s v%d    %-19s" (if best "★" " ") i
                                       (string-join (plist-get v :ids) " ")))
    (insert (format "%d/%d anchors    %d words" (plist-get v :hits)
                    (length (plist-get value :targets)) (plist-get v :words))
            (if measure (format "    observed %.5g" measure) "") "\n")
    (insert "     " (propertize (plist-get v :body) 'face 'font-lock-keyword-face) "\n")
    (when expanded
      (when-let ((reason (plist-get v :reason))) (insert "     " reason "\n"))
      (when-let ((lens (plist-get v :observer-input)))
        (insert "     At execution    " (plist-get lens :question) "\n"))
      (when-let ((q (plist-get v :question))) (insert "     Extra question    " q "\n"))
      (dolist (r (seq-take (plist-get v :rows) (plist-get value :limit)))
        (let ((obj (plist-get r :object)))
          (insert (format "     %-5s %9.4g    %s L%d\n" (plist-get r :id) (plist-get r :score)
                          (gethash "section" obj) (gethash "first" obj))))))))

(defun magic-investigation--render (&optional focus)
  (magic-library--stage "render investigation"
    (let ((inhibit-read-only t) (v magic-investigation-value) first selected)
      (erase-buffer)
      (if (magic-investigation--trial-p)
          (let ((w (plist-get v :observer)))
            (insert (propertize "What should a maintainer read?\n" 'face 'bold)
                    "Keep " (string-join (plist-get v :targets) ", ") " in view    ·    "
                    (number-to-string (plist-get v :limit)) " passages\n")
            (if w
                (insert "Observer    " (plist-get w :question) "\n"
                        "            " (plist-get w :reduce) "    " (plist-get w :body) "\n")
              (insert "Prefer anchor coverage, then early coverage, then fewer words.\n"))
            (when-let ((rejected (car (plist-get v :rejected))))
              (insert (propertize (concat "Earlier proposal rejected   " (aref rejected 1) "\n") 'face 'warning)))
            (insert "x edit score   X edit observer   d draft Lisp   g propose   w new observer   o inspect\n\n"))
        (insert (propertize (plist-get v :goal) 'face 'bold) "\n"
                "Original → reconsidered    ·    inferred from source\n"
                "x change source    e evidence    i original call    o next call    d edit checks\n\n"))
      (dolist (r (magic-investigation--items))
        (let* ((start (point)) (id (magic-investigation--id r))
               (expanded (member id magic-investigation--open)))
          (unless first (setq first start))
          (when (equal id focus) (setq selected start))
          (if (magic-investigation--trial-p)
              (magic-investigation--trial r expanded)
            (magic-investigation--caller r expanded))
          (add-text-properties start (point)
                               (list 'magic-investigation-row r 'mouse-face 'highlight))
          (insert "\n")))
      (goto-char (or selected first 1))
      (set-buffer-modified-p nil))))

(defun magic-investigation-move (direction)
  (interactive "p")
  (let* ((row (get-text-property (point) 'magic-investigation-row))
         (i (cl-position row (magic-investigation--items)))
         (next (nth (if i (mod (+ i direction) (length (magic-investigation--items))) 0)
                    (magic-investigation--items))))
    (when-let ((p (text-property-any (point-min) (point-max) 'magic-investigation-row next)))
      (goto-char p))))

(defun magic-investigation-toggle ()
  (interactive)
  (let ((id (magic-investigation--id (magic-investigation--row))))
    (setq magic-investigation--open
          (if (member id magic-investigation--open) (remove id magic-investigation--open)
            (cons id magic-investigation--open)))
    (magic-investigation--render id)))

(defun magic-investigation--commit (value focus)
  (push (cons magic-investigation-value focus) magic-investigation--steps)
  (setq magic-investigation-value value)
  (magic-investigation--render focus))

(defun magic-investigation-up ()
  (interactive)
  (unless magic-investigation--steps (user-error "At the first view"))
  (pcase-let ((`(,v . ,focus) (pop magic-investigation--steps)))
    (setq magic-investigation-value v)
    (magic-investigation--render focus)))

(defun magic-investigation--run (thunk)
  "Use the same session and handoff review as the paired REPL."
  (magic-repl--run magic-investigation--session thunk))

(defun magic-investigation-visit (&optional evidence)
  (interactive)
  (let ((s (magic-investigation--row)))
    (cond
     ((magic-investigation--trial-p)
      (let* ((rows (plist-get s :rows))
             (menu (mapcar (lambda (r)
                             (cons (format "%s  %s  L%d" (plist-get r :id)
                                           (gethash "section" (plist-get r :object))
                                           (gethash "first" (plist-get r :object))) r)) rows))
             (choice (cdr (assoc (completing-read "Passage: " menu nil t) menu))))
        (magic-studio-value-open (plist-get choice :id) (gethash "text" (plist-get choice :object)))))
     (evidence
      (let ((menu (mapcar (lambda (r) (cons (concat (plist-get r :id) "  " (plist-get r :label))
                                            (plist-get r :object))) (plist-get s :evidence))))
        (unless menu (user-error "No acquired source for this subject"))
        (magic-object-visit (cdr (assoc (completing-read "Source: " menu nil t) menu)))))
     ((magic-object-p (plist-get s :object)) (magic-object-visit (plist-get s :object)))
     (t (magic-studio-value-open (plist-get s :label) (plist-get s :text))))))

(defun magic-investigation-inspect (&optional after)
  (interactive)
  (let* ((row (magic-investigation--row))
         (v magic-investigation-value)
         (decision (if after (if (magic-investigation--trial-p)
                                 (or (plist-get row :decision) (plist-get (plist-get v :observer) :decision))
                               (plist-get row :follow-up))
                     (or (plist-get v :first) (plist-get v :decision)))))
    (unless decision (user-error "No subsequent judgment here"))
    (let ((what (completing-read "Inspect: " '("questions" "evidence" "answers") nil t)))
      (magic-studio-value-open what (pcase what ("questions" (magic-decision-wire decision))
                                         ("evidence" (magic-decision-evidence decision))
                                         (_ (magic-decision-text decision)))))))

(defun magic-investigation-keep (name)
  (interactive (list (read-string "Keep in Magic Lisp as: " nil 'no-history)))
  (let ((v magic-investigation-value) (s magic-investigation--session))
    (let ((magic-repl--evaluating s)) (magic-keep name v "Investigation"))
    (magic-repl--lisp s)
    (goto-char (point-max))
    (insert (format "(magic-recall %S)" name))))

(defun magic-investigation-substitute ()
  "Replace one acquisition or a score. A new score needs no provider."
  (interactive)
  (let* ((v magic-investigation-value) (r (magic-investigation--row))
         (id (magic-investigation--id r)))
    (if (magic-investigation--trial-p)
        (let* ((body (read-string "Score expression: " (plist-get r :body) 'no-history))
               (q (and (string-match-p "\\_<support\\_>" body) (plist-get r :question)))
               (branch (magic-review-try v body :question q :retained (and q (plist-get r :decision))
                                         :reason (format "Local edit of v%d" id))))
          (magic-investigation--commit branch (1- (length (plist-get branch :trials)))))
      (let* ((menu (cons (cons "none   Stop here" "none")
                         (mapcar (lambda (m) (cons (concat (car m) "   " (cadr m)) (car m)))
                                 (plist-get r :menu))))
             (choice (cdr (assoc (completing-read "Replace this acquisition: " menu nil t) menu)))
             (plan (magic-inquiry-collect v (list (cons id choice))))
             (before (magic-inquiry-resume plan :preview t)))
        (if (magic-studio-prepared-p before)
            (if (not magic-provider)
                (magic-studio-inspect-prepared before)
              (magic-investigation--commit
               (magic-investigation--run (lambda () (magic-inquiry-resume plan))) id))
          (magic-investigation--commit before id))))))

(defun magic-investigation-edit-observer (body)
  "Regrade the original readings with an edited expression, without inference."
  (interactive (list (read-string "Measure, using support: "
                                  (plist-get (plist-get magic-investigation-value :observer) :body)
                                  'no-history)))
  (let* ((study magic-investigation-value)
         (observer (or (plist-get study :observer) (user-error "Create an observer with w first")))
         (source (json-parse-string (plist-get observer :source)))
         (focus (magic-investigation--id (magic-investigation--row))))
    (puthash "body" body source)
    (magic-investigation--commit
     (magic-review-witness study (magic--json-string source) :retained (plist-get observer :decision))
     focus)))

(defun magic-investigation-draft ()
  "Draft editable ordinary Lisp. Do not execute it."
  (interactive)
  (let* ((v magic-investigation-value) (r (magic-investigation--row))
         (first (car (magic-investigation--items)))
         (form (if (magic-investigation--trial-p)
                   `(defun my-review-score ,magic-review-features
                      ,(format "Score a row. Inputs follow magic-review-features. %s" (or (plist-get r :question) ""))
                      ,(magic-review-expression (plist-get r :body) (plist-get r :question)
                                                (plist-get r :observer-input)))
                 `(defun my-caller-audit (objects)
                    (magic-audit-callers ,(plist-get v :goal) objects
                                         :checks ',(mapcar #'cdr (plist-get first :checks)))))))
    (pop-to-buffer (generate-new-buffer "*Magic procedure*"))
    (emacs-lisp-mode)
    (insert ";;; -*- lexical-binding: t; -*-\n" (if (plist-get v :trials) "" "(require 'magic-inquiry)\n\n")
            (pp-to-string form))
    (indent-region (point-min) (point-max))
    (goto-char (point-min))))

(defun magic-investigation-revise (&optional witness)
  (interactive)
  (unless (magic-investigation--trial-p) (user-error "Select a Watch investigation"))
  (let* ((study magic-investigation-value)
         (intent (read-string (if witness "What should the observer investigate? " "What should change? ")
                              magic-investigation--purpose 'no-history))
         (result (magic-investigation--run
                  (lambda ()
                    (if witness
                        (let ((source (magic-review-witness-propose study intent)))
                          (magic-review-witness study source :acquire t))
                      (magic-review-evolve study intent))))))
    (setq magic-investigation--purpose intent)
    (magic-investigation--commit result (plist-get (plist-get result :best) :index))))

(defvar-keymap magic-investigation-mode-map
  :parent special-mode-map
  "n" (lambda () (interactive) (magic-investigation-move 1))
  "p" (lambda () (interactive) (magic-investigation-move -1))
  "TAB" #'magic-investigation-toggle "RET" #'magic-investigation-visit
  "e" (lambda () (interactive) (magic-investigation-visit t))
  "i" #'magic-investigation-inspect
  "o" (lambda () (interactive) (magic-investigation-inspect t))
  "X" #'magic-investigation-edit-observer
  "d" #'magic-investigation-draft "x" #'magic-investigation-substitute
  "g" #'magic-investigation-revise
  "w" (lambda () (interactive) (magic-investigation-revise t))
  "C-x C-s" #'magic-investigation-save
  "u" #'magic-investigation-up "C-c C-l" #'magic-investigation-keep
  "?" #'describe-mode)

(define-derived-mode magic-investigation-mode special-mode "Magic Investigation"
  "Read, edit and fork a computation. TAB shows details. RET visits its object.
i and o inspect earlier and subsequent observations. Use C-c C-l to name
the result and insert an editable retrieval expression in the Lisp loop."
  (setq-local header-line-format
              "  n p move    TAB details    RET visit    u back    C-c C-l keep in Lisp    q quit")
  (visual-line-mode 1))

;;;###autoload
(defun magic-inquiry-show (value &optional session)
  "Inspect an inquiry or review VALUE, keeping its association with SESSION."
  (unless (or (plist-get value :subjects) (plist-get value :trials))
    (user-error "Expected a caller inquiry or Watch study"))
  (let ((s (or session (magic-repl--available)))
        (buf (generate-new-buffer "*Magic investigation*")))
    (with-current-buffer buf
      (magic-investigation-mode)
      (setq magic-investigation-value value magic-investigation--session s)
      (let ((parent value))
        (while (setq parent (or (plist-get parent :parent) (plist-get parent :previous)))
          (push (cons parent nil) magic-investigation--steps))
        (setq magic-investigation--steps (nreverse magic-investigation--steps)))
      (magic-investigation--render))
    (pop-to-buffer buf)
    buf))

;;;###autoload
(defun magic-investigate-definition (question &optional generate)
  "Check every direct caller of this definition. Prefix to generate checks."
  (interactive (list (read-string "Behavior to investigate: " nil 'no-history) current-prefix-arg))
  (let* ((s (magic-repl--available)) (defs (list (magic-objects-defun)))
         (result (magic-repl--run s (lambda ()
                                       (funcall (if generate #'magic-derive-audit #'magic-audit-callers)
                                                question defs)))))
    (unless (plist-get result :subjects) (user-error "%s" (or (plist-get result :problem) "No anchored checks")))
    (magic-inquiry-show result s)))

;;;###autoload
(defun magic-investigation ()
  "Continue the current inquiry, or start a review from a Watch Decision."
  (interactive)
  (let* ((s (magic-repl--session))
         (lisp (magic-repl--session-lisp s))
         (last (when (and (eq (current-buffer) lisp) (boundp '*)) (symbol-value '*)))
         (value (if (and (consp last) (keywordp (car last))
                         (or (plist-get last :trials) (plist-get last :subjects)))
                    last (magic-repl--session-result s))))
    (when (magic-decision-p value)
      (let* ((evidence (json-parse-string (magic-decision-evidence value)))
             (passages (and (hash-table-p evidence) (gethash "passages" evidence))))
        (unless (hash-table-p passages) (user-error "Use a Watch recording or an inquiry"))
        (setq value (magic-review-start
                     value (completing-read-multiple "Known anchor IDs (comma separated): "
                                                     (hash-table-keys passages) nil t)))))
    (magic-inquiry-show value s)))

(defun magic-investigation-save (path)
  (interactive (list (read-file-name "New private file (includes all source evidence): ")))
  (unless (magic-investigation--trial-p) (user-error "Only review studies can be saved"))
  (magic-review-save magic-investigation-value path))

;;;###autoload
(defun magic-open-review (&optional path)
  "Open an offline study. Prefix to select a different local file."
  (interactive (list (unless current-prefix-arg (getenv "MAGIC_STUDIO_REVIEW"))))
  (magic-inquiry-show (magic-review-load (or path (read-file-name "Private Watch study: " nil nil t)))))

(provide 'magic-investigation)
;;; magic-investigation.el ends here
