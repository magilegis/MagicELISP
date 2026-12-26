;;; magic-macro-studio.el --- Teach an action where it belongs -*- lexical-binding:t -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Keep the expensive choice separate from the key that acts on it. No
;; automatic inference on motion, on editing, or from recursive macro steps.
;;; Code:
(require 'magic-macros)
(require 'magic-values)
(require 'magic-corrections)
(autoload 'magic-proofread "magic-proof" nil t)
(require 'pp)

(defvar-local magic-macro-objects nil "Originals in source order.")
(defvar-local magic-macro-assessment nil "The retained grouped answer.")
(defvar-local magic-macro-criterion "")
(defvar-local magic-macro-action nil)
(defvar-local magic-macro--marks nil)
(defvar-local magic-macro--manual nil)
(defvar-local magic-macro--cutoff 0.5)
(defvar-local magic-macro--job nil)
(defvar-local magic-macro--revision 0)
(defvar-local magic-macro--status nil)
(defvar-local magic-macro--source nil)
(defvar-local magic-macro--session nil)
(defvar-local magic-macro--teaching nil)
(defvar-local magic-macro--tags nil)
(defvar-local magic-macro--method nil)

(defun magic-macro--id () (get-text-property (line-beginning-position) 'magic-macro-id))
(defun magic-macro--here ()
  (or (get-text-property (line-beginning-position) 'magic-macro-object)
      (user-error "Move to a source with n or p")))

(defun magic-macro--name (action)
  (cond ((null action) "Choose a command with a")
        ((symbolp action) (symbol-name action))
        ((or (vectorp action) (stringp action)) (key-description action))
        (t "Lisp action")))

(defun magic-macro--objects (method)
  (pcase method
    ('hunks (magic-magit-hunks))
    ('files (magic-dired-files))
    ('sections (magic-buffer-sections))
    ('paragraphs (magic-buffer-paragraphs))
    ('lines (magic-buffer-lines))
    (_ (user-error "No collection for %s" method))))

(defun magic-macro--method ()
  (cond ((derived-mode-p 'magit-section-mode) 'hunks)
        ((derived-mode-p 'dired-mode) 'files)
        ((derived-mode-p 'org-mode) 'sections)
        (t 'lines)))

(defun magic-macro--collect (method)
  (if (and (use-region-p) (memq method '(paragraphs lines sections)))
      (save-restriction
        (narrow-to-region (region-beginning) (region-end))
        (magic-macro--objects method))
    (magic-macro--objects method)))

(defun magic-macro--assignments ()
  "Resolve the current cut and manual substitutions locally."
  (when magic-macro-assessment
    (magic-macro-assign magic-macro-assessment :action (or magic-macro-action #'ignore)
                        :minimum magic-macro--cutoff :overrides magic-macro--manual)))

(defun magic-macro--refresh (&optional focus)
  (magic-edits--time 'present
    (let* ((inhibit-read-only t) (id (or focus (magic-macro--id)))
           (selected (magic-macro--assignments))
           (indexed (make-hash-table :test 'equal))
           (rows (plist-get magic-macro-assessment :rows))
           (by-label (plist-get magic-macro-assessment :routes))
           (positive (cl-count '+ magic-macro--marks :key #'cdr))
           (negative (cl-count '- magic-macro--marks :key #'cdr))
           (special (memq magic-macro--method '(hunks files))) first target)
      (dolist (a selected) (puthash (plist-get a :id) a indexed))
      (erase-buffer)
      (insert (propertize (format "%s    ·    %d %s" (or (buffer-name magic-macro--source) "Captured Text")
                                  (length magic-macro-objects) magic-macro--method) 'face 'bold)
              (format "    %d positive    %d negative\n" positive negative)
              (propertize "Test       " 'face 'bold)
              (if (string-empty-p magic-macro-criterion) "e write a criterion   or   + / − give examples"
                magic-macro-criterion) "\n"
              (propertize "Action     " 'face 'bold)
              (cond (by-label (format "%d local commands    r choose per source" (length by-label)))
                    ((eq magic-macro--method 'hunks) "Focus selected hunks in Magit")
                    ((eq magic-macro--method 'files) "Mark selected rows in Dired")
                    (t (magic-macro--name magic-macro-action))) "\n")
      (when rows
        (insert (format "Selection  %d of %d    minimum %.2f    %d overrides\n"
                        (length selected) (length rows) magic-macro--cutoff (length magic-macro--manual))))
      (when magic-macro--status (insert (propertize magic-macro--status 'face 'font-lock-doc-face) "\n"))
      (insert "\n+ − teach   e edit test   g learn   s assess   t cutoff   m override   w draft\n"
              (if special "X apply selection   " "a action   r route   x run here   X rehearse all   ")
              "v text   b boundary   k cancel\n\n")
      (cl-loop for obj in magic-macro-objects for i from 1
               for row = (pop rows)
               for key = (or (plist-get row :id) (format "s%04d" i))
               for a = (gethash key indexed)
               for label = (cdr (assoc key magic-macro--marks))
               for p = (if by-label (cdr (assoc (plist-get row :winner) (plist-get row :distribution)))
                         (plist-get row :probability))
               for disagree = (and p label (not by-label)
                                   (not (eq (eq label '+) (>= p magic-macro--cutoff))))
               for start = (point)
               do (unless first (setq first start))
               (when (equal id key) (setq target start))
               (insert (propertize (cond ((eq label '+) "+") ((eq label '-) "−") (t " "))
                                   'face (if disagree 'warning 'bold))
                       (cond (disagree "!") ((assoc key magic-macro--manual) "•") (t " "))
                       (if a " ✓ " "   ")
                       (if p (format "%5.1f%%   " (* p 100)) "         ")
                       (if by-label (format "%-18s " (truncate-string-to-width
                                                      (if a (magic-macro--name (plist-get a :action)) "skip") 18)) "")
                       (propertize
                        (truncate-string-to-width
                         (string-clean-whitespace
                          (if (memq magic-macro--method '(lines paragraphs))
                              (substring (magic-object-text obj) 0 (min (length (magic-object-text obj)) 140))
                            (magic-object-label obj))) 85 nil nil "…")
                        'face (cond (disagree 'warning) (a 'link) (t 'default))) "\n")
               (add-text-properties start (point) (list 'magic-macro-id key 'magic-macro-object obj)))
      (goto-char (or target first 1)) (set-buffer-modified-p nil))))

(defun magic-macro--touch ()
  (cl-incf magic-macro--revision)
  (setq magic-macro--status nil))

(defun magic-macro-label (value)
  "Label the current example VALUE, keeping all labels local."
  (interactive (list (pcase (read-char-choice "Example (+ or -), 0 clears: " '(?+ ?- ?0))
                       (?+ '+) (?- '-))))
  (let ((key (or (magic-macro--id) (user-error "Choose a source first"))))
    (magic-macro--touch)
    (setf (alist-get key magic-macro--marks nil t #'equal) value)
    (magic-macro--refresh key)))

(defun magic-macro--new-test (value)
  (magic-macro--touch)
  (setq magic-macro-criterion value magic-macro-assessment nil magic-macro--manual nil)
  (magic-macro--refresh))

(defun magic-macro-edit-test (test)
  (interactive (list (read-string "Apply when: " magic-macro-criterion nil 'no-history)))
  (unless (equal test magic-macro-criterion) (magic-macro--new-test test)))

(defun magic-macro-threshold (cut)
  (interactive (list (read-number "Minimum probability: " magic-macro--cutoff)))
  (magic-library--policy cut nil)
  (setq magic-macro--cutoff cut)
  (magic-macro--refresh))

(defun magic-macro-override (&optional clear)
  "Substitute one local decision. Prefix CLEAR restores the computed answer."
  (interactive "P")
  (unless magic-macro-assessment (user-error "Assess or route first"))
  (let ((key (or (magic-macro--id) (user-error "Choose a source")))
        (routes (plist-get magic-macro-assessment :routes)))
    (if clear (setq magic-macro--manual (assoc-delete-all key magic-macro--manual))
      (let ((value (if routes
                       (let ((menu (cons '("none" . "none")
                                         (mapcar (lambda (item)
                                                   (cons (concat (car item) "  " (cadr item)) (car item))) routes))))
                         (cdr (assoc (completing-read "Use: " menu nil t) menu)))
                     (not (seq-find (lambda (a) (equal (plist-get a :id) key)) (magic-macro--assignments))))))
        (setf (alist-get key magic-macro--manual nil nil #'equal) value)))
    (magic-macro--refresh key)))

(defun magic-macro-boundary ()
  (interactive)
  (unless (eq (plist-get magic-macro-assessment :kind) 'assess)
    (user-error "Assess membership first"))
  (let ((next (car (magic-boundary-cases magic-macro-assessment
                                         (mapcar #'car magic-macro--marks) magic-macro--cutoff))))
    (unless next (user-error "All rows labeled"))
    (magic-macro--refresh (plist-get next :id))))

(defun magic-macro--record-decision (record)
  (let ((values (plist-get record :values)))
    (magic-decision-replay (gethash "questions" values) (plist-get record :text)
                           (gethash "evidence" values) (plist-get record :id))))

(defun magic-macro--start (name prepared finish inspect)
  "Deliver an answer to its own revision only. Never run edits on arrival."
  (when (and magic-macro--job (memq (magic-job-state magic-macro--job) '(queued running returning)))
    (user-error "One request is already in progress. Use k to withdraw it"))
  (let* ((owner (current-buffer)) (session magic-macro--session)
         (rev (cl-incf magic-macro--revision))
         (accept
          (lambda (record)
            (when (and session record) (magic-repl--remember session (list record)))
            (when (buffer-live-p owner)
              (with-current-buffer owner
                (condition-case err
                    (progn
                      (unless (and record (equal (plist-get record :status) "ok"))
                        (user-error "No successful call. Inspect the capture"))
                      (unless (= rev magic-macro--revision) (user-error "Draft changed. Result kept separately"))
                      (mapc #'magic-object-check magic-macro-objects)
                      (funcall finish record)
                      (setq magic-macro--status (concat name " complete    ·    h history")))
                  (error (setq magic-macro--status (error-message-string err))))
                (magic-macro--refresh))))))
    (cond
     ((or inspect (not magic-provider)) (magic-studio-inspect-prepared prepared accept))
     ((or (not magic-emacs-review)
          (yes-or-no-p (format "%s via %s for %d sources? C-u before the key previews the request. "
                               name (magic-studio-prepared-tier prepared) (length magic-macro-objects))))
      (setq magic-macro--status (concat name " pending    ·    k withdraw"))
      (setq magic-macro--job
            (magic-submit prepared (lambda (job) (funcall accept (car (magic-job-records job))))))
      (magic-macro--refresh)))))

(defun magic-macro-learn (&optional inspect)
  "Induce a test only from the marked examples. Review it before s."
  (interactive "P")
  (let* ((rows (magic-collections--rows magic-macro-objects "s" nil nil))
         (examples (lambda (tag) (cl-loop for (id . flag) in magic-macro--marks when (eq flag tag) collect id)))
         (q (read-string "Distinction to discover: " magic-macro-criterion nil 'no-history))
         (group (magic-criterion-input q rows (funcall examples '+) (funcall examples '-)))
         (item (magic-library-prepare 'magic-induce-criterion (plist-get group :context))))
    (magic-macro--start
     "Learn criterion" item
     (lambda (r)
       (let ((idea (magic-criterion-answer group (plist-get r :text))))
         (unless (plist-get idea :criterion)
           (user-error "%s" (or (plist-get idea :problem) "No consistent test")))
         (magic-macro--new-test (plist-get idea :criterion))))
     inspect)))

(defun magic-macro-assess (&optional inspect route)
  "Ask one Decision for all rows, with optional per-row ROUTE selection."
  (interactive "P")
  (mapc #'magic-object-check magic-macro-objects)
  (let* ((group (if route
                    (magic-macro-group magic-macro-criterion magic-macro-objects
                                       (buffer-local-value 'magic-macro-actions magic-macro--source))
                  (magic-membership-group magic-macro-criterion magic-macro-objects)))
         (item (magic-group-prepare group)))
    (magic-macro--start
     (if route "Route" "Assess") item
     (lambda (r)
       (setq magic-macro-assessment (magic-group-answer group (magic-macro--record-decision r))
             magic-macro--manual nil))
     inspect)))

(defun magic-macro-cancel ()
  (interactive)
  (unless magic-macro--job (user-error "No background request here"))
  (let ((state (magic-job-cancel magic-macro--job)))
    (magic-macro--touch)
    (setq magic-macro--status (format "Request %s" state))
    (magic-macro--refresh)))

(defun magic-macro-choose-action (action)
  "Use the last recorded keys or a named Emacs command."
  (interactive (list (if (and last-kbd-macro (y-or-n-p "Use the last keyboard macro? "))
                         (copy-sequence last-kbd-macro)
                       (read-command "Command or named macro: "))))
  (setq magic-macro-action action)
  (magic-macro--refresh))

(defun magic-macro--require-action ()
  (unless (or magic-macro-action (plist-get magic-macro-assessment :routes))
    (call-interactively #'magic-macro-choose-action)))

(defun magic-macro-execute (&optional single)
  "Rehearse the selection, apply a native focus effect or run one live command."
  (interactive)
  (unless magic-macro-assessment (user-error "Assess the current test first"))
  (let ((assignments (magic-macro--assignments)))
    (cond
     (single
      (magic-macro--require-action)
      (let* ((obj (magic-macro--here))
             (item (seq-find (lambda (a) (eq obj (plist-get a :object))) (magic-macro--assignments))))
        (unless item (user-error "Skipped. Use m to override this row"))
        (magic-macro-at obj (plist-get item :action))))
     ((memq magic-macro--method '(hunks files))
      (let ((selected (mapcar (lambda (a) (plist-get a :object)) assignments)))
        (if (eq magic-macro--method 'hunks)
            (magic-show-hunks magic-macro-objects selected)
          (unless selected (user-error "Nothing selected"))
          (magic-dired-mark selected))
        (pop-to-buffer magic-macro--source)))
     (t
      (magic-macro--require-action)
      (unless assignments (user-error "Nothing selected"))
      (magic-macro-show-plan (magic-macro-plan (magic-macro--assignments)))))))

(defun magic-macro-draft (name)
  "Draft a normal command that reacquires its own inputs and reuses the test.
The draft omits demonstrations, manual overrides and inference replies."
  (interactive (list (read-string "New command name: " "my-semantic-macro" nil 'no-history)))
  (unless (string-match-p "\\`[a-z][a-z0-9-]*\\'" name) (user-error "Use a simple Lisp name"))
  (when (string-blank-p magic-macro-criterion) (user-error "Write or learn a test"))
  (let* ((method magic-macro--method)
         (capture (pcase method ('lines '(magic-buffer-lines)) ('paragraphs '(magic-buffer-paragraphs))
                         ('sections '(magic-buffer-sections)) ('files '(magic-dired-files))
                         ('hunks '(magic-magit-hunks)) (_ (user-error "Choose an acquisition method"))))
         (routes (plist-get magic-macro-assessment :routes))
         (menu (mapcar (lambda (item) (cons (cadr item) (nth 2 item))) routes))
         (test magic-macro-criterion) (cut magic-macro--cutoff)
         (body
          (cond
           ((memq method '(files hunks))
            `(let* ((objects ,capture) (assessment (magic-matches ,test objects))
                    (selected (magic-filter assessment :minimum ,cut)))
               ,(if (eq method 'hunks) '(magic-show-hunks objects selected)
                  '(when selected (magic-dired-mark selected)))
               assessment))
           (routes
            (unless (cl-every (lambda (pair) (symbolp (cdr pair))) menu)
              (user-error "Name the commands before exporting"))
            `(magic-dispatch-macros ,test ,capture :actions ',menu :minimum ,cut))
           (t
            (magic-macro--require-action)
            (unless (or (symbolp magic-macro-action) (stringp magic-macro-action) (vectorp magic-macro-action))
              (user-error "Give this action a name first"))
            `(magic-play-macro ,test ,capture :action ',magic-macro-action :minimum ,cut)))))
    (pop-to-buffer (generate-new-buffer "*Magic macro source*"))
    (emacs-lisp-mode)
    (insert ";;; -*- lexical-binding: t; -*-\n(require 'magic-macros)\n\n"
            ";; One grouped Decision on a new collection. Inspect recorded keys before saving.\n"
            (pp-to-string `(defun ,(intern name) ()
                             "Use the learned criterion on the current accessible collection."
                             (interactive)
                             (magic-emacs--run 'macro (lambda () ,body)))))
    (indent-region (point-min) (point-max))
    (goto-char 1)))

(defun magic-macro-history ()
  (interactive)
  (if-let ((records (magic-repl--session-records magic-macro--session)))
      (magic-studio-history-show (reverse records))
    (user-error "No recorded calls in this session")))

(defun magic-macro-keep (name)
  (interactive (list (read-string "Name the assessment: " nil 'no-history)))
  (unless magic-macro-assessment (user-error "Assess the examples first"))
  (let ((magic-repl--evaluating magic-macro--session))
    (magic-keep name magic-macro-assessment "Semantic macro"))
  (magic-repl--lisp magic-macro--session)
  (goto-char (point-max))
  (insert (format "(magic-recall %S)" name)))

(defvar-keymap magic-macro-mode-map
  :parent special-mode-map
  "+" (lambda () (interactive) (magic-macro-label '+))
  "-" (lambda () (interactive) (magic-macro-label '-))
  "0" (lambda () (interactive) (magic-macro-label nil))
  "n" (lambda () (interactive) (forward-line 1))
  "p" (lambda () (interactive) (forward-line -1))
  "v" (lambda () (interactive)
        (let ((o (magic-macro--here))) (magic-studio-value-open (magic-object-label o) (magic-object-text o))))
  "RET" (lambda () (interactive) (magic-object-visit (magic-macro--here)))
  "e" #'magic-macro-edit-test "a" #'magic-macro-choose-action
  "g" #'magic-macro-learn "s" #'magic-macro-assess
  "r" (lambda (inspect) (interactive "P") (magic-macro-assess inspect t))
  "t" #'magic-macro-threshold "m" #'magic-macro-override "b" #'magic-macro-boundary
  "k" #'magic-macro-cancel "h" #'magic-macro-history
  "x" (lambda () (interactive) (magic-macro-execute t))
  "X" #'magic-macro-execute "w" #'magic-macro-draft "C-c C-l" #'magic-macro-keep
  "?" #'describe-mode)

(define-derived-mode magic-macro-mode special-mode "Magic Macros"
  "Teach on + and - rows. 0 removes a label. g learns once. e edits the test.
s asks one grouped Decision. r chooses between commands registered at the
source. Use a prefix for the exact prepared request. k withdraws delivery.
m overrides a choice. C-u m restores it. b visits a boundary example.
x runs a chosen command on one live original, including its normal effects.
X rehearses a collection on copies, marks Dired, or changes Magit visibility.
w drafts editable Lisp. C-c C-l keeps the assessment in the shared REPL."
  (setq-local header-line-format
              "  Magic macros    n p move    RET visit    C-u s preview    h history    ? keys    q leave")
  (visual-line-mode 1))

;;;###autoload
(defun magic-macro-studio (&optional method assessment)
  "Open an editable semantic keyboard macro. Capture once from this buffer.
Use the active region to restrict textual captures or a prefix to select
METHOD. With ASSESSMENT work entirely from existing membership judgments."
  (interactive (list (when current-prefix-arg
                       (intern (completing-read "Collection: " '("lines" "paragraphs" "sections" "hunks" "files")
                                                nil t)))))
  (let* ((method (or method (magic-macro--method)))
         (objects (if assessment (mapcar (lambda (row) (plist-get row :object)) (plist-get assessment :rows))
                    (magic-macro--collect method)))
         (source (current-buffer))
         (session (magic-repl--available))
         (keys (when last-kbd-macro (copy-sequence last-kbd-macro))))
    (unless (and objects (cl-every (lambda (o) (and (magic-object-p o) (eq source (magic-object-buffer o)))) objects))
      (user-error "Select actual objects from this buffer. In Magit expand the files first"))
    (mapc #'magic-object-check objects)
    (let ((buf (generate-new-buffer "*Magic macros*")))
      (with-current-buffer buf
        (magic-macro-mode)
        (setq magic-macro--source source magic-macro--session session magic-macro--method method
              magic-macro-objects objects magic-macro-assessment assessment
              magic-macro-criterion (or (plist-get assessment :query) "")
              magic-macro-action keys)
        (magic-macro--refresh))
      (pop-to-buffer buf)
      buf)))

(defun magic-macro-mark-source (sign)
  "Mark the source at point in the temporary teaching session."
  (unless (buffer-live-p magic-macro--teaching) (user-error "Start magic-teach-mode first"))
  (let* ((p (point))
         (objects (buffer-local-value 'magic-macro-objects magic-macro--teaching))
         (i (cl-position-if (lambda (o) (and (<= (magic-object-start o) p)
                                              (< p (magic-object-end o)))) objects))
         (obj (and i (nth i objects))))
    (unless obj (user-error "Move inside one of the captured objects"))
    (magic-object-check obj)
    (let* ((old (assq obj magic-macro--tags))
           (ov (or (cdr old) (make-overlay (magic-object-start obj) (magic-object-end obj)))))
      (unless old (push (cons obj ov) magic-macro--tags))
      (overlay-put ov 'before-string (propertize (if (eq sign '+) "+ " "− ")
                                                 'face (if (eq sign '+) 'success 'warning)))
      (with-current-buffer magic-macro--teaching
        (magic-macro--refresh (format "s%04d" (1+ i)))
        (magic-macro-label sign)))))

(defun magic-macro-end-teaching ()
  (interactive)
  (let ((view magic-macro--teaching))
    (magic-teach-mode -1)
    (when (buffer-live-p view) (pop-to-buffer view))))

(defvar-keymap magic-teach-mode-map
  "+" (lambda () (interactive) (magic-macro-mark-source '+))
  "-" (lambda () (interactive) (magic-macro-mark-source '-))
  "C-c C-c" #'magic-macro-end-teaching)

;;;###autoload
(define-minor-mode magic-teach-mode
  "Temporarily use + and - in a Magit or Dired buffer for demonstrations."
  :lighter " Teach" :keymap magic-teach-mode-map
  (if magic-teach-mode
      (condition-case err
          (progn
            (unless (derived-mode-p 'magit-section-mode 'dired-mode)
              (user-error "Use magic-macro-studio for ordinary text"))
            (let* ((source (current-buffer))
                   (view (save-window-excursion (magic-macro-studio))))
              (with-current-buffer source (setq magic-macro--teaching view)))
            (message "+ positive   - negative   C-c C-c review the examples"))
        (error (setq magic-teach-mode nil) (signal (car err) (cdr err))))
    (mapc (lambda (pair) (delete-overlay (cdr pair))) magic-macro--tags)
    (setq magic-macro--tags nil magic-macro--teaching nil)))


(defvar-keymap magic-macro-prefix-map
  :doc "Optional commands under C-c M in a participating source buffer."
  "m" #'magic-macro-studio "t" #'magic-teach-mode
  "r" #'magic-demonstrate-edit "-" #'magic-demonstrate-preservation "l" #'magic-draft-local-edit
  "g" #'magic-teach-edit "x" #'magic-repeat-edit
  "a" #'magic-macro-register "s" #'magic-synthesize-edit
  "o" #'magic-observe-command "c" #'magic-keep-correction "v" #'magic-revise-command
  "p" #'magic-proofread
  "?" (lambda () (interactive)
        (with-help-window "*Semantic macro keys*"
          (princ (substitute-command-keys "\\{magic-macro-prefix-map}")))))

(defvar-keymap magic-macro-keys-mode-map
  "C-c M" magic-macro-prefix-map)

;;;###autoload
(define-minor-mode magic-macro-keys-mode
  "Enable an optional C-c M prefix in this buffer. No global bindings."
  :lighter " Mκ" :keymap magic-macro-keys-mode-map)

;;;###autoload
(defun magic-macro-example ()
  "Open the current guide for local macro rehearsal on an editable copy."
  (interactive)
  (let ((file (magic-studio-helper-script "README.md")))
    (switch-to-buffer (generate-new-buffer "*Magic rehearsal*"))
    (text-mode)
    (insert-file-contents file)
    (buffer-enable-undo)
    (set-buffer-modified-p nil)
    (magic-macro-keys-mode 1)
    (goto-char 1)
    (re-search-forward "^## " nil t)
    (beginning-of-line)
    (setq-local header-line-format
                "  Rehearsal   F3 record   F4 finish   C-c M m choose targets   C-c M ? help")))

(provide 'magic-macro-studio)
;;; magic-macro-studio.el ends here
