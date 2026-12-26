;;; magic-experiment.el --- Compare actual observations with requirements -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

(require 'magic-routing)
(require 'magic-studio-value)
(require 'pp)

(defun magic-experiment--observe (procedure input observe)
  (let ((start (current-time)) (cpu (current-cpu-time)) value result)
    (setq result
          (condition-case err
              (progn (setq value (funcall procedure input))
                     (list :observation (funcall observe input value)))
            (error (list :error (error-message-string err)))))
    (append result (list :value value :wall (float-time (time-since start))
                         :cpu (float-time (time-subtract (current-cpu-time) cpu))))))

(defun magic-experiment--status (row)
  (let* ((a (plist-get row :first)) (b (plist-get row :second))
         (x (plist-get a :observation)) (y (plist-get b :observation))
         (ref (or (plist-get row :review) (plist-get row :reference))))
    (cond ((or (plist-get a :error) (plist-get b :error)) 'failed)
          ((null ref) (if (equal x y) 'agree 'differ))
          ((equal x (car ref)) (if (equal y (car ref)) 'pass 'regression))
          ((equal y (car ref)) 'improvement)
          ((equal x y) 'shared-error)
          (t 'both-wrong))))

(cl-defun magic-compare-procedures (cases first second &key reference
                                         (observe (lambda (_ value) value))
                                         (describe (lambda (item) (format "%s" item))))
  "Run FIRST and SECOND once each on every item of CASES in order.
OBSERVE maps (case, raw result) to a comparable value. REFERENCE maps
a case to its independent expectation, including nil. Omit REFERENCE
for unjudged comparisons. Caller supplies trusted procedures and handles
isolation of mutable inputs and side effects. Quitting stops the run."
  (magic-library--stage "compare procedures"
    (list :kind 'experiment
          :rows (cl-loop for input in cases for i from 1
                         for ref = (when reference (list (funcall reference input)))
                         for title = (funcall describe input)
                         collect (list :number i :case input :title title :reference ref
                                       :first (magic-experiment--observe first input observe)
                                       :second (magic-experiment--observe second input observe))))))

(defun magic-experiment-rows (experiment &optional filter)
  "Select all, changes, shared errors, regressions or retained examples."
  (seq-filter
   (lambda (r)
     (let ((status (magic-experiment--status r)))
       (pcase filter
         ((or 'all 'nil) t)
         ('changes (memq status '(differ regression improvement both-wrong)))
         ('retained (plist-get r :keep))
         (_ (eq status filter)))))
   (plist-get experiment :rows)))

(defvar-local magic-experiment-result nil)
(defvar-local magic-experiment-filter 'all)

(defun magic-current-experiment (&optional buffer)
  "Return the edited experiment from BUFFER, or choose an open comparison."
  (let ((views (seq-filter (lambda (b) (buffer-local-value 'magic-experiment-result b)) (buffer-list))))
    (with-current-buffer
        (or buffer (and magic-experiment-result (current-buffer))
            (cond ((null views) (user-error "Open an experiment first"))
                  ((cdr views) (completing-read "Experiment: " (mapcar #'buffer-name views) nil t))
                  (t (car views))))
      (or magic-experiment-result (user-error "No experiment in this buffer")))))

(defun magic-experiment--brief (object)
  (let ((print-circle t) (print-length 4) (print-level 3))
    (cond ((eq object t) "Yes") ((null object) "No")
          (t (truncate-string-to-width (string-clean-whitespace (format "%s" object)) 17 nil nil "…")))))

(defun magic-experiment--row ()
  (or (get-text-property (point) 'magic-experiment-row) (user-error "Choose a case")))

(defun magic-experiment--render (&optional focus)
  (let* ((inhibit-read-only t) (run magic-experiment-result)
         (rows (magic-experiment-rows run magic-experiment-filter))
         first target)
    (erase-buffer)
    (insert (propertize "Compare procedures" 'face 'bold)
            (format "   %s   Cases %d   Differences %d   Shared errors %d   Failed %d\n\n"
                    magic-experiment-filter (length (plist-get run :rows))
                    (length (magic-experiment-rows run 'changes))
                    (length (magic-experiment-rows run 'shared-error))
                    (length (magic-experiment-rows run 'failed)))
            (propertize (format "   %-13s %-18s %-18s %s\n" "Result" "First" "Second" "Requirement") 'face 'bold))
    (dolist (row rows)
      (let ((a (plist-get row :first)) (b (plist-get row :second)) (start (point)))
        (unless first (setq first start))
        (when (eq row focus) (setq target start))
        (insert (format "%s  %-13s %-18s %-18s %s%s\n"
                        (if (plist-get row :keep) "*" " ")
                        (let ((status (magic-experiment--status row)))
                          (propertize (replace-regexp-in-string "-" " " (symbol-name status))
                                      'face (pcase status
                                              ((or 'regression 'shared-error 'failed 'both-wrong) 'error)
                                              ('improvement 'success) ('differ 'warning) (_ 'default))))
                        (if (plist-get a :error) "error" (magic-experiment--brief (plist-get a :observation)))
                        (if (plist-get b :error) "error" (magic-experiment--brief (plist-get b :observation)))
                        (string-clean-whitespace (plist-get row :title))
                        (if (plist-get row :review) "  [reviewed]" "")))
        (add-text-properties start (point) (list 'magic-experiment-row row))))
    (unless rows (insert "No cases in this view. Press a for all.\n"))
    (insert "\nRET inspects both results. A review changes the expectation. Original observations remain available.\n")
    (set-buffer-modified-p nil)
    (goto-char (or target first 1))))

(defun magic-experiment--edit (key value)
  (let* ((old (magic-experiment--row)) (new (plist-put (copy-sequence old) key value)))
    (setq magic-experiment-result
          (map-merge 'plist magic-experiment-result
                     (list :rows (mapcar (lambda (item) (if (eq old item) new item))
                                         (plist-get magic-experiment-result :rows)))))
    (magic-experiment--render new)))

(defun magic-retain-example ()
  "Toggle retention of this real case and both results in the current value."
  (interactive)
  (magic-experiment--edit :keep (not (plist-get (magic-experiment--row) :keep))))

(defun magic-experiment-review (which)
  "Use an observed outcome as the expectation, or restore the reference."
  (interactive (list (intern (completing-read "Expected result: " '("first" "second" "restore") nil t))))
  (let ((obs (plist-get (magic-experiment--row) (intern (concat ":" (symbol-name which))))))
    (when (and (not (eq which 'restore)) (or (null obs) (plist-get obs :error)))
      (user-error "Choose an observed result"))
    (magic-experiment--edit :review (unless (eq which 'restore) (list (plist-get obs :observation))))))

(defun magic-experiment-inspect ()
  "Inspect inputs, reference, both complete results, errors and timings."
  (interactive)
  (let ((row (magic-experiment--row)) (print-circle t) (print-level nil) (print-length nil))
    (magic-studio-value-open
     (plist-get row :title)
     (concat (format "Requirement   %s\nOutcome       %s\n" (plist-get row :title)
                     (magic-experiment--status row))
             (mapconcat
              (lambda (item)
                (let* ((result (plist-get row (car item))) (value (plist-get result :value)))
                  (format "\n%s   %.3f ms wall · %.3f ms Emacs CPU\n%s\n"
                          (cdr item) (* 1000 (plist-get result :wall)) (* 1000 (plist-get result :cpu))
                          (or (plist-get result :error)
                              (and (listp value) (stringp (plist-get value :text)) (plist-get value :text))
                              (pp-to-string (plist-get result :observation))))))
              '((:first . "First") (:second . "Second")) "\n")
             "\nCaptured values\n" (pp-to-string row)))))

(defun magic-experiment-filter (mode)
  (setq magic-experiment-filter mode)
  (magic-experiment--render))

(defvar-keymap magic-experiment-mode-map
  "RET" #'magic-experiment-inspect "m" #'magic-retain-example "e" #'magic-experiment-review
  "a" (lambda () (interactive) (magic-experiment-filter 'all))
  "d" (lambda () (interactive) (magic-experiment-filter 'changes))
  "s" (lambda () (interactive) (magic-experiment-filter 'shared-error))
  "r" (lambda () (interactive) (magic-experiment-filter 'regression))
  "k" (lambda () (interactive) (magic-experiment-filter 'retained)))

(define-derived-mode magic-experiment-mode special-mode "Magic experiment"
  "Inspect retained observations. Browsing performs no calls."
  (setq-local header-line-format
              " a all   d differences   s shared errors   r regressions   RET details   e review   m retain   k retained"))

(defun magic-experiment-show (result)
  "Open an editable local interpretation of RESULT."
  (unless (eq (plist-get result :kind) 'experiment) (user-error "Supply a comparison"))
  (let ((view (generate-new-buffer "*Magic experiment*")))
    (with-current-buffer view
      (magic-experiment-mode)
      (setq magic-experiment-result result)
      (magic-experiment--render))
    (save-current-buffer (pop-to-buffer view))
    view))

(defun magic-compare-readings (first second anchors)
  "Check both retained readings against required literal ANCHORS.
Each result keeps selected objects, the exact assembled Text and original
reading. Presence is tested after joining whitespace. No new inference."
  (let ((record (lambda (r)
                  (let ((value (list :reading r :text (magic-reading-text r)
                                     :selected (magic-reading-rows r))))
                    (lambda (_) value)))))
    (magic-compare-procedures
     anchors (funcall record first) (funcall record second)
     :reference (lambda (_) t)
     :observe (lambda (needle result)
                (and (string-search needle (string-clean-whitespace (plist-get result :text))) t)))))

(defun magic-experiment (&optional first second)
  "Compare two local retrieval expressions on the actual cancellation guides.
With a prefix choose the regular expressions. No inference or external access."
  (interactive (when current-prefix-arg
                 (list (read-regexp "First retrieval expression: " "cancel")
                       (read-regexp "Second retrieval expression: " "abort\\|withdraw"))))
  (let* ((docs (expand-file-name "../docs/" magic-library-directory))
         (files (cl-remove-if-not #'file-readable-p
                                  (list (expand-file-name "PAUSE.md" docs)
                                        (expand-file-name "PROGRAMMING.md" docs))))
         (files (or files (list (expand-file-name "../README.md" magic-library-directory))))
         (rows (cl-loop for f in files
                        append (magic-buffer-sections (find-file-noselect f))))
         (acquire
          (lambda (pattern)
            (lambda (_case)
              (let* ((case-fold-search t)
                     (items (seq-filter (lambda (obj) (string-match-p pattern (magic-object-text obj))) rows)))
                (list :pattern pattern :objects items
                      :text (mapconcat #'magic-object-text items "\n\n")))))))
    (magic-experiment-show
     (magic-compare-procedures
      '("Abort this call" "withdraws delivery" "A cancellation while queued consumes no call"
        "worker may still complete" "Never infer a refund" "A provider failure after handoff still counts")
      (funcall acquire (or first "cancel")) (funcall acquire (or second "abort\\|withdraw"))
      :reference (lambda (_) t)
      :observe (lambda (needle result)
                 (and (string-search needle (string-clean-whitespace (plist-get result :text))) t))))))

(provide 'magic-experiment)
;;; magic-experiment.el ends here
