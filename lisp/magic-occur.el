;;; magic-occur.el --- Semantic Occur over original Emacs objects -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

(require 'magic-collections)
(require 'magic-studio-value)
(declare-function magic-repl "magic-repl" (&optional new))
(declare-function magic-repl-set-objects "magic-repl" (objects))

;;;###autoload
(defun magic-buffer-paragraphs (&optional buffer)
  "Capture nonblank paragraphs in BUFFER's restriction as original spans."
  (magic-objects--stage 'paragraphs
    (with-current-buffer (or buffer (current-buffer))
      (save-excursion
        (save-match-data
          (goto-char (point-min))
          (let ((previous (point-min)) items)
            (while (re-search-forward "[^ \t\r\n]" nil t)
              (let ((start (max previous (line-beginning-position))))
                (goto-char start)
                (forward-paragraph)
                (when (<= (point) start) (goto-char start) (forward-line))
                (setq previous (point))
                (push (magic-objects--stage 'paragraph
                        (magic-objects--span 'region start (point))) items)))
            (nreverse items)))))))

(defvar-local magic-occur-assessment nil "Original grouped Decision and source rows.")
(defvar-local magic-occur--minimum 0)
(defvar-local magic-occur--marks nil)
(defvar-local magic-occur--visible nil)

(defun magic-occur--row ()
  (or (get-text-property (point) 'magic-occur-row)
      (user-error "Choose a result row")))

(defun magic-occur--excerpt (text width)
  (truncate-string-to-width
   (string-clean-whitespace (substring-no-properties text 0 (min (length text) (* 3 width))))
   width nil nil "…"))

(defun magic-occur--render (&optional focus)
  (magic-library--stage "occur render"
    (let ((inhibit-read-only t) first target)
      (setq magic-occur--visible (magic-rank magic-occur-assessment :minimum magic-occur--minimum))
      (erase-buffer)
      (insert (propertize (plist-get magic-occur-assessment :query) 'face 'bold)
              (format "\n%d of %d · P ≥ %s · %d marked (%d hidden) · A select visible\n\n"
                      (length magic-occur--visible) (length (plist-get magic-occur-assessment :rows))
                      magic-occur--minimum (length magic-occur--marks)
                      (cl-count-if-not (lambda (r) (memq r magic-occur--visible)) magic-occur--marks)))
      (dolist (row magic-occur--visible)
        (let* ((start (point)) (label (plist-get row :label)) (body (plist-get row :text))
               (score (plist-get row :probability)))
          (unless first (setq first start))
          (when (eq focus row) (setq target start))
          (insert (if (memq row magic-occur--marks) "* " "  ")
                  (propertize (format "%.4f  " score) 'face 'font-lock-constant-face)
                  (propertize (magic-occur--excerpt label 42) 'face 'link) "  "
                  (magic-occur--excerpt
                   (if (string-prefix-p label body)
                       (substring body (length label) (min (length body) (+ 300 (length label))))
                     body) 100) "\n")
          (add-text-properties start (point)
                               (list 'magic-occur-row row
                                     'help-echo (format "%s · %s" (plist-get row :id) score)))))
      (unless first (insert "No results at this cutoff. Press t to lower it.\n"))
      (goto-char (or target first (point-min)))
      (set-buffer-modified-p nil))))

(defun magic-occur-threshold (minimum)
  "Filter the display at MINIMUM, retaining hidden marks."
  (interactive (list (read-number "Minimum probability: " magic-occur--minimum)))
  (magic-library--policy minimum nil)
  (let ((focus (get-text-property (point) 'magic-occur-row)))
    (setq magic-occur--minimum minimum)
    (magic-occur--render focus)))

(defun magic-occur-mark (&optional clear)
  "Toggle this result, or remove all marks with CLEAR."
  (interactive)
  (let ((row (unless clear (magic-occur--row))))
    (cond (clear (setq magic-occur--marks nil))
          ((memq row magic-occur--marks) (setq magic-occur--marks (delq row magic-occur--marks)))
          (t (push row magic-occur--marks)))
    (magic-occur--render row)))

(defun magic-occur-select-visible ()
  "Replace the marks with exactly the currently visible rows."
  (interactive)
  (setq magic-occur--marks (copy-sequence magic-occur--visible))
  (magic-occur--render (get-text-property (point) 'magic-occur-row)))

(defun magic-occur-selected (&optional visible)
  "Return explicit marks, including hidden marks, in original order.
With VISIBLE return the visible rows instead, without changing any marks."
  (if visible (magic-filter magic-occur-assessment :minimum magic-occur--minimum)
    (magic-filter magic-occur-assessment :predicate (lambda (row) (memq row magic-occur--marks)))))

(defun magic-occur-text ()
  "Inspect the exact frozen Text used for this row."
  (interactive)
  (let ((row (magic-occur--row)))
    (magic-studio-value-open (plist-get row :label) (plist-get row :text))))

(defun magic-occur-visit ()
  "Visit the original Emacs object or inspect its frozen projection."
  (interactive)
  (magic-library--stage "occur visit"
    (let* ((row (magic-occur--row)) (object (plist-get row :object)))
      (cond ((magic-object-p object) (magic-object-visit object))
            ((bufferp object)
             (unless (and (buffer-live-p object)
                          (with-current-buffer object
                            (equal (buffer-substring-no-properties (point-min) (point-max))
                                   (plist-get row :text))))
               (user-error "Original buffer changed or closed. Use v for its captured text"))
             (pop-to-buffer object))
            (t (magic-occur-text))))))

(defun magic-occur-bind ()
  "Bind the selected Magic objects in the prompt REPL, without inference."
  (interactive)
  (let ((objects (magic-occur-selected)))
    (unless (and objects (cl-every #'magic-object-p objects))
      (user-error "Select native Magic objects to bind"))
    (require 'magic-repl)
    (magic-repl)
    (magic-repl-set-objects objects)))

(defun magic-occur--refine-group (query)
  "Reproject selected frozen rows and reattach originals by row identity."
  (magic-library--stage "occur refine subset"
    (let* ((selected (or magic-occur--marks (user-error "Mark rows or press A for all visible rows")))
           (rows (seq-filter (lambda (row) (memq row selected))
                             (plist-get magic-occur-assessment :rows)))
           (label (lambda (r) (plist-get r :label)))
           (body (lambda (r) (plist-get r :text)))
           (group (if (eq (plist-get magic-occur-assessment :predicate) 'membership)
                      (magic-membership-group query rows :describe label :text body)
                    (magic-library-group 'assess query rows :describe label :text body))))
      (dolist (row (plist-get group :rows))
        (setf (plist-get row :object) (plist-get (plist-get row :object) :object)))
      group)))

(defun magic-occur-refine (query)
  "Ask one new Decision about the selected frozen rows in a separate view."
  (interactive
   (list (read-string (format "Ask a new Decision about %d sources: "
                              (length (magic-occur-selected)))
                      (plist-get magic-occur-assessment :query) 'no-history)))
  (magic-occur-results (magic-library--decide (magic-occur--refine-group query))))

(defvar-local magic-occur-continuation nil
  "Continuation pending in this selection buffer, or nil.")
(defvar-local magic-occur-completion nil "Last completed continuation value.")

(defun magic-occur-resume ()
  "Consume this buffer's continuation once, passing original selected objects.
No marks leaves the continuation pending. Errors after
entry do not rearm the continuation, since its effects may have occurred."
  (interactive)
  (let ((next magic-occur-continuation) (view (current-buffer)))
    (unless next (user-error "No pending computation"))
    (let ((objects (or (magic-occur-selected) (user-error "Select some material"))))
      (setq magic-occur-continuation nil)
      (setq header-line-format " Selection consumed    RET visit    v text    q leave")
      (let ((value (magic-library--stage "resume selection" (funcall next objects))))
        (when (buffer-live-p view)
          (with-current-buffer view (setq magic-occur-completion value)))
        value))))

(defun magic-request-selection (assessment next &optional minimum)
  "Return a selection buffer immediately. C-c C-c continues with NEXT.
NEXT receives the original objects, in source order. Closing the buffer
abandons the pending action. Each buffer owns a separate continuation."
  (unless (functionp next) (user-error "Supply a function of one selection"))
  (let ((buffer (magic-occur-results assessment minimum)))
    (with-current-buffer buffer
      (setq magic-occur-continuation next)
      (setq header-line-format
            " m mark    u clear    t threshold    A select visible    C-c C-c use marks    q leave"))
    buffer))

(autoload 'magic-macro-rehearse-selected "magic-macros" nil t)
(defvar-keymap magic-occur-mode-map
  :parent special-mode-map
  "X" #'magic-macro-rehearse-selected "C-c C-c" #'magic-occur-resume
  "RET" #'magic-occur-visit "v" #'magic-occur-text
  "t" #'magic-occur-threshold "m" #'magic-occur-mark
  "u" (lambda () (interactive) (magic-occur-mark t))
  "A" #'magic-occur-select-visible
  "r" #'magic-occur-refine "b" #'magic-occur-bind
  "n" (lambda () (interactive) (forward-line 1))
  "p" (lambda () (interactive) (forward-line -1)))

(define-derived-mode magic-occur-mode special-mode "Semantic Occur"
  "Inspect native Decision scores. Only r asks another question."
  (setq-local header-line-format
              " RET visit  v text  t cutoff  m mark  u clear  r new Decision  b bind  q quit")
  (buffer-disable-undo))

;;;###autoload
(defun magic-occur-results (assessment &optional minimum)
  "Show an earlier `magic-assess' ASSESSMENT with local MINIMUM, default zero."
  (magic-library--stage "occur results"
    (magic-library--policy (or minimum 0) nil)
    (unless (and (eq (plist-get assessment :kind) 'assess) (plist-get assessment :rows))
      (user-error "Expected a grouped assessment"))
    (let ((buffer (generate-new-buffer "*Semantic Occur*")) ready)
      (unwind-protect
          (progn
            (with-current-buffer buffer
              (magic-occur-mode)
              (setq magic-occur-assessment assessment magic-occur--minimum (or minimum 0))
              (magic-occur--render))
            (pop-to-buffer buffer)
            (setq ready t)
            buffer)
        (unless ready (kill-buffer buffer))))))

;;;###autoload
(cl-defun magic-occur (query objects &key describe text (minimum 0))
  "Ask one grouped Decision for QUERY over OBJECTS and visit ranked results.
Interactively use accessible sections, falling back to paragraphs.
DESCRIBE and TEXT are optional projections. MINIMUM is a local cutoff."
  (interactive
   (let ((items (or (magic-buffer-sections) (magic-buffer-paragraphs))))
     (unless items (user-error "No sections or paragraphs in this restriction"))
     (list (read-string (format "Ask a Decision about %d %s: " (length items)
                                (if (eq (magic-object-kind (car items)) 'section)
                                    "sections" "paragraphs"))
                        nil 'no-history)
           items)))
  (magic-library--policy minimum nil)
  (magic-occur-results (magic-assess query objects :describe describe :text text) minimum))

(provide 'magic-occur)
;;; magic-occur.el ends here
