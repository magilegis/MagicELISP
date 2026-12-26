;;; magic-studio-value.el --- Inspect a Magic Hole's Text -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; One immutable Text value, with an optional navigable JSON projection.
;; Never look up a key from the data as a symbol, file name or command.
;;; Code:
(require 'cl-lib)
(require 'json)
(require 'subr-x)

(defvar magic-studio-value-events nil
  "Local inspection stages [name wall-seconds Emacs-CPU-seconds success].
Newest first.  Inclusive stages contain their substeps.  No value data.")

(defvar magic-studio-value-gc-events nil
  "Local [name collection-count GC-seconds] samples, newest first.")

(defmacro magic-studio-value--time (name &rest body)
  (declare (indent 1))
  (let ((wall (gensym)) (cpu (gensym)) (ok (gensym)) (gc (gensym)) (count (gensym)))
    `(let ((,wall (current-time)) (,cpu (current-cpu-time)) (,gc gc-elapsed) (,count gcs-done) ,ok)
       (unwind-protect (prog1 (progn ,@body) (setq ,ok t))
         (push (vector ,name (float-time (time-since ,wall))
                       (float-time (time-subtract (current-cpu-time) ,cpu))
                       (or ,ok :false))
               magic-studio-value-events)
         (push (vector ,name (- gcs-done ,count) (- gc-elapsed ,gc))
               magic-studio-value-gc-events)))))

(cl-defstruct (magic-studio-value--item (:conc-name magic-studio-value--))
  start end parent label children value kind size row stop folded overlay
  indexed offsets next)

(defvar-local magic-studio-value--root nil)
(defvar-local magic-studio-value--text nil)
(defvar-local magic-studio-value--summary nil)
(defvar-local magic-studio-value--raw nil)
(defvar-local magic-studio-value--focus nil)
(defvar-local magic-studio-value--origin nil)

(defconst magic-studio-value--large-limit 131072)
(defconst magic-studio-value--page-size 16)
(defvar-local magic-studio-value--large nil)
(defvar-local magic-studio-value--return nil)

(defun magic-studio-value--status ()
  (pcase magic-studio-value--large
    ('pending "JSON unchecked")
    ('valid "JSON validated · paged index")
    ('failed "JSON unavailable")))

(defun magic-studio-value--preview ()
  (magic-studio-value--time "preview"
    (let ((inhibit-read-only t))
      (setq magic-studio-value--raw nil)
      (erase-buffer)
      (insert (propertize "Text preview" 'face 'bold) "   " magic-studio-value--summary
              "\n" (magic-studio-value--status) "   ·   r original Text   J browse JSON\n\n"
              (substring magic-studio-value--text 0 800)
              "\n\n…  Press r to read or search the complete Text.\n")
      (goto-char (point-min))
      (set-buffer-modified-p nil))))

(defun magic-studio-value--token (parent label)
  "Skip a validated token in a fundamental-mode buffer without decoding it."
  (let* ((start (point))
         (kind (pcase (char-after) (?\{ 'object) (?\[ 'array) (?\" 'string) (_ 'scalar))))
    (cond
     ;; Native validation establishes that the root covers all non-whitespace.
     ((null parent) (goto-char (point-max)) (skip-chars-backward " \t\r\n"))
     ((eq kind 'scalar) (skip-chars-forward "^, \t\r\n]}"))
     (t (goto-char (scan-sexps start 1))))
    (make-magic-studio-value--item :start start :end (point) :kind kind
                                   :parent parent :label label)))

(defun magic-studio-value--page-index (node offsets)
  "Scan just one level of NODE from the last offset in reverse stack OFFSETS."
  (magic-studio-value--time "index-page"
    (let ((text magic-studio-value--text)
          (object (eq (magic-studio-value--kind node) 'object))
          (first (* magic-studio-value--page-size (length offsets)))
          children next)
      (with-temp-buffer
        (magic-studio-value--time "page-source" (insert text))
        (goto-char (or (car offsets) (1+ (magic-studio-value--start node))))
        (magic-studio-value--skip)
        (dotimes (i magic-studio-value--page-size)
          (unless (memq (char-after) '(?\] ?\}))
            (let ((key (if object
                           (prog1 (json-serialize (json-parse-buffer))
                             (magic-studio-value--skip) (forward-char)
                             (magic-studio-value--skip))
                         (format "[%d]" (+ first i)))))
              (push (magic-studio-value--token node key) children))
            (magic-studio-value--skip)
            (when (eq (char-after) ?,) (forward-char) (magic-studio-value--skip))))
        (unless (memq (char-after) '(?\] ?\})) (setq next (point))))
      (setf (magic-studio-value--children node) (nreverse children)
            (magic-studio-value--offsets node) offsets
            (magic-studio-value--next node) next
            (magic-studio-value--indexed node) t))))

(defun magic-studio-value--page-show (node &optional target change offsets)
  (magic-studio-value--time "show-page"
    (let ((children
           (when (memq (magic-studio-value--kind node) '(array object))
             (if (and (not change) (magic-studio-value--indexed node))
                 (magic-studio-value--time "reuse-page" (magic-studio-value--children node))
               (magic-studio-value--page-index node offsets)
               (magic-studio-value--children node)))))
      (setq magic-studio-value--focus node magic-studio-value--raw nil)
      (magic-studio-value--time "render-page"
        (let ((inhibit-read-only t))
          (erase-buffer)
          (insert (format "Page %d%s · source previews · RET expand   u parent   [ ] pages   r original\n\n"
                          (1+ (length (magic-studio-value--offsets node)))
                          (if (magic-studio-value--next node) " · more" " · last")))
          (dolist (item (cons node children))
            (let* ((start (1- (magic-studio-value--start item)))
                   (end (1- (magic-studio-value--end item)))
                   (stop (min end (+ start (if (eq item node) 800 160))))
                   (branch (memq (magic-studio-value--kind item) '(array object))))
              (setf (magic-studio-value--row item) (point))
              (insert (if (eq item node) "▾ " (if branch "  ▸ " "    "))
                      (propertize (truncate-string-to-width (magic-studio-value--label item)
                                                            90 nil nil "…")
                                  'face 'font-lock-variable-name-face)
                      (format "   %s · %d chars  " (magic-studio-value--kind item) (- end start))
                      (if branch ""
                        (concat (substring magic-studio-value--text start stop)
                                (if (< stop end) "…" ""))) "\n")
              (put-text-property (magic-studio-value--row item) (point) 'magic-value item)))
          (goto-char (magic-studio-value--row (or target node)))
          (set-buffer-modified-p nil))))))

(defun magic-studio-value-browse ()
  "Validate large Text on demand and open its first JSON page."
  (interactive)
  (unless magic-studio-value--large (user-error "Use r for ordinary values"))
  (magic-studio-value--time "browse-large"
    (unless magic-studio-value--root
      (condition-case nil
          (magic-studio-value--time "validate-json"
            (ignore (json-parse-string magic-studio-value--text)))
        ((json-error json-parse-error excessive-lisp-nesting)
         (setq magic-studio-value--large 'failed)
         (unless magic-studio-value--raw (magic-studio-value--preview))
         (user-error "Cannot parse this Text as JSON. Use r for the original")))
      (setq magic-studio-value--large 'valid
            magic-studio-value--root
            (magic-studio-value--time "index-root"
              (let ((text magic-studio-value--text))
                (with-temp-buffer
                  (insert text)
                  (goto-char (point-min))
                  (magic-studio-value--skip)
                  (magic-studio-value--token nil "$"))))))
    (magic-studio-value--page-show magic-studio-value--root)))

(defun magic-studio-value-page (&optional back)
  "Show the next page of immediate children, or previous with BACK."
  (interactive)
  (unless (and magic-studio-value--large magic-studio-value--focus
               (not magic-studio-value--raw))
    (user-error "Open paged JSON with J first"))
  (magic-studio-value--time "change-page"
    (let* ((node magic-studio-value--focus)
           (offsets (magic-studio-value--offsets node))
           (next (magic-studio-value--next node)))
      (unless (if back offsets next) (user-error "No more pages in this direction"))
      (magic-studio-value--page-show node nil t (if back (cdr offsets) (cons next offsets))))))

(defun magic-studio-value--large-toggle ()
  (cond
   ((not magic-studio-value--raw)
    (setq magic-studio-value--return (magic-studio-value--at)
          magic-studio-value--raw t)
    (magic-studio-value--render magic-studio-value--return))
   (magic-studio-value--focus
    (magic-studio-value--page-show magic-studio-value--focus magic-studio-value--return))
   (t (magic-studio-value--preview))))

(defun magic-studio-value--format-size (s)
  (format "%d chars · %d UTF-8 bytes" (length s)
          (string-bytes (encode-coding-string s 'utf-8-unix))))

(defun magic-studio-value--skip ()
  (skip-chars-forward " \r\n\t"))

(defun magic-studio-value--read (parent label)
  "Index a validated JSON token at point with its source positions.
Use the native parser for each key and scalar.  Traverse containers in
source order, preserving duplicate keys and original numeric spellings."
  (magic-studio-value--skip)
  (let* ((start (point))
         (item (make-magic-studio-value--item :start start :parent parent :label label))
         (object (eq (char-after) ?\{)))
    (if (or object (eq (char-after) ?\[))
        (let ((close (if object ?\} ?\])) (i 0) children)
          (setf (magic-studio-value--kind item) (if object 'object 'array))
          (forward-char)
          (magic-studio-value--skip)
          (while (not (eq (char-after) close))
            (when (> i 0) (forward-char) (magic-studio-value--skip))
            (let ((key (if object
                           (prog1 (json-serialize (json-parse-buffer))
                             (magic-studio-value--skip) (forward-char))
                         (format "[%d]" i))))
              (push (magic-studio-value--read item key) children))
            (cl-incf i)
            (magic-studio-value--skip))
          (forward-char)
          (setf (magic-studio-value--children item) (nreverse children)))
      (let ((value (json-parse-buffer)))
        (if (stringp value)
            (setf (magic-studio-value--kind item) 'string (magic-studio-value--value item) value
                  (magic-studio-value--size item) (magic-studio-value--format-size value))
          (setf (magic-studio-value--kind item) 'scalar
                (magic-studio-value--value item) (buffer-substring-no-properties start (point))))))
    (setf (magic-studio-value--end item) (point))
    item))

(defun magic-studio-value--parse ()
  (condition-case nil
      (progn
        (magic-studio-value--time "validate-json"
          (ignore (json-parse-string magic-studio-value--text)))
        (magic-studio-value--time "index-json"
          (goto-char (point-min))
          (magic-studio-value--read nil "$")))
    ;; Text is not required to be JSON.  Preserve it if the native parser
    ;; cannot represent a particular lexical form or nesting depth.
    ((json-error json-parse-error end-of-buffer excessive-lisp-nesting) nil)))

(defun magic-studio-value--path (node)
  (let (parts)
    (while node
      (let ((key (magic-studio-value--label node)))
        (push (if (string-prefix-p "\"" key) (concat "[" key "]") key) parts))
      (setq node (magic-studio-value--parent node)))
    (apply #'concat parts)))

(defun magic-studio-value--at ()
  (when magic-studio-value--root
    (if magic-studio-value--raw
        (let ((node magic-studio-value--root) child)
          (while (setq child (cl-find-if
                              (lambda (item) (<= (magic-studio-value--start item) (point) (1- (magic-studio-value--end item))))
                              (magic-studio-value--children node)))
            (setq node child))
          node)
      (get-text-property (min (point) (1- (point-max))) 'magic-value))))

(defun magic-studio-value--header ()
  (let ((item (unless (and magic-studio-value--large magic-studio-value--raw)
                (magic-studio-value--at))))
    (concat " " magic-studio-value--summary
            (cond (magic-studio-value--large
                   (concat (if magic-studio-value--raw "   Original Text · " "   ")
                           (magic-studio-value--status)))
                  (magic-studio-value--raw "   Original Text") (t "   JSON"))
            (when item
              (let ((path (magic-studio-value--path item)))
                (concat "   " (if magic-studio-value--large
                                  (truncate-string-to-width path 160 nil nil "…") path))))
            (when (and item (magic-studio-value--size item) (not magic-studio-value--raw))
              (concat "   Decoded " (magic-studio-value--size item))))))

(defun magic-studio-value--reveal (ov)
  (let ((item (overlay-get ov 'magic-item)))
    (setf (magic-studio-value--folded item) nil (magic-studio-value--overlay item) nil)
    (delete-overlay ov)
    (remove-overlays (magic-studio-value--row item) (1+ (magic-studio-value--row item)) 'magic-arrow item)))

(defun magic-studio-value--fold (item)
  (let* ((start (save-excursion (goto-char (magic-studio-value--row item)) (forward-line) (point)))
         (ov (make-overlay start (magic-studio-value--stop item)))
         (arrow (make-overlay (magic-studio-value--row item) (1+ (magic-studio-value--row item)))))
    (overlay-put arrow 'display "▸")
    (overlay-put arrow 'magic-arrow item)
    (overlay-put ov 'invisible 'magic-value)
    (overlay-put ov 'isearch-open-invisible #'magic-studio-value--reveal)
    (overlay-put ov 'magic-item item)
    (setf (magic-studio-value--folded item) t (magic-studio-value--overlay item) ov)))

(defun magic-studio-value--insert (item depth)
  (let ((children (magic-studio-value--children item)))
    (insert (make-string (* 2 depth) ?\s))
    (setf (magic-studio-value--row item) (point))
    (insert (if children "▾ " "  ")
            (propertize (magic-studio-value--label item) 'face 'font-lock-variable-name-face) "  ")
    (if (magic-studio-value--value item)
        (insert (if (equal "" (magic-studio-value--value item)) (propertize "\"\"" 'face 'shadow)
                  (magic-studio-value--value item)))
      (insert (propertize
               (format (if (eq (magic-studio-value--kind item) 'array) "[%d items]" "{%d fields}")
                       (length children)) 'face 'shadow)))
    (insert "\n")
    (put-text-property (- (magic-studio-value--row item) (* 2 depth)) (point) 'magic-value item)
    (dolist (child children) (magic-studio-value--insert child (1+ depth)))
    (setf (magic-studio-value--stop item) (point))
    (when (magic-studio-value--folded item) (magic-studio-value--fold item))))

(defun magic-studio-value--render (target)
  (magic-studio-value--time (if magic-studio-value--raw "render-original" "render-json")
    (let ((inhibit-read-only t))
      (remove-overlays)
      (erase-buffer)
      (if magic-studio-value--raw
          (progn (insert magic-studio-value--text)
                 (goto-char (if target (magic-studio-value--start target) (point-min))))
        (magic-studio-value--insert magic-studio-value--focus 0)
        (goto-char (magic-studio-value--row target)))
      (set-buffer-modified-p nil))))

(defun magic-studio-value--tree ()
  (when magic-studio-value--raw (user-error "Use r to return from original Text"))
  (when (and magic-studio-value--large (not (magic-studio-value--at)))
    (user-error "Use J for JSON, then select a row")))

(defun magic-studio-value-fold ()
  "Toggle this object or array, keeping descendant folds."
  (interactive)
  (magic-studio-value--tree)
  (if magic-studio-value--large (magic-studio-value-focus)
    (magic-studio-value--time "fold"
      (let ((item (magic-studio-value--at)))
        (unless (magic-studio-value--children item) (user-error "No children at this path"))
        (goto-char (magic-studio-value--row item))
        (if (magic-studio-value--folded item) (magic-studio-value--reveal (magic-studio-value--overlay item))
          (magic-studio-value--fold item))))))

(defun magic-studio-value--show (item)
  (if magic-studio-value--large (magic-studio-value--page-show item)
    (setq magic-studio-value--focus item)
    (setf (magic-studio-value--folded item) nil)
    (magic-studio-value--render item)))

(defun magic-studio-value-focus ()
  "Show only the branch at point."
  (interactive)
  (magic-studio-value--tree)
  (magic-studio-value--show (magic-studio-value--at)))

(defun magic-studio-value-parent ()
  "Show the parent of the focused branch."
  (interactive)
  (magic-studio-value--tree)
  (let ((parent (magic-studio-value--parent magic-studio-value--focus)))
    (unless parent (user-error "Already showing the whole value"))
    (if magic-studio-value--large
        (magic-studio-value--page-show parent magic-studio-value--focus)
      (magic-studio-value--show parent))))

(defun magic-studio-value-whole ()
  "Show the whole tree."
  (interactive)
  (magic-studio-value--tree)
  (magic-studio-value--show magic-studio-value--root))

(defun magic-studio-value-toggle ()
  "Switch between the original Text and decoded JSON at the current value."
  (interactive)
  (if magic-studio-value--large (magic-studio-value--large-toggle)
    (unless magic-studio-value--root (user-error "This Text has no JSON projection"))
    (let ((item (magic-studio-value--at)))
      (setq magic-studio-value--raw (not magic-studio-value--raw))
      (unless magic-studio-value--raw
        (let ((n item) inside)
          (while n
            (when (eq n magic-studio-value--focus) (setq inside t))
            (setq n (magic-studio-value--parent n))
            (when n (setf (magic-studio-value--folded n) nil)))
          (unless inside (setq magic-studio-value--focus magic-studio-value--root))))
      (magic-studio-value--render item))))

(defun magic-studio-value-jump ()
  "Choose a complete path and focus it, including previously folded branches."
  (interactive)
  (unless magic-studio-value--root (user-error "This Text has no JSON projection"))
  (when magic-studio-value--large (user-error "Use r and C-s to search all Text"))
  (let ((paths (magic-studio-value--time "collect-paths"
                 (let ((todo (list magic-studio-value--root)) result)
                   (while todo
                     (let ((node (pop todo)))
                       (push (cons (format "%s  @%d" (magic-studio-value--path node)
                                           (magic-studio-value--start node)) node) result)
                       (setq todo (append (magic-studio-value--children node) todo))))
                   (nreverse result)))))
    (let ((item (cdr (assoc (completing-read "Path and Text position: " paths nil t) paths))))
      (when item
        (setq magic-studio-value--raw nil)
        (magic-studio-value--show item)))))

(defun magic-studio-value-origin ()
  "Return to the recorded origin of this Hole."
  (interactive)
  (unless magic-studio-value--origin (user-error "No source location recorded"))
  (funcall magic-studio-value--origin))

(defvar-keymap magic-studio-value-mode-map
  :parent special-mode-map
  "J" #'magic-studio-value-browse
  "]" #'magic-studio-value-page
  "[" (lambda () (interactive) (magic-studio-value-page t))
  "TAB" #'magic-studio-value-fold
  "RET" #'magic-studio-value-focus
  "u" #'magic-studio-value-parent
  "w" #'magic-studio-value-whole
  "j" #'magic-studio-value-jump
  "r" #'magic-studio-value-toggle
  "o" #'magic-studio-value-origin
  "q" #'quit-window)

(define-derived-mode magic-studio-value-mode special-mode "Magic Value"
  "Inspect supplied Text.  Use C-s to search, even inside folded branches."
  (setq-local truncate-lines nil
              header-line-format '(:eval (magic-studio-value--header))
              mode-line-process '(:eval (if magic-studio-value--root
                                            "  r Text/JSON  TAB fold  RET focus  u parent  w whole  j path  o origin  q quit"
                                          "  C-s search  o origin  q quit")))
  (add-to-invisibility-spec 'magic-value))

(defun magic-studio-value-open (key text &optional origin)
  "Inspect KEY's actual TEXT and return the new read-only buffer.
ORIGIN, when supplied, is a zero-argument function for source navigation."
  (unless (stringp text) (user-error "A Magic Hole value must be Text"))
  (magic-studio-value--time "open"
    (let ((buf (generate-new-buffer "*Magic Value*")) ok)
      (unwind-protect
          (progn
            (with-current-buffer buf
              (magic-studio-value-mode)
              (buffer-disable-undo)
              (magic-studio-value--time "prepare-text"
                (setq magic-studio-value--origin origin
                      magic-studio-value--text (substring-no-properties text)
                      magic-studio-value--summary
                      (concat (substring-no-properties (format "%s" key)) "   "
                              (magic-studio-value--format-size magic-studio-value--text)))
                (when (>= (length text) magic-studio-value--large-limit)
                  (setq magic-studio-value--large 'pending
                        mode-line-process "  r original/back  J JSON  RET expand  [ ] pages  u parent  w root  o origin  q quit")))
              (if magic-studio-value--large (magic-studio-value--preview)
                (magic-studio-value--time "insert-source"
                  (let ((inhibit-read-only t)) (insert magic-studio-value--text)))
                (setq magic-studio-value--root (magic-studio-value--parse)
                      magic-studio-value--focus magic-studio-value--root
                      magic-studio-value--raw (null magic-studio-value--root))
                (magic-studio-value--render magic-studio-value--root)))
            (magic-studio-value--time "display" (pop-to-buffer buf))
            (setq ok t)
            buf)
        (unless ok (kill-buffer buf))))))

(provide 'magic-studio-value)
;;; magic-studio-value.el ends here
