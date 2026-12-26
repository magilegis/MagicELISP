;;; magic-sources.el --- Acquire evidence through the active Emacs environment -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Native lookups make a finite set of actual candidates. The host can
;; inspect those candidates, ask about them, and retrieve more as needed.
;;; Code:
(require 'magic-objects)
(require 'magic-library)
(require 'magic-collections)
(require 'project)
(require 'xref)
(require 'thingatpt)

(declare-function magit-toplevel "magit-git" (&optional directory))
(declare-function magit-git-insert "magit-git" (&rest args))
(declare-function magit-rev-verify "magit-git" (rev))

(defun magic-project-buffers (&optional project)
  "Capture the accessible part of live file buffers in PROJECT.
Do not enumerate files on disk or implicitly widen restricted buffers."
  (magic-objects--stage 'project-buffers
    (let ((buffers (cl-remove-if-not #'buffer-file-name
                     (project-buffers (or project (project-current t))))))
      (when buffers (magic-objects-buffers buffers)))))

(defun magic-context-text (objects &optional separator project)
  "Assemble ordered OBJECTS using PROJECT or the captured Text of each."
  (magic-objects--stage 'assemble
    (mapconcat (or project #'magic-object-text) objects (or separator "\n\n"))))

(defun magic-sources--direct-call (name)
  "Check for NAME in direct Elisp operator position, outside strings/comments."
  (and (derived-mode-p 'emacs-lisp-mode)
       (let ((bounds (bounds-of-thing-at-point 'symbol)))
         (and bounds
              (equal name (buffer-substring-no-properties (car bounds) (cdr bounds)))
              (not (nth 8 (syntax-ppss (car bounds))))
              (save-excursion
                (goto-char (car bounds))
                (forward-comment (- (point)))
                (and (eq (char-before) ?\()
                     (not (memq (char-before (1- (point))) '(?\' ?`)))))))))

(defun magic-sources--xref (kind name buffer direct)
  "Resolve Xref hits into accessible definitions. Keep exact source associations."
  (magic-objects--stage 'xref
    (with-current-buffer (or buffer (current-buffer))
      (let* ((backend (or (xref-find-backend) (user-error "No Xref backend")))
             (identifier (if (symbolp name) (symbol-name name) name))
             (locations
              (magic-objects--stage 'xref-query
                (if (eq kind 'definitions)
                    (xref-backend-definitions backend identifier)
                  (xref-backend-references backend identifier))))
             (seen (make-hash-table :test 'equal)) results)
        (when (and direct (not (derived-mode-p 'emacs-lisp-mode)))
          (user-error "Direct operator filtering requires an Emacs Lisp source buffer"))
        (dolist (item locations)
          (let* ((location (xref-item-location item))
                 (marker (xref-location-marker location))
                 (source (marker-buffer marker)))
            (when (and source (marker-position marker))
              (with-current-buffer source
                (save-excursion
                  (when (<= (point-min) (marker-position marker) (point-max))
                    (goto-char marker)
                    (when (or (not direct) (magic-sources--direct-call identifier))
                      (when-let ((bounds (bounds-of-thing-at-point 'defun)))
                        (let* ((key (list source (car bounds) (cdr bounds)))
                               (obj (gethash key seen)))
                          (unless obj
                            (setq obj (magic-objects-defun))
                            (puthash key obj seen)
                            (push obj results))
                          (push item (magic-object-origin obj)))))))))))
        (nreverse results)))))

(defun magic-xref-definitions (identifier &optional buffer)
  "Return captured definitions resolved by BUFFER's active Xref backend."
  (magic-sources--xref 'definitions identifier buffer nil))

(defun magic-xref-references (identifier &optional buffer)
  "Capture enclosing functions at Xref references, including non-calls."
  (magic-sources--xref 'references identifier buffer nil))

(defun magic-xref-callers (identifier &optional buffer)
  "Find candidate direct calls in Elisp operator position via Xref.
This syntactic filter excludes definitions and ordinary data references.
Macros, quoted lists, dynamic invocation and unseen files limit coverage."
  (magic-sources--xref 'references identifier buffer t))

(defun magic-git-text (file revision)
  "Get a complete local Git blob through Magit, without a checkout.
FILE is a path in a working tree. REVISION is a commit or named revision.
The result is decoded Text. No user buffer or index is replaced."
  (magic-objects--stage 'revision
    (when (or (file-remote-p file) (not (stringp revision)) (string-prefix-p "-" revision))
      (user-error "Supply a local file and Git revision"))
    (require 'magit)
    (let* ((path (expand-file-name file))
           (default-directory (file-name-directory path))
           (root (or (magit-toplevel) (user-error "No Git working tree")))
           (relative (file-relative-name path root))
           (ref (or (magit-rev-verify revision) (user-error "Unknown Git revision"))))
      (when (string-prefix-p "../" relative) (user-error "Outside the Git root"))
      (with-temp-buffer
        (setq default-directory root)
        (unless (zerop (magit-git-insert "show" (concat ref ":" relative)))
          (user-error "Cannot read %s at the specified revision" relative))
        (buffer-substring-no-properties (point-min) (point-max))))))

(defun magic-selected-context (decision minimum &optional separator)
  "Assemble original JSON evidence entries whose predicate passes MINIMUM.
Use request order. Require one original string for each selected question ID."
  (magic-library--policy minimum nil)
  (let ((evidence (magic-decision--parse (magic-decision-evidence decision))))
    (unless (hash-table-p evidence) (user-error "Expected ID-keyed evidence"))
    (mapconcat #'identity
      (cl-loop for (id . p) in (magic-decision-predicates decision)
               when (>= p minimum)
               collect (let ((text (gethash id evidence)))
                         (unless (stringp text) (user-error "Missing original Text for %s" id))
                         text))
      (or separator "\n\n"))))



(defun magic-sources--declared-name (object)
  "Read only the operator and identifier from an actual definition."
  (with-temp-buffer
    (insert (magic-object-text object))
    (set-syntax-table emacs-lisp-mode-syntax-table)
    (goto-char 1)
    (forward-comment (point-max))
    (when (looking-at "(\\(?:cl-\\)?def\\(?:un\\|macro\\|subst\\)\\s-+\\(\\(?:\\sw\\|\\s_\\)+\\)")
      (match-string-no-properties 1))))

(cl-defun magic-trace-callers (question objects &key (minimum 0.35) (limit 3)
                                       (follow t) preview)
  "Investigate the first Elisp definition in OBJECTS through its callers.
Xref supplies direct call candidates. A single Decision ranks them. Follow
local definitions called by the selected functions. One reading receives
the original definition, selected callers, resolved helpers and any extra
OBJECTS. Keep all source associations, including omitted candidates."
  (magic-library--policy minimum limit)
  (let* ((target (or (car objects) (user-error "Capture an Elisp definition")))
         (buffer (magic-object-buffer (magic-object-check target)))
         (identifier (or (magic-sources--declared-name target)
                         (user-error "Expected an Emacs Lisp function definition")))
         (callers (magic-xref-callers identifier buffer))
         (criterion (format "Which callers of %s help answer this question? %s" identifier question)))
    (unless callers (user-error "Xref found no accessible direct callers of %s" identifier))
    (if preview
        (magic-library-prepare 'magic-decision-atom
          (plist-get (magic-library-group 'assess criterion callers) :context))
      (let* ((assessment (magic-assess criterion callers))
             (accepted (magic-rank assessment :minimum minimum :limit limit))
             (selected (mapcar (lambda (r) (plist-get r :object)) accepted))
             (root (with-current-buffer buffer (when-let ((p (project-current))) (project-root p))))
             helpers queries)
        (when (and follow selected root)
          (magic-objects--stage 'follow-selected
            (dolist (item selected)
              (let ((text (magic-object-text item)) (pos 0))
                (while (string-match "(\\(magic-[a-zA-Z0-9-]+\\)\\_>" text pos)
                  (let* ((name (match-string 1 text))
                         (sym (intern-soft name))
                         (file (and sym (symbol-file sym 'defun))))
                    (setq pos (match-end 0))
                    (when (and file (not (member name queries)) (not (equal name identifier))
                               (file-in-directory-p file root))
                      (push name queries)
                      (dolist (obj (magic-xref-definitions name (magic-object-buffer item)))
                        (unless (or (equal name (magic-sources--declared-name item))
                                    (not (equal name (magic-sources--declared-name obj))))
                          (push obj helpers))))))))))
        (let* ((sources (append (list target) selected (nreverse helpers) (cdr objects)))
               (rows (magic-collections--rows sources "r" nil nil)))
          (mapc #'magic-object-check sources)
          (append
           (if selected
               (magic-library--checked
                (magic-library-call 'magic-read-evidence
                 (list (cons "question" question) (cons "evidence" (magic-library--evidence rows))))
                #'magic-library--read rows)
             '(:status :no-match))
           (list :sources rows :assessment assessment :selected-callers selected
                 :lookups (nreverse queries) :omitted (cl-set-difference callers selected)
                 :decision (plist-get assessment :decision))))))))

(magic-library-register
 'source nil
 '((magic-trace-callers "Follow an Elisp definition through Xref, assess callers and quote selected code."
                        "question objects &key minimum limit follow preview" ("assess" "read_evidence")
                        "question")))

(provide 'magic-sources)
;;; magic-sources.el ends here
