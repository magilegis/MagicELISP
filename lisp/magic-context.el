;;; magic-context.el --- Project a named context onto an Atom -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

(require 'magic)

(defvar magic-context-events nil
  "Newest first.  Vectors of stage, wall seconds, Emacs CPU seconds, success.")

(defun magic-context--time (stage fn)
  (let ((wall (current-time)) (cpu (current-cpu-time)) ok)
    (unwind-protect (prog1 (funcall fn) (setq ok t))
      (push (vector stage (float-time (time-since wall))
                    (float-time (time-subtract (current-cpu-time) cpu)) (or ok :false))
            magic-context-events))))

(defun magic-context--bindings (context names)
  (let ((missing (make-symbol "missing")))
    (mapcar
     (lambda (name)
       (let ((value (if (hash-table-p context) (gethash name context missing)
                      (alist-get name context missing nil #'equal))))
         (when (eq value missing) (signal 'magic-unbound-hole (list name)))
         (unless (stringp value) (signal 'magic-error (list "Expected text for hole" name)))
         (cons name value)))
     names)))

(defun magic-context--prepare (spec context arm validate-family &optional templates)
  (when (and templates (not (and (hash-table-p templates)
                                 (eq 'equal (hash-table-test templates)))))
    (signal 'magic-error '("Expected an equal hash table for template snapshots")))
  (let ((loaded (if templates (copy-hash-table templates) (make-hash-table :test 'equal)))
        names active seen)
    (maphash (lambda (k v)
               (unless (and (stringp k) (magic-template-p v))
                 (signal 'magic-error '("Expected template names and normalized templates"))))
             loaded)
    (cl-labels
        ((holes (name)
           (unless (gethash name loaded)
             (puthash name (magic-context--time "load-template" (lambda () (magic--template name)))
                      loaded))
           (append (magic-template-holes (gethash name loaded)) nil)))
      (let* ((system (when-let ((s (plist-get spec :system))) (holes s)))
             (base (delete-dups (append system (holes (plist-get spec :template))))))
        (setq names (copy-sequence base))
        (dolist (variant (plist-get spec :variants))
          (let* ((name (car variant)) (props (cdr variant))
                 (template (plist-get props :template))
                 (label (plist-get props :arm))
                 (selected (equal arm (unless (eq label :null) label))))
            (unless (and name (symbolp name) (not (memq name seen))
                         (cl-loop for (key _value) on props by #'cddr
                                  always (memq key '(:arm :template :for)))
                         (not (member (symbol-name name) '("" "default")))
                         (stringp template) (> (length template) 0)
                         (or (memq label '(nil :null)) (and (stringp label) (> (length label) 0))))
              (signal 'magic-error (list "Invalid or duplicate variant" name)))
            (push name seen)
            (when (or selected validate-family)
              (let ((extra (holes template)))
                (when (and validate-family
                           (cl-set-exclusive-or base (append system extra) :test #'equal))
                  (signal 'magic-error (list "Different variant hole signature" name)))
                (when selected
                  (setq names (append names extra))
                  (push variant active))))))
        (when (and arm (null active)) (signal 'magic-error (list "Undeclared arm" arm)))))
    (let ((bindings (magic-context--time "project"
                      (lambda () (magic-context--bindings context (delete-dups names)))))
          (scoped (plist-put (copy-sequence spec) :variants (nreverse active))))
      (magic-context--time "render" (lambda () (magic--bundle scoped bindings loaded))))))

(cl-defun magic-from-context (atom context &key (arm magic-current-arm) validate-family dry-run templates)
  "Render or call ATOM with only required strings from CONTEXT.
ATOM is a declared Atom symbol or a declaration plist including :name.
CONTEXT is a string-keyed alist or equal hash table.  ARM defaults to
`magic-current-arm'.  Explicit nil keeps unarmed variants only.
VALIDATE-FAMILY checks every variant's combined hole set against the base.
TEMPLATES optionally supplies in-memory normalized templates in an equal
hash table by template name.  Other templates come from the normal store.
DRY-RUN returns a private bundle without a budget, trace or provider call."
  (let* ((spec (if (symbolp atom)
                   (funcall (or (get atom 'magic-declaration)
                                (signal 'magic-error (list "Unknown Atom" atom))))
                 atom))
         (magic-current-arm (unless (eq arm :null) arm))
         (prepare (lambda () (magic-context--prepare spec context magic-current-arm validate-family templates))))
    (magic-context--time
     (if dry-run "dry-run" "invoke-inclusive")
     (lambda ()
       (if dry-run (funcall prepare)
         (let* ((provider magic-provider)
                (magic-provider
                 (when provider
                   (lambda (bundle)
                     (magic-context--time "provider-inclusive"
                       (lambda () (funcall provider bundle)))))))
           (magic--dispatch spec prepare)))))))

(provide 'magic-context)
;;; magic-context.el ends here
