;;; magic.el --- Semantic operations embedded in Emacs Lisp -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Bijan Tavassoli
;; SPDX-License-Identifier: AGPL-3.0-or-later
;; Version: 0.3.10.1
;; Package-Requires: ((emacs "29.1"))
;; Author: Bijan Tavassoli <bijan@tavasso.li>
;; Maintainer: Bijan Tavassoli <bijan@tavasso.li>
;; Keywords: lisp, ai
;; URL: https://github.com/magilegis/MagicELISP

;;; Commentary:
;; MagicELISP core runtime.  An Atom is a declared callable binding a template
;; to a tier; calling it is the semantic call, returning text.

;;; Code:
(require 'cl-lib) (require 'json) (require 'url) (require 'magic-template)

(defvar magic-env nil)
(defun magic-set-env (&rest kv) (setq magic-env kv))
(defun magic-env (key &optional default) (or (plist-get magic-env key) default))
(defun magic--merge-tiers (base incoming)
  "Merge INCOMING tier mapping into BASE by tier name.
Absent names inherit BASE. A non-nil INCOMING value replaces that tier.
The value :disabled emits an explicit disable marker for llm-kit."
  (let* ((base-key (lambda (key)
                     (cond ((symbolp key) key)
                           ((stringp key) (intern key))
                           (t key))))
         (result (mapcar (lambda (entry)
                           (cons (funcall base-key (car entry)) (cdr entry)))
                         (if (listp base) base nil))))
    (dolist (entry (append incoming nil))
      (let* ((name (funcall base-key (car entry)))
             (value (cdr entry))
             (cell (assoc name result)))
        (cond
         ((or (eq value :inherit)
              (and (listp value) (eq (cdr (assq 'inherit value)) t)))
          nil)
         ((eq value :disabled)
          (if cell (setcdr cell '((disabled . t)))
            (push (cons name '((disabled . t))) result)))
         ((null cell) (setq result (append result (list (cons name value)))))
         (t (setcdr cell value)))))
    result))
(defun magic-env-extend (env &rest kv)
  "Return a copy of ENV extended with KV.
:tiers merges by tier name instead of replacing the whole mapping.
Other keys replace their previous values."
  (let ((result (copy-sequence env)))
    (when (plist-member kv :tiers)
      (let ((base (plist-get result :tiers))
            (incoming (plist-get kv :tiers)))
        (setq result (plist-put result :tiers
                                (magic--merge-tiers (if (listp base) base nil)
                                                    incoming)))))
    (cl-loop for (key value) on kv by #'cddr
             unless (eq key :tiers)
             do (setq result (plist-put result key value)))
    result))
(defun magic-load-env (file)
  (let ((j (json-parse-string (with-temp-buffer (insert-file-contents file)
                                                (buffer-string))
                              :object-type 'alist :array-type 'array)))
    (magic-set-env :template-path (alist-get 'template_path j)
                   :tiers (alist-get 'tiers j)
                   :gateway (alist-get 'gateway j)
                   :trace-file (alist-get 'trace_file j)
                   :budget-max-calls (alist-get 'budget_max_calls j))))

;;;; magic.json/1 — the portable canonical projection
(defconst magic-json-max-int (1- (expt 2 53)))
(defun magic--json-string (value)
  "Return JSON string VALUE as decoded Emacs text on Emacs 29 and 30."
  (let ((encoded (json-serialize value)))
    (if (multibyte-string-p encoded)
        encoded
      (decode-coding-string encoded 'utf-8 t))))
(defun magic--cj (v)
  (cond
   ((null v) "null") ((eq v t) "true") ((eq v :false) "false")
   ((integerp v)
    (unless (<= (abs v) magic-json-max-int)
      (signal 'magic-error (list "magic-json: integer outside portable range" v)))
    (number-to-string v))
   ((stringp v) (magic--json-string v))
   ((vectorp v) (concat "[" (mapconcat #'magic--cj (append v nil) ",") "]"))
   ((hash-table-p v)
    (let (ps) (maphash (lambda (k x) (push (cons (format "%s" k) x) ps)) v)
         (magic--cj-obj ps)))
   ((and (consp v) (consp (car v)))
    (magic--cj-obj (mapcar (lambda (kv)
                             (cons (if (symbolp (car kv)) (symbol-name (car kv))
                                     (car kv))
                                   (cdr kv)))
                           v)))
   ((listp v) (concat "[" (mapconcat #'magic--cj v ",") "]"))
   (t (signal 'magic-error (list "magic-json: unsupported value" v)))))
(defun magic--cj-obj (pairs)
  (let ((sorted (sort (copy-sequence pairs)
                      (lambda (a b) (string< (car a) (car b))))))
    (cl-loop for (a b) on sorted while b
             when (equal (car a) (car b))
             do (signal 'magic-error (list "magic-json: duplicate key" (car a))))
    (concat "{" (mapconcat (lambda (kv) (concat (magic--json-string (car kv)) ":"
                                                (magic--cj (cdr kv))))
                           sorted ",")
            "}")))
(defun magic-json (value) "Portable canonical JSON text (magic.json/1)."
       (magic--cj value))
(defun magic-default (value fallback)
  "Optional-value projection: FALLBACK when VALUE is nil."
  (or value fallback))

;;;; Trace: one line per call, appended AFTER the terminal outcome
(defvar magic-trace-capture :off "Set to a list to capture records (tests).")
(defun magic--trace (record)
  (when (listp magic-trace-capture) (push record magic-trace-capture))
  (when-let ((file (magic-env :trace-file)))
    (with-temp-buffer (insert (magic--json-string record) "\n")
                      (let ((coding-system-for-write 'utf-8-unix))
                        (append-to-file (point-min) (point-max) file)))))

;;;; Providers: (funcall p BUNDLE) -> (:ok t :text S :receipt R)|(:ok nil ...)
(defvar magic-provider nil)
(defvar magic-current-arm nil "Host/campaign-selected experiment arm.")
(defvar magic-current-call-id nil
  "Dynamically bound call identity used by canonical Magic dispatch bundles.")

(defun magic-llmkit-provider (&optional gateway)
  (let ((url (or gateway (magic-env :gateway "http://127.0.0.1:8080"))))
    (lambda (bundle)
      (let* ((url-request-method "POST")
             (url-request-extra-headers '(("Content-Type" . "application/json")))
             (url-request-data (encode-coding-string (magic--json-string bundle) 'utf-8))
             (buf (url-retrieve-synchronously (concat url "/dispatch") t t 300)))
        (unless buf (signal 'magic-error (list "llm-kit daemon unreachable" url)))
        (unwind-protect
            (with-current-buffer buf
              (goto-char (point-min)) (re-search-forward "\n\n" nil 'move)
              (let* ((j (json-parse-string
                         (decode-coding-string
                          (buffer-substring-no-properties (point) (point-max))
                          'utf-8)
                         ;; Lists cannot round-trip arrays of ledger entries
                         ;; through json-serialize when writing the trace.
                         :object-type 'alist :array-type 'array))
                     (receipt (alist-get 'receipt j)))
                (if (eq (alist-get 'ok j) t)
                    (progn
                      (unless (and (listp receipt)
                                   (alist-get 'provider_identity receipt)
                                   (when-let ((ledger (alist-get 'pair_ledger receipt)))
                                     (and (vectorp ledger) (> (length ledger) 0)))
                                   (member (alist-get 'status
                                                     (alist-get 'usage receipt))
                                           '("exact" "estimate" "unknown")))
                        (signal 'magic-error
                                (list "llm-kit success receipt incomplete" receipt)))
                      (list :ok t :text (alist-get 'text j) :receipt receipt))
                  (list :ok nil :error (or (alist-get 'error j) "dispatch_failed")
                        :receipt receipt))))
          (when (buffer-live-p buf) (kill-buffer buf)))))))

;;;; Budget (reserved; the cheap counter)
(defvar magic--call-count 0)
(defun magic-reset-budget () (setq magic--call-count 0))

;;;; The atom: a declared callable — invoking it IS the semantic call
(defun magic--template (name)   ; no cache: stale prose is the worse trade
  (magic-template-load
   (expand-file-name (concat "templates/t_" name)
                     (or (magic-env :template-path)
                         (signal 'magic-error '("no :template-path in env"))))))

(defun magic--bundle (spec bindings &optional loaded)
  ;; A scoped call supplies its per-call template snapshot.  Projection
  ;; and rendering must see the same holes even when a store changes.
  (let* ((resolve (if loaded (lambda (name) (gethash name loaded)) #'magic--template))
         (user (magic-template-render (funcall resolve (plist-get spec :template))
                                      bindings))
         (sys (when-let ((s (plist-get spec :system)))
                (magic-template-render (funcall resolve s) bindings))))
    `((schema . "magic.dispatch/1")
      (call_id . ,(or magic-current-call-id
                      (format "call_%08x%08x"
                              (random #xffffffff) (random #xffffffff))))
      (atom . ,(symbol-name (plist-get spec :name)))
      (tier . ,(plist-get spec :tier))
      (on_unsupported . ,(or (plist-get spec :on-unsupported) "fold"))
      (arm . ,(or magic-current-arm :null))
      (components . ,(vconcat (delq nil
                                    (list (when sys `((role . "system") (text . ,sys)))
                                          `((role . "user") (text . ,user))))))
      (variants . ,(vconcat
                    (mapcar (lambda (v)
                              `((name . ,(symbol-name (car v)))
                                (for . ,(or (plist-get (cdr v) :for) :null))
                                (arm . ,(or (plist-get (cdr v) :arm) :null))
                                (text . ,(magic-template-render
                                          (funcall resolve (plist-get (cdr v) :template))
                                          bindings))))
                            (plist-get spec :variants))))
      (values . ,(mapcar (lambda (kv) (cons (intern (car kv)) (cdr kv))) bindings))
      ,@(when-let ((tiers (magic-env :tiers))) `((tiers . ,tiers))))))

(defun magic--invoke (spec &rest kwargs)
  (magic--dispatch
   spec (lambda ()
          (magic--bundle spec (cl-loop for (k v) on kwargs by #'cddr collect
                                       (cons (substring (symbol-name k) 1) v))))))

(define-error 'magic-dispatch-aborted "Magic stopped before provider dispatch" 'magic-error)

(defvar magic-dispatch-review-function nil
  "Optional dynamically scoped selector for pre-dispatch review.
Given a prepared bundle, return nil or a zero-argument review function.
Returning normally from review allows the call.  Signal to stop it.
This runs before charging the call counter or entering the provider.")

(defun magic--dispatch (spec prepare)
  "Prepare, optionally review, then hand off once.  Trace every exit.
Charge the local call budget only at handoff.  A provider may make
multiple attempts.  Its receipt determines commitment and actual usage."
  (let ((event (format "evt_%08x%08x" (random #xffffffff) (random #xffffffff)))
        (start (current-time)) (cpu (current-cpu-time))
        (phase "budget") (outcome "interrupted")
        preparation review-time provider-time entered err result)
    (cl-labels
        ((check-budget ()
           (when-let ((max (magic-env :budget-max-calls)))
             (when (>= magic--call-count max)
               (setq outcome "refused" phase "budget")
               (signal 'magic-error (list "budget_exceeded" max)))))
         (elapsed (t0) (* 1000.0 (float-time (time-since t0)))))
      (unwind-protect
          (condition-case e
              (progn
                (check-budget)
                (setq phase "prepare")
                (let* ((magic-current-call-id event)
                       (t0 (current-time))
                       (bundle (unwind-protect (funcall prepare) (setq preparation (elapsed t0))))
                       (provider (or magic-provider (signal 'magic-error '("no provider configured"))))
                       (review (and magic-dispatch-review-function
                                    (funcall magic-dispatch-review-function bundle))))
                  (when review
                    (setq phase "review")
                    (let ((magic-dispatch-review-function nil) (t1 (current-time)))
                      (unwind-protect (funcall review) (setq review-time (elapsed t1))))
                    (unless (eq provider magic-provider)
                      (signal 'magic-dispatch-aborted '("Provider changed during review"))))
                  ;; An interactive review or nested preparation can use the
                  ;; remaining budget. Never refund by decrementing a shared count.
                  (check-budget)
                  (let ((t2 (current-time)))
                    (setq phase "provider")
                    (cl-incf magic--call-count)
                    (setq entered t)
                    (unwind-protect (setq result (funcall provider bundle))
                      (setq provider-time (elapsed t2))))
                  (setq phase "response")
                  (unless (plist-get result :ok)
                    (signal 'magic-error (list "dispatch_failed" (plist-get result :error))))
                  (prog1 (plist-get result :text) (setq outcome "ok" phase "complete"))))
            (quit (setq err e outcome "quit") (signal (car e) (cdr e)))
            (error
             (setq err e)
             (unless (equal outcome "refused")
               (setq outcome (if (and (not entered)
                                      (memq 'magic-dispatch-aborted (get (car e) 'error-conditions)))
                                 "aborted" "error")))
             (signal (car e) (cdr e))))
        (let ((inhibit-quit t))
          (magic--trace
           `((id . ,event) (atom . ,(symbol-name (plist-get spec :name)))
             (tier . ,(plist-get spec :tier)) (arm . ,(or magic-current-arm :null))
             (outcome . ,outcome) (ok . ,(if (equal outcome "ok") t :false))
             (phase . ,phase) (budget_charged . ,(or entered :false))
             (provider_entered . ,(or entered :false))
             (duration_ms . ,(round (elapsed start)))
             (emacs_cpu_ms . ,(* 1000.0 (float-time (time-subtract (current-cpu-time) cpu))))
             ,@(when preparation `((prepare_ms . ,preparation)))
             ,@(when review-time `((review_ms . ,review-time)))
             ,@(when provider-time `((provider_ms . ,provider-time)))
             (usage . ,(or (and result (alist-get 'usage (plist-get result :receipt)))
                           '((status . "unavailable"))))
             ,@(when-let ((rc (and result (plist-get result :receipt))))
                 `((receipt . ,rc)))
             ,@(when err `((error . ,(format "%S" err)))))))))))

(defmacro magic-defatom (name &rest spec)
  "Declare atom NAME: a callable taking hole bindings as keyword args.
SPEC keys: :template :tier :system :variants :on-unsupported.
Calling NAME is the semantic call; result is text (strings all the way).
Module-level declaration is convention, never enforced."
  (declare (indent 1))
  (cl-loop for (k _v) on spec by #'cddr
           unless (memq k '(:template :tier :system :variants :on-unsupported))
           do (error "magic-defatom %s: unknown declaration key %s (authored semantics must not be silently discarded)" name k))
  `(progn
     (put ',name 'magic-declaration (lambda () (list :name ',name ,@spec)))
     (defun ,name (&rest kwargs)
       ,(format "Magic atom %s.\nTemplate %S.\nTier %S." name
                (plist-get spec :template) (plist-get spec :tier))
       (apply #'magic--invoke (list :name ',name ,@spec) kwargs))))

(provide 'magic)
;;; magic.el ends here
