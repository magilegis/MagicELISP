;;; magic-studio-capture.el --- Opt-in in-memory MagicELISP observation -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

;; Bind magic-provider and magic-env as for the ordinary program, then put
;; (magic-studio-capture ...) around its synchronous entry point.  Inspect
;; later with M-x magic-studio-capture-show.  No advice or hooks are installed.
;;
;; Only dynamic extent is observed.  Timers running in that extent may be
;; included.  Work scheduled for later and other threads is outside scope.
;; A command rebinding the provider may leave only its terminal trace.  A
;; command replacing the trace sink may leave no terminal record.  The native
;; trace file, if configured, is still written by Magic itself.  The observer
;; writes nothing.  The capture and open history buffers can contain private
;; material.  Clear the variable and kill those buffers to release references.

(require 'magic)
(require 'magic-studio-history)

(defvar magic-studio-pause-observers nil)

(defvar magic-studio-capture-records nil
  "Detached history records from the latest capture, in terminal trace order.")

(defvar magic-studio-capture-events nil
  "Newest first vectors of stage, wall seconds, Emacs CPU seconds and success.
Provider timing includes any transport and backend wait.  The observer
cannot separate backend CPU, GPU or unreported stages.  Native dispatch
duration includes the observer's request and reply snapshot overhead.")

(defvar magic-studio-capture-problems nil
  "Observer failures in the latest capture, as stage and condition name.
These never replace an error or return value from the actual program.")

(defun magic-studio-capture--timed (stage thunk)
  (let ((wall (current-time)) (cpu (current-cpu-time)) done)
    (unwind-protect (prog1 (funcall thunk) (setq done t))
      (push (vector stage (float-time (time-since wall))
                    (float-time (time-subtract (current-cpu-time) cpu))
                    (or done :false))
            magic-studio-capture-events))))

(defun magic-studio-capture--observe (stage thunk)
  "Contain errors from observation only.  THUNK never runs the program."
  (condition-case err
      (save-match-data (magic-studio-capture--timed stage thunk))
    (error (push (list stage (car err)) magic-studio-capture-problems) nil)))

(defun magic-studio-capture--snapshot (object)
  "Detach native JSON OBJECT, including all strings, from live program data."
  (json-parse-string (magic--json-string object)))

(defun magic-studio-capture--provider (provider pending)
  (lambda (bundle)
    ;; Forward provider-specific operations unchanged.  Never claim them as
    ;; Atom calls, even if they return a receipt.
    (if (not (and magic-current-call-id (consp bundle)
                  (equal (alist-get 'schema bundle) "magic.dispatch/1")
                  (equal (alist-get 'call_id bundle) magic-current-call-id)))
        (funcall provider bundle)
      (let ((entry (make-hash-table :test 'equal)))
        (magic-studio-capture--observe "snapshot dispatch"
          (lambda ()
            (puthash (copy-sequence magic-current-call-id) entry pending)
            (puthash "bundle" (magic-studio-capture--snapshot bundle) entry)))
        ;; Execute exactly once, outside the observer error handler.  Errors
        ;; and nonlocal exits belong to Magic and the original caller.
        (let ((reply (magic-studio-capture--timed "provider inclusive"
                       (lambda () (funcall provider bundle)))))
          (magic-studio-capture--observe "snapshot reply"
            (lambda ()
              (let ((copy (copy-sequence reply)))
                (unless (plist-get copy :ok) (setq copy (plist-put copy :ok :false)))
                (puthash "result" (magic-studio-capture--snapshot copy) entry))))
          reply)))))

(defun magic-studio-capture--collect (traces tail pending)
  "Join only new terminal TRACES before TAIL with PENDING by native call ID."
  (let (new records (index 0))
    ;; The existing capture list belongs to the caller.  Do not reverse or
    ;; truncate it, even when it started out empty.
    (while (and (consp traces) (not (eq traces tail)))
      (push (car traces) new)
      (setq traces (cdr traces)))
    (dolist (trace new)
      (cl-incf index)
      (when-let ((record
                  (magic-studio-capture--observe "index terminal trace"
                    (lambda ()
                      (let* ((terminal (magic-studio-capture--snapshot trace))
                             (id (gethash "id" terminal))
                             (raw (or (gethash id pending) (make-hash-table :test 'equal))))
                        (puthash "record" terminal raw)
                        (magic-studio-history--record raw "Memory capture" index))))))
        (push record records)))
    (nreverse records)))

(defun magic-studio-capture--run (thunk)
  (let* ((pending (make-hash-table :test 'equal))
         ;; A stopped call never enters the provider. Keep its inspected
         ;; bundle separately, matched by ID just like a completed one.
         (magic-studio-pause-observers
          (cons (lambda (bundle)
                  (magic-studio-capture--observe "snapshot review"
                    (lambda ()
                      (let ((entry (make-hash-table :test 'equal)))
                        (puthash "bundle" (magic-studio-capture--snapshot bundle) entry)
                        (puthash (copy-sequence magic-current-call-id) entry pending)))))
                magic-studio-pause-observers))
         (tail magic-trace-capture)
         (magic-provider (and magic-provider
                              (magic-studio-capture--provider magic-provider pending))))
    (unwind-protect
        (magic-studio-capture--timed "program inclusive" thunk)
      (setq magic-studio-capture-records
            (magic-studio-capture--observe "collect traces"
              (lambda () (magic-studio-capture--collect magic-trace-capture tail pending)))))))

(defun magic-studio-capture-call (thunk)
  "Observe one synchronous THUNK and return its value unchanged.
A new capture replaces the previous in-memory result, including on error.
Use the caller's existing list sink if enabled.  Otherwise collect into
a temporary list, leaving the ordinary trace file configuration alone."
  (setq magic-studio-capture-records nil magic-studio-capture-events nil
        magic-studio-capture-problems nil)
  (if (listp magic-trace-capture)
      (magic-studio-capture--run thunk)
    (let ((magic-trace-capture nil)) (magic-studio-capture--run thunk))))

(defmacro magic-studio-capture (&rest body)
  "Run BODY once, capturing native calls with the currently bound provider.
Bind the provider outside this form.  Inspect `magic-studio-capture-records'
afterward, even when BODY signaled an error.  This does not open a viewer."
  (declare (indent 0) (debug t))
  `(magic-studio-capture-call (lambda () ,@body)))

;;;###autoload
(defun magic-studio-capture-show (&optional index callback)
  "Inspect the last memory capture at INDEX, with optional source CALLBACK.
This only displays retained data.  No program or provider is run."
  (interactive)
  (unless magic-studio-capture-records (user-error "No terminal Magic calls captured"))
  (magic-studio-history-show magic-studio-capture-records index callback))

;;;###autoload
(defun magic-studio-capture-command (command)
  "Run a chosen interactive COMMAND once and inspect its Magic calls.
COMMAND runs normally, including any network use, costs or file writes.
On error the original signal propagates.  Use `magic-studio-capture-show'
afterward to inspect any terminal traces.  Only the provider active on
entry can be wrapped.  Asynchronous work may escape observation."
  (interactive (list (read-command "Run command once with Magic capture: ")))
  (when (eq command 'magic-studio-capture-command)
    (user-error "Choose an application command"))
  (prog1 (magic-studio-capture (command-execute command))
    (if magic-studio-capture-records
        (magic-studio-capture--observe "show capture" #'magic-studio-capture-show)
      (message "No terminal Magic calls captured"))))

(provide 'magic-studio-capture)
;;; magic-studio-capture.el ends here
