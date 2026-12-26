;;; magic-live.el --- Resume an Emacs computation after an inference -*- lexical-binding:t -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Keep one prepared dispatch and the native trace. No subprocess, persistent
;; queue, hidden retries or transport-specific reconstruction of the payload.
;;; Code:
(require 'magic-studio-prepared)

(cl-defstruct (magic-job (:constructor magic-job--make))
  state item token worker value error records completion events)

(defvar-local magic-last-job nil "Most recent asynchronous job in a preparation buffer.")

(defun magic-job--time (job stage f)
  (let ((wall (current-time)) (cpu (current-cpu-time)) ok)
    (unwind-protect
        (prog1 (funcall f) (setq ok t))
      (push (vector stage (float-time (time-since wall))
                    (float-time (time-subtract (current-cpu-time) cpu)) (or ok :false))
            (magic-job-events job)))))

(defun magic-job-cancel (job)
  "Cancel a queued JOB or withdraw its callback after execution begins.
A handed-off request may still complete or incur cost. Keep its evidence."
  (interactive (list (or magic-last-job (user-error "No pending job here"))))
  (pcase (magic-job-state job)
    ('queued (cancel-timer (magic-job-token job)) (setf (magic-job-state job) 'cancelled))
    ((or 'running 'returning) (setf (magic-job-state job) 'detached))
    (_ (user-error "Job is already %s" (magic-job-state job))))
  (setf (magic-job-completion job) nil)
  (when (called-interactively-p 'interactive) (message "Magic job %s" (magic-job-state job)))
  (magic-job-state job))

(defun magic-job--on-main (fn &rest args)
  "Run FN with ARGS only when the main thread services the timer.
An Emacs network worker can also run timers while waiting for I/O."
  (if (eq (current-thread) main-thread)
      (apply fn args)
    (apply #'run-at-time .01 nil #'magic-job--on-main fn args)))

(defun magic-job--deliver (job)
  (unless (eq (magic-job-state job) 'detached)
    (let ((next (magic-job-completion job)))
      (setf (magic-job-completion job) nil
            (magic-job-state job) (if (magic-job-error job) 'failed 'done))
      (when next
        (condition-case err
            (magic-job--time job 'delivery (lambda () (funcall next job)))
          ((error quit) (setf (magic-job-state job) 'delivery-failed (magic-job-error job) err)))))))

(defun magic-job--execute (job provider env)
  (let ((magic-provider provider) (magic-env env)
        (magic-studio-capture-records nil) (magic-studio-capture-events nil)
        (magic-studio-capture-problems nil) (magic-trace-capture nil)
        (magic-context-events nil))
    (unwind-protect
        (condition-case err
            (setf (magic-job-value job)
                  (magic-job--time
                   job 'worker
                   (lambda () (magic-studio-capture
                           (magic-studio-invoke-prepared (magic-job-item job))))))
          ((error quit) (setf (magic-job-error job) err)))
      (setf (magic-job-records job) magic-studio-capture-records
            (magic-job-events job) (append magic-studio-capture-events
                                           magic-context-events (magic-job-events job)))
      (unless (eq 'detached (magic-job-state job))
        (setf (magic-job-state job) 'returning))
      (run-at-time 0 nil #'magic-job--on-main #'magic-job--deliver job))))

(defun magic-submit (prepared next)
  "Schedule PREPARED once. NEXT receives a finished job on the main thread.
Use a provider suitable for Emacs threads, such as the local llm-kit
connection. NEXT must check buffer identity before acting on a live target.
Cancel before the queue timer runs to avoid handoff. No review runs in a
worker. Interactive callers can use `magic-submit-at-point' to confirm."
  (unless (and magic-provider (functionp next) (fboundp 'make-thread))
    (user-error "Need a provider, a continuation and Emacs thread support"))
  (when magic-dispatch-review-function
    (user-error "Finish synchronous preflight before scheduling a separate job"))
  (let* ((provider magic-provider) (env (copy-tree magic-env t))
         (item (magic-studio-prepared--freeze (magic-studio-prepared--read prepared)))
         (job (magic-job--make :state 'queued :item item :completion next))
         (start (current-time)) (cpu (current-cpu-time)))
    (setf (magic-job-token job)
          (run-at-time
           0 nil #'magic-job--on-main
           (lambda ()
             (when (eq 'queued (magic-job-state job))
               (push (vector 'queue (float-time (time-since start))
                             (float-time (time-subtract (current-cpu-time) cpu)) t)
                     (magic-job-events job))
               (setf (magic-job-state job) 'running)
               (condition-case err
                   (setf (magic-job-worker job)
                         (make-thread (lambda () (magic-job--execute job provider env))
                                      "Magic prepared request"))
                 (error (setf (magic-job-error job) err) (magic-job--deliver job)))))))
    job))

(defun magic-job-show ()
  (interactive)
  (unless magic-last-job (user-error "No job here"))
  (if-let ((records (magic-job-records magic-last-job)))
      (magic-studio-history-show records)
    (message "Magic job %s  %s" (magic-job-state magic-last-job)
             (or (magic-job-error magic-last-job) ""))))

;;;###autoload
(defun magic-submit-at-point ()
  "Run the preparation once and leave focus with the programmer."
  (interactive)
  (unless magic-studio-prepared--item (user-error "Open a prepared call"))
  (when (and magic-last-job (memq (magic-job-state magic-last-job) '(queued running returning)))
    (user-error "There is a pending call in this buffer"))
  (when (yes-or-no-p (format "Submit %s once in the background? "
                             (magic-studio-prepared-name magic-studio-prepared--item)))
    (let ((target (current-buffer)) (callback magic-studio-prepared--callback)
          (independent magic-studio-prepared--independent))
      (setq magic-last-job
            (magic-submit magic-studio-prepared--item
                          (lambda (job)
                            ;; A prompt-owned continuation survives closing its viewer.
                            ;; Explicit withdrawal removes the continuation itself.
                            (when (and independent callback (magic-job-records job))
                              (funcall callback (car (magic-job-records job))))
                            (when (buffer-live-p target)
                              (with-current-buffer target
                                (when (eq job magic-last-job)
                                  (setq header-line-format
                                        (format "  %s   ·   C-c C-r inspect result" (magic-job-state job)))
                                  (when (and (not independent) callback (magic-job-records job))
                                    (funcall callback (car (magic-job-records job))))))))))
      (setq header-line-format "  Running   C-c C-k withdraw delivery   C-c C-r status"))))

(provide 'magic-live)
;;; magic-live.el ends here
