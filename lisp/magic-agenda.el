;;; magic-agenda.el --- An optional, repeatable reading of a day's Org entries -*- lexical-binding:t -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Scheduling belongs to ordinary Org and an owner's existing timer or cron.
;; Re-enter the computation on a chosen day, compare the actual projection,
;; and retain a cited reading only after validating it. No calendar writes.
;;; Code:
(require 'magic-edits)
(require 'magic-collections)
(require 'org-agenda)
(require 'calendar)

(defun magic-agenda-objects (files &optional day)
  "Collect original headings from FILES for DAY, an Org (month day year).
Use Org's schedule, deadline and timestamp processing. Deduplicate the
same heading by buffer and position while retaining all pertinent entries.
Read the whole agenda file, even if a visiting buffer is narrowed."
  (let ((date (or day (calendar-current-date))) (org-agenda-restrict nil)
        (org-agenda-buffer nil) (org-agenda-current-date nil)
        (enable-local-eval nil) (enable-local-variables :safe)
        (seen (make-hash-table :test 'equal)) results)
    (unless (calendar-date-is-valid-p date) (user-error "Invalid calendar date"))
    (magic-edits--time 'read-agenda
      (dolist (file files)
        (when (file-remote-p file) (user-error "Use explicitly selected local agenda files"))
        (dolist (line (org-agenda-get-day-entries (expand-file-name file) date :timestamp :deadline :scheduled))
          (let ((marker (or (get-text-property 0 'org-hd-marker line)
                            (get-text-property 0 'org-marker line))))
            (when (and (markerp marker) (marker-buffer marker))
              (with-current-buffer (marker-buffer marker)
                (save-restriction
                  (widen)
                  (save-excursion
                    (goto-char marker)
                    (when (org-before-first-heading-p)
                      (user-error "Agenda timestamp has no enclosing heading"))
                    (org-back-to-heading t)
                    (let* ((key (cons (current-buffer) (point)))
                           (obj (or (gethash key seen)
                                    (let ((row (magic-objects--span 'org (point) (line-end-position))))
                                      (puthash key row seen) (push row results) row))))
                      (push (list :date date :entry (substring-no-properties line)
                                  :kind (get-text-property 0 'type line))
                            (magic-object-origin obj))))))))))
      (nreverse results))))

(defun magic-agenda--text (obj)
  ;; Agenda rows already contain the heading. Repeating it makes literal
  ;; source references ambiguous and can invalidate every citation.
  (let ((entries (magic-object-origin obj)))
    (if (and (consp entries) (consp (car entries)) (plist-get (car entries) :entry))
        (concat "Agenda view for " (calendar-date-string (plist-get (car entries) :date))
                " · " (mapconcat (lambda (item) (format "%s" (plist-get item :kind))) entries ", ")
                "\n" (string-join (delete-dups (mapcar (lambda (item) (plist-get item :entry)) entries)) "\n"))
      (magic-object-text obj))))

(cl-defun magic-agenda-reading (purpose objects &key preview directory (scope "default"))
  "Create a cited reading of agenda OBJECTS. No change to source files.
PREVIEW returns the prepared request. With DIRECTORY, only invoke when the
rendered request differs, or the caller deliberately changes SCOPE.
Without DIRECTORY this is an ordinary one-call procedure."
  (unless (and (stringp purpose) (not (string-blank-p purpose))) (user-error "Supply a purpose"))
  (let* ((rows (magic-collections--rows objects "d" nil #'magic-agenda--text))
         (item (magic-library-prepare 'magic-read-evidence
                                      (list (cons "question" purpose)
                                            (cons "evidence" (magic-library--evidence rows))))))
    (if preview item
      (let* ((key (secure-hash 'sha256
                               (magic--json-string
                                (vector scope (assq-delete-all 'call_id (magic-studio-prepared--read item))))))
             (dest (and directory (expand-file-name (concat key ".json") directory)))
             (lock (and dest (concat dest ".lock"))) acquired)
        (when directory
          (when (file-remote-p directory) (user-error "Use a local private report directory"))
          (make-directory directory t))
        (unwind-protect
            (progn
              (when lock
                (condition-case nil (progn (make-directory lock) (setq acquired t))
                  (file-already-exists (user-error "This agenda reading is already claimed"))))
              (let* ((reuse (and dest (file-exists-p dest)))
                     (raw (if reuse
                              (magic-edits--time 'recover
                                (with-temp-buffer
                                  (let ((coding-system-for-read 'utf-8-unix)) (insert-file-contents dest))
                                  (let ((data (json-parse-string (buffer-string))))
                                    (unless (equal key (gethash "key" data)) (user-error "Unexpected agenda reading"))
                                    (gethash "raw" data))))
                            (magic-edits--time 'read-evidence (magic-studio-invoke-prepared item))))
                     (result (magic-library--checked raw #'magic-library--read rows)))
                (when (and dest (not reuse) (memq (plist-get result :status) '(:ok :abstained)))
                  (magic-edits--time 'retain
                    (let ((tmp (make-temp-file (expand-file-name ".agenda-" directory)))
                          (coding-system-for-write 'utf-8-unix))
                      (unwind-protect
                          (progn
                            (with-temp-file tmp
                              (insert (magic--json-string `((key . ,key) (raw . ,raw)
                                                             (scope . ,scope)
                                                             (inputs . ,(magic-library--evidence rows))))))
                            (rename-file tmp dest))
                        (when (file-exists-p tmp) (delete-file tmp))))))
                (append result (list :reused reuse :rows rows :file dest))))
          (when acquired (delete-directory lock)))))))

(cl-defun magic-agenda-run (files directory &key day (scope "default") preview)
  "Read Org entries for DAY from FILES. Skip empty days before inference.
A cron caller can supply a private DIRECTORY and a model configuration
revision in SCOPE. Uses the caller's existing Magic provider."
  (let* ((date (or day (calendar-current-date)))
         (items (magic-agenda-objects files date)))
    (if (not items) (list :status :empty :day date)
      (magic-agenda-reading
       (format "What is on this Org agenda view for %s? List each supplied entry once with a short exact reference to its distinctive heading. Preserve names and the source language. A warning may precede the due date. If timing or completion status is unclear, say so. Do not invent times, promise actions or send notifications."
               (calendar-date-string date))
       items :directory directory :scope scope :preview preview))))

(magic-library-register
 'agenda nil
 '((magic-agenda-reading "Brief a day from original headings and visible agenda evidence, with citations."
                         "purpose objects &key directory scope preview" ("read_evidence_system" "read_evidence")
                         "purpose" procedure)))

(provide 'magic-agenda)
;;; magic-agenda.el ends here
