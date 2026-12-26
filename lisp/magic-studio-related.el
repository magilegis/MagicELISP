;;; magic-studio-related.el --- Follow a key through related judgments -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Explicit, narrow association. Match a unique top-level JSON evidence
;; key in identical evidence Text. Never infer a live object or shared intent.
;;; Code:
(require 'magic-studio-decisions)
(require 'button)
(require 'xref)

(defvar-local magic-studio-related--text nil)

(defun magic-studio-related--entry (evidence key)
  "Return the single object entry for KEY, keeping its original bounds."
  (unless (stringp evidence) (user-error "One retained evidence Text is required"))
  (with-temp-buffer
    (insert evidence)
    (let* ((magic-studio-value--text evidence)
           (root (magic-studio-value--parse))
           (hits (when (and root (eq (magic-studio-value--kind root) 'object))
                   (cl-remove-if-not
                    (lambda (item) (equal (magic-studio-value--label item) (json-serialize key)))
                    (magic-studio-value--children root)))))
      (unless (= (length hits) 1)
        (user-error "No unique top-level evidence member for %s" key))
      (let ((node (car hits)))
        (list (1- (magic-studio-value--start node)) (1- (magic-studio-value--end node))
              (when (eq (magic-studio-value--kind node) 'string)
                (magic-studio-value--value node)))))))

(defun magic-studio-related--rows (collection evidence key)
  "Find candidate associations by KEY in identical evidence packets."
  (let ((matched 0) (unreadable 0) rows)
    (seq-doseq (record collection)
      (let ((magic-studio-decisions--record record))
        (when (equal evidence (magic-studio-decisions--text "evidence" "user"))
          (cl-incf matched)
          (with-temp-buffer
            (setq magic-studio-decisions--record record)
            (magic-studio-decisions--decode)
            (if magic-studio-decisions--problem (cl-incf unreadable)
              (dolist (id magic-studio-decisions--ids)
                (let* ((question (gethash id magic-studio-decisions--questions))
                       (answer (magic-decision-answer magic-studio-decisions--batch id))
                       (kind (gethash "type" question))
                       (instructions (gethash "instructions" question)))
                  (when (equal key id)
                    (push (list record id nil instructions
                                (pcase kind
                                  ("noul" (format "P(true)  %s" (gethash "noul" answer)))
                                  ("score" (format "score  %s" (gethash "score" answer)))
                                  (_ (format "winner  %s" (gethash "choice" answer)))))
                          rows))
                  (when (and (equal kind "choice")
                             (gethash key (gethash "criteria" question)))
                    (push (list record id key instructions
                                (format "P(%s)  %s   ·   %s" key
                                        (gethash key (gethash "probabilities" answer))
                                        (gethash key (gethash "criteria" question))))
                          rows)))))))))
    (list matched unreadable (nreverse rows))))

(defun magic-studio-related-locate (source)
  "Visit an exact unique occurrence of this string in an existing SOURCE buffer."
  (interactive
   (list
    (if current-prefix-arg
        (let ((file (read-file-name "Find passage in local source: " nil nil t))
              (enable-local-variables nil) (enable-local-eval nil))
          (unless (and (not (file-remote-p file)) (file-regular-p file))
            (user-error "Choose a regular local file"))
          (find-file-noselect file))
      (read-buffer "Find exact passage in buffer: " nil t))))
  (let ((text magic-studio-related--text))
    (unless (and (stringp text) (not (string-empty-p text)))
      (user-error "This member has no nonempty string value"))
    (let ((marker
           (with-current-buffer source
             (save-excursion
               (goto-char (point-min))
               (let ((case-fold-search nil))
                 (unless (search-forward text nil t)
                   (user-error "No literal occurrence in the accessible buffer"))
                 (let ((start (- (point) (length text))))
                   (goto-char (1+ start))
                   (when (search-forward text nil t) (user-error "Multiple exact occurrences"))
                   (copy-marker start)))))))
      (xref-push-marker-stack)
      (pop-to-buffer-same-window source)
      (goto-char marker)
      (push-mark (+ (point) (length text)) t t)
      (message "Exact Text match only. M-, returns to the recorded evidence"))))

(defvar-keymap magic-studio-related-mode-map
  :parent special-mode-map
  "s" #'magic-studio-related-locate
  "TAB" #'forward-button "<backtab>" #'backward-button "RET" #'push-button)

(define-derived-mode magic-studio-related-mode special-mode "Magic Evidence"
  "Study possible references in one collection of retained calls."
  (setq-local header-line-format
              "  TAB match    RET judgment    s live buffer    C-u s local file    q back")
  (buffer-disable-undo)
  (visual-line-mode 1))

;;;###autoload
(defun magic-studio-related (&optional key)
  "Follow KEY from a judgment to evidence and other calls, without a provider."
  (interactive)
  (magic-studio-decisions--require)
  (magic-studio-decisions--time "inspect related evidence"
    (let* ((id (or key (and (equal (gethash "type" (magic-studio-decisions--answer)) "choice")
                             (or (get-text-property (point) 'magic-decision-label)
                                 (gethash "choice" (magic-studio-decisions--answer))))
                   magic-studio-decisions--id))
           (collection magic-studio-decisions--collection)
           (evidence magic-studio-decisions--evidence)
           (entry (magic-studio-related--entry evidence id))
           (result (magic-studio-related--rows collection evidence id))
           (buffer (generate-new-buffer "*Magic related judgments*")))
      (pop-to-buffer-same-window buffer)
      (magic-studio-related-mode)
      (setq magic-studio-related--text (nth 2 entry))
      (let ((inhibit-read-only t))
        (insert (propertize (format "Evidence   %s\n" id) 'face 'bold)
                (format "%d calls with identical evidence Text · %d unreadable answers\n"
                        (car result) (cadr result))
                "Equal keys are possible associations. Check each question and its meaning.\n\n")
        (dolist (row (nth 2 result))
          (let ((record (car row)) (qid (cadr row)) (label (nth 2 row)))
            (insert-text-button
             (format "%s   %s   %s" (plist-get record :id) qid (if label "choice label" "question ID"))
             'follow-link t 'action
             (lambda (_)
               (magic-studio-decisions-open record collection)
               (setq magic-studio-decisions--id qid)
               (magic-studio-decisions--render label)))
            (insert "\n" (propertize (nth 4 row) 'face 'bold) "\n"
                    (or (nth 3 row) "No instructions retained") "\n\n")))
        (insert (propertize (format "Evidence member   [%d, %d) in original Text\n"
                                     (car entry) (cadr entry)) 'face 'bold)
                (or (nth 2 entry) (substring evidence (car entry) (cadr entry))) "\n")
        (goto-char 1))
      buffer)))

(provide 'magic-studio-related)
;;; magic-studio-related.el ends here
