;;; magic-print.el --- Compact readings of native Magic values -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Display projections never replace the native value. Optional local
;; functions may supply an additional projection. No response is evaluated.
;;; Code:
(require 'cl-print)
(require 'magic-library)
(require 'magic-studio-present)

(defvar magic-print-functions nil
  "Functions taking a value and returning display Text or nil to defer.
Install only trusted local Lisp. No result or prompt supplies these functions.")

(defun magic-print--button (label action)
  (insert-text-button label 'follow-link t 'face 'font-lock-function-name-face
                      'action (lambda (_) (funcall action))))

(defun magic-print--object (object)
  (with-temp-buffer
    (magic-print--button
     (format "%-12s %s   ·   %d chars" (magic-object-kind object) (magic-object-label object)
             (length (magic-object-text object)))
     (lambda () (magic-object-visit object)))
    (buffer-string)))

(defun magic-print--visit-row (row)
  (let ((object (plist-get row :object)))
    (cond
     ((magic-object-p object) (magic-object-visit object))
     ((buffer-live-p object)
      (unless (equal (plist-get row :text)
                     (with-current-buffer object (buffer-substring-no-properties (point-min) (point-max))))
        (user-error "The buffer or its projection has changed"))
      (pop-to-buffer object))
     ((stringp (plist-get row :text))
      (magic-studio-value-open (or (plist-get row :label) (plist-get row :id)) (plist-get row :text)))
     (t (magic-studio-value-open (or (plist-get row :id) "Object")
                                 (if (hash-table-p object) (json-serialize object)
                                   (let ((print-circle t)) (prin1-to-string object))))))))

(defun magic-print--rows (rows &optional title)
  (let ((relations (plist-member (car rows) :links)))
    (with-temp-buffer
      (insert (propertize (or title (if relations "Relationships" "Objects")) 'face 'bold)
              (format "    %d    ·    RET opens a row\n" (length rows)))
      (when relations
        (insert (propertize "  Mass     Max link    Sum   Nominated by    Object\n" 'face 'shadow)))
      (dolist (item (seq-take rows 12))
        (let* ((row item)
               (obj (plist-get row :object))
               (id (plist-get row :id))
               (label (or (plist-get row :label) (magic-studio-history--get obj "section")
                          (magic-studio-history--get obj "label") "")))
          (magic-print--button
           (concat
            (if relations
                (format "%8s  %8s  %5.2f   %-14s  "
                        (magic-studio-present--number (plist-get row :mass))
                        (magic-studio-present--number (plist-get row :max))
                        (plist-get row :sum)
                        (string-join (plist-get row :nominations) ","))
              (if-let ((p (plist-get row :probability))) (format "%8s   " (magic-studio-present--number p)) "  "))
            (format "%-6s %s" id (magic-studio-present--plain-label (magic-studio-present--short label 50))))
           (lambda () (magic-print--visit-row row)))
          (insert "\n")))
      (when (> (length rows) 12)
        (insert (propertize (format "  … %d more in the original value" (- (length rows) 12))
                            'face 'shadow)))
      (string-trim-right (buffer-string)))))

(defun magic-print--decision (value calls)
  "Use the same judgments as History, retaining a direct jump to the question."
  (let* ((id (magic-decision-call-id value))
         (record (and id (cl-find id calls :test #'equal :key (lambda (r) (plist-get r :id)))))
         (wire (magic-decision-wire value)))
    (if (and record (equal (magic-decision-text value) (plist-get record :text)))
        (let* ((collection (vconcat calls))
               (result (magic-studio-present--result record collection))
               (rows (plist-get result :rows)))
          (when rows
            (with-temp-buffer
              (insert (propertize (or (plist-get result :title) "Decision") 'face 'bold)
                      (format "   ·   %d rows\n" (length rows))
                      (or (plist-get result :subtitle) "") "\n")
              (dolist (item (seq-take rows 8))
                (let* ((row item) (key (plist-get row :key))
                       (label (or (plist-get row :name) key))
                       (verdict (or (plist-get row :verdict) ""))
                       (score (plist-get row :score)))
                  (magic-print--button
                   (format "%8s   %-10s  %s"
                           (if (equal (plist-get row :kind) "score") (format "%s" score)
                             (magic-studio-present--number score))
                           verdict
                           (magic-studio-present--short
                            (if (equal label key) key (format "%s   %s" key label)) 58))
                   (lambda ()
                     (magic-studio-decisions-open record collection)
                     (setq magic-studio-decisions--id (plist-get row :id))
                     (magic-studio-decisions--render (plist-get row :choice))))
                  (insert "\n")))
              (insert (propertize "RET on a row opens the question    C-c h all observations" 'face 'shadow))
              (buffer-string))))
      (format "Decision   %d questions   ·   %d characters of question Text"
              (hash-table-count (magic-decision-answers value)) (length wire)))))

(defun magic-print--summary (value)
  "Display a compact result without replacing the underlying Lisp value."
  (cond
   ((stringp value) (substring-no-properties value))
   ((and (consp value) (plist-get value :status))
    (let ((status (plist-get value :status))
          (selected (plist-get value :selected))
          (edit (plist-get value :edit))
          (sources (plist-get value :references)))
      (concat
       (pcase status
         (:invalid (format "Invalid response · %s · C-c h for the original" (plist-get value :problem)))
         (:abstained "Abstained")
         (:no-match "No source passed the cutoff")
         (_ (or (plist-get value :answer)
                (and selected (format "Selected %s    %s" (plist-get selected :id)
                                      (plist-get selected :label)))
                "Independent judgments")))
       (when edit (format "\nProposed replacement · no source changed\n− %s\n+ %s"
                          (plist-get edit :old) (plist-get edit :new)))
       (when sources
         (mapconcat (lambda (r) (format "\n  %s  [%s, %s)   %s" (plist-get r :id)
                                          (plist-get r :start) (plist-get r :end)
                                          (plist-get r :quote))) sources ""))
       (when (eq (plist-get value :kind) 'assess)
         (let ((rows (magic-rank value)))
           (concat (mapconcat (lambda (row)
                                (format "\n  %.5f   %s  %s" (plist-get row :probability)
                                        (plist-get row :id) (plist-get row :label)))
                              (seq-take rows 12) "")
                   (when (> (length rows) 12) "\n  … all rows available in *result*")))))))
   (t (let ((print-circle t) (print-length 10) (print-level 4)) (prin1-to-string value)))))

(defun magic-print--evidence (value)
  "Present the claim and both native objects, before any provider metadata."
  (let ((links (plist-get value :links)))
    (with-temp-buffer
      (when-let* ((answer (plist-get value :answer)))
        (insert (magic-studio-present--short answer 410) "\n\n"))
      (insert (propertize (or (plist-get value :summary) "Evidence") 'face 'bold))
      (when (eq (plist-get value :status) :partial)
        (insert (propertize "    Partial · some anchors failed verification" 'face 'warning)))
      (insert "\n")
      (dolist (link (seq-take links 8))
        (let* ((a (plist-get link :subject)) (b (plist-get link :candidate))
               (anchor (plist-get a :anchor))
               (text (or (plist-get anchor :finding) (plist-get a :label))))
          (magic-print--button (magic-studio-present--short text 66)
                               (lambda () (magic-print--visit-row (or (plist-get anchor :source) a))))
          (insert "  →  ")
          (magic-print--button (magic-studio-present--short (plist-get b :label) 42)
                               (lambda () (magic-print--visit-row b)))
          (insert "\n   "
                  (mapconcat (lambda (item) (format "%s %.1f%%" (plist-get item :test)
                                                   (* 100 (plist-get item :probability))))
                             (plist-get link :tests) "   ") "\n")))
      (when (> (length links) 8)
        (insert (format "%d more pairs in the returned :links\n" (- (length links) 8))))
      (buffer-string))))

(defun magic-print-value (value &optional calls)
  "Return compact, interactive Text for VALUE with optional associated CALLS."
  (or (run-hook-with-args-until-success 'magic-print-functions value)
      (when (magic-decision-p value) (magic-print--decision value calls))
      (when (and (consp value) (keywordp (car value)) (consp (plist-get value :links))
                 (plist-get (car (plist-get value :links)) :tests))
        (magic-print--evidence value))
      (cond
       ((and (consp value) (keywordp (car value)) (stringp (plist-get value :summary)))
        (magic-studio-present--short (plist-get value :summary) 640))
       ((and (consp value) (keywordp (car value)) (stringp (plist-get value :answer)))
        (let ((text (plist-get value :answer)))
          (concat (if (> (length text) 1200) (concat (substring text 0 1200) "…") text)
                  (when (and (consp (plist-get value :sources))
                             (cl-every (lambda (r) (and (listp r) (plist-get r :id) (plist-member r :object)))
                                       (plist-get value :sources)))
                    (concat "\n" (magic-print--rows (plist-get value :sources) "Sources"))))))
       ((and (consp value) (keywordp (car value)) (memq (plist-get value :status) '(:invalid :failed :abstained :no-match)))
        (format "%s · %s" (plist-get value :status)
                (or (plist-get value :problem) "No action taken")))
       ((and (consp value) (eq (car value) :kind) (eq (plist-get value :kind) 'classify))
        (mapconcat (lambda (row) (format "%s   %s" (plist-get row :winner) (plist-get row :label)))
                   (seq-take (plist-get value :rows) 12) "\n"))
       ((magic-object-p value) (magic-print--object value))
       ((magic-studio-prepared-p value)
        (with-temp-buffer
          (magic-print--button
           (format "Prepared   %s   ·   tier %s    RET inspect"
                   (magic-studio-prepared-name value) (magic-studio-prepared-tier value))
           (lambda () (magic-studio-inspect-prepared value)))
          (buffer-string)))
       ((and (consp value) (proper-list-p value) (cl-every #'magic-object-p value))
        (concat (mapconcat #'magic-print--object (seq-take value 12) "\n")
                (when (> (length value) 12)
                  (format "\n… %d more in the original value" (- (length value) 12)))))
       ((and (consp value) (listp (car value)) (proper-list-p value)
             (cl-every (lambda (row) (and (consp row) (eq (car row) :id)
                                         (plist-member row :object))) value))
        (magic-print--rows value))
       ((and (consp value) (keywordp (car value)) (plist-get value :status)
             (plist-get value :decision))
        (let ((summary (magic-print--summary value)))
          (cond
           ((and (eq (plist-get value :kind) 'assess) (null (plist-member value :sources)))
            (magic-print--rows (magic-rank value) "Independent assessments"))
           ((plist-get value :selected)
            (concat summary "\n" (magic-print--rows (list (plist-get value :selected)) "Selection")))
           ((plist-get value :sources) (concat summary "\n" (magic-print--rows (plist-get value :sources) "Sources")))
           (t summary))))
       ((hash-table-p value)
        (format "Map   %d entries   ·   %s"
                (hash-table-count value)
                (magic-studio-present--short
                 (mapconcat (lambda (k) (if (stringp k) k (format "%s" (type-of k))))
                            (seq-take (hash-table-keys value) 8) "  ·  ") 80)))
       ((and (stringp value) (> (length value) 1200))
        (with-temp-buffer
          (magic-print--button (format "Text   %d characters    RET inspect" (length value))
                               (lambda () (magic-studio-value-open "Text" value)))
          (insert "\n" (magic-studio-present--short value 210))
          (buffer-string)))
       (t (let ((print-level 5) (print-length 10) (cl-print-string-length 160) (print-circle t))
            (with-temp-buffer (cl-prin1 value (current-buffer)) (buffer-string)))))))

(provide 'magic-print)
;;; magic-print.el ends here
