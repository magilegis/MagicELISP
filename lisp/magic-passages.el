;;; magic-passages.el --- Name exact sources, decide, ask or insert -*- lexical-binding:t -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Keep source coordinates and executable closures on the host. A caller
;; can change thresholds, choose a passage by hand or ask for synthesis
;; without repeating the original selection.
;;; Code:
(require 'magic-macros)
(require 'magic-values)
(declare-function bk-ref-document "bk-ref" (begin end))

(defvar-local magic-passage-last nil "Most recent selection in this destination.")
(defvar magic-passage-review t "Show a plan before a live interactive insertion.")
(defvar-local magic-passage--origins nil)

(defun magic-passage-region ()
  "Capture a region, requiring a canonical source reference in a BK document."
  (let ((obj (magic-objects-region)))
    (when (derived-mode-p 'bk-conversation-document-mode)
      (unless (or (fboundp 'bk-ref-document) (require 'bk-ref nil t))
        (user-error "Load the BK document reference implementation"))
      (let ((ref (bk-ref-document (magic-object-start obj) (magic-object-end obj))))
        (unless (and (hash-table-p ref) (equal (gethash "coordinate" ref) "canonical-source-v1")
                     (stringp (gethash "edition" ref)) (gethash "messageId" ref)
                     (integerp (gethash "begin" ref)) (integerp (gethash "end" ref))
                     (= (length (magic-object-text obj)) (- (gethash "end" ref) (gethash "begin" ref)))
                     (equal (gethash "excerptSha256" ref) (secure-hash 'sha256 (magic-object-text obj))))
          (user-error "Select source-exact text within a single BK message"))
        (push ref (magic-object-origin obj))))
    obj))

(defun magic-passages--session ()
  (let ((s (magic-repl--available)))
    (unless (or (buffer-live-p (magic-repl--session-prompt s)) (buffer-live-p (magic-repl--session-lisp s)))
      (save-window-excursion (magic-repl--prompt s)))
    s))

;;;###autoload
(defun magic-pin-passage (name)
  "Append the active region to a named collection in this REPL pair."
  (interactive (list (read-string "Collection: " "passages" 'no-history)))
  (let* ((obj (magic-passage-region))
         (magic-repl--evaluating (magic-passages--session))
         (table (magic-values--table)) (item (gethash name table)))
    (if (not item) (magic-keep name (list obj) "Pinned passages")
      (unless (and (equal (magic-values--item-origin item) "Pinned passages")
                   (not (magic-values--item-thunk item)))
        (user-error "That name belongs to another workspace value"))
      (setf (magic-values--item-value item) (append (magic-values--item-value item) (list obj))))
    (message "%s · %d pinned" name (length (magic-values--stored name)))
    obj))

(cl-defun magic-resolve-selection (assessment next &key (minimum .25) (strong .85) always-ask)
  "Run NEXT on a unique strong original, ask for a selection, or abstain.
An unresolved choice returns a Semantic Occur buffer with a continuation.
With no plausible candidate, browse only. No implicit default action."
  (magic-library--policy minimum nil)
  (magic-library--policy strong nil)
  (when (< strong minimum) (user-error "Strong threshold below inclusion threshold"))
  (let ((plausible (magic-filter assessment :minimum minimum)))
    (cond
     ((null plausible) (list :status :abstained :assessment assessment))
     ((and (not always-ask) (null (cdr plausible)) (magic-filter assessment :minimum strong))
      (list :status :ok :assessment assessment :value (funcall next plausible)))
     (t (list :status :pending :assessment assessment
              :view (magic-request-selection assessment next minimum))))))

(defun magic-passage-visit ()
  "Follow an exact quotation back to its original live passage."
  (interactive)
  (let ((o (seq-some (lambda (ov) (overlay-get ov 'magic-original)) (overlays-at (point)))))
    (unless o (user-error "No original passage here"))
    (condition-case nil (magic-object-visit o)
      (user-error (magic-studio-value-open "Captured passage · source changed or closed"
                                           (magic-object-text o))))))

(defun magic-passages--link (objects result)
  (let* ((out (car (plist-get result :objects))) (at (magic-object-start out)))
    (with-current-buffer (magic-object-buffer out)
      (dolist (obj objects)
        (let* ((end (+ at (length (magic-object-text obj)))) (ov (make-overlay at end nil t nil))
               (map (make-sparse-keymap)))
          (define-key map (kbd "C-c C-j") #'magic-passage-visit)
          (overlay-put ov 'keymap map)
          (overlay-put ov 'magic-original obj)
          (overlay-put ov 'mouse-face 'highlight)
          (overlay-put ov 'help-echo "C-c C-j  Original or captured passage")
          (overlay-put ov 'modification-hooks (list (lambda (o &rest _) (delete-overlay o))))
          (push ov magic-passage--origins)
          (setq at (+ end 2)))))))

(cl-defun magic-place-passages (target objects &key focus review)
  "Insert exact captured passages, or synthesize once when FOCUS is supplied.
With REVIEW return an effect plan, leaving its application to the caller."
  (unless objects (user-error "Select a passage"))
  (magic-object-check target)
  (mapc #'magic-object-check objects)
  (let* ((text (mapconcat #'magic-object-text objects "\n\n"))
         (new (if focus (magic-library-call 'magic-summarize
                           (list (cons "focus" focus) (cons "text" text))) text)))
    (when (string-blank-p new) (user-error "Empty insertion"))
    (mapc #'magic-object-check objects)
    (let ((plan (append (magic-edit-plan (list target) (lambda (_) new))
                        (list :sources objects :after-commit
                              (unless focus (apply-partially #'magic-passages--link objects))))))
      (if review plan (magic-apply-edits plan)))))

(cl-defun magic-fill-from-passages (criterion objects &key focus (minimum .25) (strong .85)
                                              always-ask review preview)
  "Test all but the last item. Use the last as an explicit destination."
  (unless (>= (length objects) 2) (user-error "Select at least one source and a destination span"))
  (mapc #'magic-object-check objects)
  (let* ((target (car (last objects)))
         (assessment (magic-matches criterion (butlast objects) :describe (lambda (_) "Passage") :preview preview)))
    (if preview assessment
      (with-current-buffer (magic-object-buffer target) (setq magic-passage-last assessment))
      (let ((session magic-repl--evaluating))
        (magic-resolve-selection
         assessment
         (lambda (selected)
           (let* ((produce (lambda () (magic-place-passages target selected :focus focus :review review)))
                  (out (if (and session (not (eq session magic-repl--evaluating)))
                           (magic-repl--run session produce)
                         (funcall produce))))
             (if review (magic-macro-show-plan out) out)))
         :strong strong :minimum minimum :always-ask always-ask)))))

(cl-defun magic-synthesize-passages (criterion objects &key preview always-ask review)
  "Use CRITERION for both selection and the optional subsequent brief."
  (magic-fill-from-passages criterion objects :focus criterion :always-ask always-ask
                            :preview preview :review review))

;;;###autoload
(defun magic-fill-from-pins (name criterion &optional focus)
  "Fill the region from NAME. With a prefix, request a synthesis too."
  (interactive (list (read-string "Collection: " "passages" 'no-history)
                     (read-string "Select passages matching: " nil 'no-history)
                     (and current-prefix-arg (read-string "Synthesis objective: " nil 'no-history))))
  (let* ((target (magic-objects-region)) (s (magic-passages--session))
         (collection (let ((magic-repl--evaluating s)) (magic-values--stored name)))
         (all (append collection (list target)))
         (result (magic-repl--run s
                   (lambda () (magic-fill-from-passages criterion all :focus focus
                                                       :review magic-passage-review)))))
    (when (eq (plist-get result :status) :abstained)
      (magic-occur-results (plist-get result :assessment))
      (message "No match reached the cutoff. The destination is unchanged"))
    result))

(magic-library-register
 'passages nil
 '((magic-fill-from-passages "Select exact passages, ask on ambiguity, then replace the last span."
                             "criterion objects &key focus minimum strong always-ask review preview"
                             ("decision_questions" "decision_evidence") "criterion" action)
   (magic-synthesize-passages "Select, optionally ask the programmer and synthesize into the last span."
                              "criterion objects &key always-ask review preview"
                              ("decision_questions" "decision_evidence" "summarize" "summarize_system")
                              "criterion" acting-molecule)))

(provide 'magic-passages)
;;; magic-passages.el ends here
