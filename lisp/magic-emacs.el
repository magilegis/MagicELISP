;;; magic-emacs.el --- Semantic operations that act inside Emacs -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; The program supplies the actual targets. A single native semantic
;; judgment selects the effect, which runs before the operation returns.
;; No inference or mutation is triggered by loading or browsing this file.
;;; Code:
(require 'magic-collections)
(require 'magic-studio-capture)
(require 'magic-studio-pause)
(require 'org)
(declare-function magic-work-visit "magic-work" (passage))
(declare-function magic-work-reconcile "magic-work" (query objects &rest options))
(declare-function magic-dev-watch "magic-development" (question objects &rest options))
(declare-function magit-section-show "magit-section" (section))
(declare-function magit-section-hide "magit-section" (section))

(defvar magic-emacs-review t
  "When non-nil, interactive Emacs commands review native requests.
The underlying functions can be called from Lisp without a human step.")

(defvar magic-emacs-last nil
  "Most recent successful interactive operation, including its associations.")
(defvar magic-emacs-events (make-ring 128)
  "Recent native operations, elapsed seconds, CPU seconds and completion flag.")

(defun magic-emacs--run (kind fn)
  "Time one operation. Interactive commands also retain native observations."
  (let ((wall (current-time)) (cpu (current-cpu-time)) ok)
    (unwind-protect
        (prog1 (setq magic-emacs-last
                     (magic-studio-capture
                       (if magic-emacs-review (magic-studio-pause nil (funcall fn)) (funcall fn))))
          (setq ok t))
      (ring-insert magic-emacs-events (vector kind (float-time (time-since wall))
                                             (float-time (time-subtract (current-cpu-time) cpu)) ok)))))

(defun magic-emacs--targets (objects kinds &optional same)
  (unless (and (consp objects) (proper-list-p objects))
    (user-error "Select at least one target"))
  (dolist (obj objects)
    (unless (and (magic-object-p obj) (memq (magic-object-kind obj) kinds)
                 (or (not same) (eq (magic-object-buffer obj) (magic-object-buffer (car objects)))))
      (user-error "Expected %s targets%s" kinds (if same " in one buffer" "")))
    (magic-object-check obj))
  objects)

(defun magic-emacs--assignment (criterion objects label action preview &optional text)
  "Run one grouped Atom with a Lisp action for the positive class.
Recheck all identities after inference and before making the first change."
  (magic-distribute
   criterion objects
   (list (cons label (lambda (selected)
                       (mapc #'magic-object-check objects)
                       (funcall action selected))))
   :text text :preview preview))

(defun magic-emacs--finish (result description)
  (let ((count (cl-loop for group in (plist-get result :effects)
                        sum (length (plist-get group :objects)))))
    (plist-put result :summary (format "%s    %d of %d matched" description count
                                       (length (plist-get result :rows))))))

(cl-defun magic-mark-files (instruction objects &key preview contents)
  "Mark matching Dired OBJECTS before returning. Preserve other marks.
By default the model sees basenames only. CONTENTS explicitly reads the
selected local UTF-8 files. PREVIEW constructs the grouped request only."
  (magic-emacs--targets objects '(dired) t)
  (let ((result (magic-emacs--assignment
                 instruction objects
                 (if contents "Mark this file because its contents meet the request."
                   "Mark this file when its basename is a good match for the requested purpose.")
                 #'magic-dired-mark preview
                 (if contents #'magic-object-file-text #'magic-object-label))))
    (if preview result (magic-emacs--finish result "Dired marks"))))

(cl-defun magic-jump (instruction objects &key preview text)
  "Move directly to the chosen original object, or stay put on abstention.
For Dired, send basenames unless a TEXT projection is provided."
  (magic-emacs--targets objects '(region section defun org buffer magit dired))
  (let ((projection (or text (lambda (obj) (if (eq (magic-object-kind obj) 'dired)
                                              (magic-object-label obj) (magic-object-text obj))))))
    (if preview
        (magic-library-prepare 'magic-decision-atom
          (plist-get (magic-library-group 'choose instruction objects :text projection) :context))
      (let* ((result (magic-choose instruction objects :text projection))
             (selected (magic-chosen-object result)))
        (when selected (magic-object-visit selected))
        result))))

(defun magic-show-hunks (objects shown)
  "Expand SHOWN and fold the other captured Magit OBJECTS without inference.
Only materialized hunks in the original view participate."
  (magic-emacs--targets objects '(magit) t)
  (unless (and (cl-every (lambda (h) (memq h objects)) shown)
               (cl-every (lambda (obj) (eq 'hunk (oref (magic-object-value obj) type))) objects))
    (user-error "Select original Magit hunks from one capture"))
  (magic-library--stage "set hunk visibility"
    (with-current-buffer (magic-object-buffer (car objects))
      (save-excursion
        (dolist (obj objects)
          (let ((section (magic-object-value obj)))
            (if (memq obj shown) (magit-section-show section)
              (magit-section-hide section)))))))
  shown)

(cl-defun magic-focus-hunks (instruction objects &key preview)
  "Expand matching Magit hunks and fold other supplied hunks in the buffer.
No hunk is staged or discarded. Only already materialized hunks participate."
  (magic-emacs--targets objects '(magit) t)
  (unless (cl-every (lambda (obj) (eq 'hunk (oref (magic-object-value obj) type))) objects)
    (user-error "Select actual Magit hunks"))
  (let* ((labels '(("show" . "This change bears on the requested goal or behavior.")
                   ("hide" . "This hunk does not bear on it.")))
         (result (magic-classify instruction objects labels :preview preview)))
    (if preview result
      (let ((shown (cdr (assoc "show" (magic-groups result)))))
        (magic-show-hunks objects shown)
        (plist-put result :summary (format "Magit    %d of %d hunks expanded" (length shown) (length objects)))))))

(cl-defun magic-tag-headings (instruction objects &key (tag "review") preview)
  "Apply TAG directly to matching Org headings in one undoable buffer edit.
Use Org subtree or heading section OBJECTS. No save, refile or TODO change."
  (magic-emacs--targets objects '(org section) t)
  (unless (and (stringp tag) (string-match-p "\\`[[:alnum:]_@#%]+\\'" tag))
    (user-error "Use one literal Org tag name"))
  (let ((source (magic-object-buffer (car objects))))
    (with-current-buffer source
      (unless (derived-mode-p 'org-mode) (user-error "Expected Org"))
      (unless preview
        (when (or buffer-read-only (eq t buffer-undo-list)) (user-error "Need an editable Org buffer with undo")))
      (save-excursion
        (dolist (obj objects)
          (goto-char (magic-object-start obj))
          (unless (org-at-heading-p) (user-error "Target no longer begins at a heading")))))
    (let ((result
           (magic-emacs--assignment
            instruction objects "This heading meets the specified tagging criterion."
            (lambda (selected)
              (with-current-buffer source
                (let ((inhibit-read-only nil)
                      (points (sort (delete-dups (mapcar #'magic-object-start selected)) #'>)))
                  (when (or buffer-read-only (eq buffer-undo-list t)) (user-error "Org buffer is not editable with undo"))
                  (undo-boundary)
                  (save-excursion
                    (atomic-change-group
                      (dolist (point points)
                        (goto-char point)
                        (let ((tags (org-get-tags nil t)))
                          (unless (member tag tags) (org-set-tags (append tags (list tag))))))))
                  (undo-boundary)
                  points)))
            preview)))
      (if preview result (magic-emacs--finish result (format "Org tag  :%s:" tag))))))

(defun magic-clear-highlights ()
  "Remove semantic overlays throughout the current buffer."
  (interactive)
  (save-restriction
    (widen)
    (remove-overlays (point-min) (point-max) 'magic-semantic-highlight t)))

(cl-defun magic-highlight (instruction objects &key preview (minimum 0.5))
  "Highlight relevant captured passages now, using one grouped assessment.
Return the original assessment plus :overlays. Only this call's overlays
are returned. Changes to a displayed passage remove its highlight."
  (magic-emacs--targets objects '(defun region section org magit))
  (magic-library--policy minimum nil)
  (if preview
      (magic-library-prepare 'magic-decision-atom
        (plist-get (magic-library-group 'assess instruction objects) :context))
    (let* ((result (magic-assess instruction objects))
           (rows (magic-rank result :minimum minimum))
           overlays done)
      (mapc #'magic-object-check objects)
      (unwind-protect
          (progn
            (dolist (row rows)
              (let* ((object (plist-get row :object))
                     (ov (make-overlay (magic-object-start object) (magic-object-end object)
                                       (magic-object-buffer object) t nil)))
                (push ov overlays)
                (overlay-put ov 'magic-semantic-highlight t)
                (overlay-put ov 'magic-judgment-row row)
                (overlay-put ov 'face 'highlight)
                (overlay-put ov 'evaporate t)
                (overlay-put ov 'help-echo (format "%.2f%% · %s" (* 100 (plist-get row :probability)) instruction))
                (overlay-put ov 'modification-hooks
                             (list (lambda (overlay &rest _) (delete-overlay overlay))))))
            (setq done t)
            (append (list :overlays (nreverse overlays)
                          :summary (format "Highlighted %d of %d passages" (length rows) (length objects)))
                    result))
        (unless done (mapc #'delete-overlay overlays))))))

(cl-defun magic-edit-in-place (instruction objects &key preview)
  "Make one exact, undoable replacement in the supplied Emacs span.
No filesystem write or second invocation. Refuse non-unique or stale edits."
  (unless (= (length objects) 1) (user-error "Select exactly one editable span"))
  (magic-emacs--targets objects '(defun region section org) t)
  (let* ((object (car objects))
         (row (magic-library--row "target" object nil nil))
         (context (list (cons "instruction" instruction) (cons "text" (magic-object-text object)))))
    (if preview (magic-library-prepare 'magic-propose-edit context)
      (let* ((response (magic-library-call 'magic-propose-edit context))
             (checked (magic-library--checked response #'magic-library--edit row))
             (edit (plist-get checked :edit)))
        (when edit
          (magic-object-check object)
          (let* ((proof (append checked (list :selected row)))
                 (changed (magic-object-replace object (magic-revised-text proof (magic-object-text object)))))
            (setq checked (plist-put checked :changed changed))
            (setq checked (plist-put checked :summary (format "Replaced %d characters in %s · unsaved"
                                       (length (plist-get edit :old)) (buffer-name (magic-object-buffer changed)))))))
        checked))))


;;; Native entry points. The caller supplies targets or uses the active selection.

;;;###autoload
(defun magic-dired-mark-matching (instruction &optional contents)
  "Mark matching files. Prefix also reads their contents."
  (interactive (list (read-string "Mark files matching: " nil 'no-history) current-prefix-arg))
  (let ((objects (magic-dired-files)))
    (magic-emacs--run 'mark (lambda () (magic-mark-files instruction objects :contents contents)))))

;;;###autoload
(defun magic-dired-find-file (instruction)
  "Choose among the marked files by basename and move point to the result."
  (interactive (list (read-string "Find among these files: " nil 'no-history)))
  (let ((objects (magic-objects-dired)))
    (magic-emacs--run 'find (lambda () (magic-jump instruction objects)))))

;;;###autoload
(defun magic-org-tag (tag instruction)
  "Apply one local TAG to headings matching INSTRUCTION."
  (interactive (list (read-string "Tag to add: " nil 'no-history)
                     (read-string "Tag headings matching: " nil 'no-history)))
  (unless (derived-mode-p 'org-mode) (user-error "Open Org first"))
  (let ((objects (magic-buffer-sections)))
    (magic-emacs--run 'tag (lambda () (magic-tag-headings instruction objects :tag tag)))))

;;;###autoload
(defun magic-magit-focus (instruction)
  "Show relevant hunks in the Magit diff and fold others."
  (interactive (list (read-string "Focus Magit hunks on: " nil 'no-history)))
  (let ((objects (magic-magit-hunks)))
    (magic-emacs--run 'focus (lambda () (magic-focus-hunks instruction objects)))))

;;;###autoload
(defun magic-rewrite-region (instruction)
  "Perform a checked unsaved edit in the active region."
  (interactive (list (read-string "Change the active region: " nil 'no-history)))
  (let ((target (magic-objects-region)))
    (magic-emacs--run 'rewrite (lambda () (magic-edit-in-place instruction (list target))))))

;;;###autoload
(defun magic-highlight-sections (instruction &optional minimum)
  "Highlight relevant document sections, optionally specifying MINIMUM."
  (interactive (list (read-string "Highlight sections about: " nil 'no-history)
                     (if current-prefix-arg (read-number "Minimum probability: ") 0.5)))
  (let ((targets (magic-buffer-sections)))
    (magic-emacs--run 'highlight
                      (lambda () (magic-highlight instruction targets :minimum (or minimum 0.5))))))

(magic-library-register
 'emacs nil
 '((magic-mark-files "Mark matching Dired entries. Other marks and files are left alone."
                     "instruction objects &key contents preview" nil "instruction" action)
   (magic-jump "Move point to the chosen original object, or abstain."
               "instruction objects &key text preview" ("choose" "abstain") "instruction" action)
   (magic-tag-headings "Add the review tag to matching Org headings in one undo group."
                       "instruction objects &key tag preview" nil "instruction" action)
   (magic-focus-hunks "Expand relevant Magit hunks and fold others. Never stage or discard."
                      "instruction objects &key preview" nil "instruction" action)
   (magic-highlight "Highlight relevant captures in their original buffers."
                    "instruction objects &key minimum preview" ("assess" "supports" "unrelated") "instruction" action)
   (magic-edit-in-place "Replace one exact passage in an editable span. The buffer remains unsaved."
                        "instruction objects &key preview" ("propose_edit_system" "propose_edit") "instruction" action)))



(defun magic-marker-writer (marker)
  "Capture a one-shot destination for Text in an existing editable buffer.
Return a function that inserts the Text there as an undo group and
returns an object spanning the insertion. No save or window change."
  (unless (and (markerp marker) (marker-buffer marker)) (user-error "Choose a live marker"))
  (let* ((where (copy-marker marker))
         (target (marker-buffer where)) (tick (buffer-chars-modified-tick target)))
    (lambda (text)
      (unless (and (stringp text) (not (string-empty-p text)) (eq target (marker-buffer where))
                   (buffer-live-p target) (= tick (buffer-chars-modified-tick target)))
        (user-error "Empty Text or a changed insertion target"))
      (magic-library--stage "insert into destination"
        (with-current-buffer target
          (let ((inhibit-read-only nil) (start (marker-position where)))
            (when (or buffer-read-only (eq buffer-undo-list t)
                      (derived-mode-p 'special-mode 'dired-mode)
                      (not (<= (point-min) start (point-max))))
              (user-error "Expected an accessible editable insertion point with undo"))
            (undo-boundary)
            (prog1
                (save-excursion
                  (atomic-change-group
                    (goto-char where)
                    (insert (substring-no-properties text))
                    (magic-objects--span 'region start (point))))
              (set-marker where nil)
              (undo-boundary))))))))

(defun magic-region-writer (span)
  "Return a function that replaces the original SPAN with supplied Text."
  (magic-object-check span)
  (lambda (text) (magic-object-replace span text)))

(defun magic-writing (operation writer &optional project)
  "Bind OPERATION to a destination and return an ordinary callable.
It takes OPERATION's arguments, runs it once and immediately calls
WRITER on the result, optionally transformed by PROJECT. Return the
writer's result. The host chooses the actual functions and their scope."
  (unless (and (functionp operation) (functionp writer) (or (null project) (functionp project)))
    (user-error "Expected callable functions"))
  (lambda (&rest args)
    (let ((result (apply operation args)))
      (magic-library--stage "write result"
        (funcall writer (if project (funcall project result) result))))))

(cl-defun magic-brief-into (focus objects &key preview)
  "Write a new brief of all but the last item into the last span.
The target stays local. A successful call replaces its exact current
contents in an undo group. Sources and target may be in different buffers."
  (when (< (length objects) 2) (user-error "Supply sources followed by the destination span"))
  (let* ((target (car (last objects)))
         (inputs (butlast objects))
         (sources (magic-emacs--targets inputs '(org region section magit defun buffer)))
         (context (list (cons "focus" focus)
                        (cons "text" (mapconcat #'magic-object-text sources "\n\n")))))
    (magic-emacs--targets (list target) '(region defun section org))
    (if preview (magic-library-prepare 'magic-summarize context)
      (let* ((write (magic-region-writer target))
             (out (funcall (magic-writing
                            #'magic-library-call
                            (lambda (text)
                              (mapc #'magic-object-check sources)
                              (when (string-blank-p text) (user-error "Empty brief"))
                              (funcall write text)))
                           'magic-summarize context)))
        (list :status :ok :changed out :summary
              (format "Brief inserted in %s · unsaved" (buffer-name (magic-object-buffer out))))))))

(defun magic-emacs--note-text (text)
  "Keep a generated note on one line, outside Org control syntax."
  (string-trim (replace-regexp-in-string "[][[:cntrl:]]+" " " text)))

(defun magic-org-write-open (target ledger)
  "Insert unresolved commitments from LEDGER under an existing Org TARGET.
Use exact source-quotation fingerprints to avoid duplicating a captured
passage in this subtree. Return the inserted heading markers. The live
source link on each heading is an Emacs property and disappears on reload."
  (require 'magic-work)
  (magic-emacs--targets (list target) '(org))
  (unless (and (eq (plist-get ledger :status) :ok) (plist-member ledger :open))
    (user-error "Expected a successfully reconciled ledger"))
  (let (entries seen)
    (dolist (item (plist-get ledger :open))
      (let* ((source (plist-get item :direct))
             (quote (plist-get item :quote))
             (key (secure-hash 'sha256 (encode-coding-string quote 'utf-8-unix))))
        (unless source (user-error "A commitment lacks a direct Emacs source"))
        (magic-object-check source)
        (unless (or (member key seen) (string-search (concat ":MAGIC_QUOTE: " key) (magic-object-text target)))
          (push key seen)
          (push (list item key) entries))))
    (magic-library--stage "write open commitments"
      (with-current-buffer (magic-object-buffer target)
        (let ((inhibit-read-only nil) markers)
          (unless (and (derived-mode-p 'org-mode) (not buffer-read-only) (not (eq buffer-undo-list t)))
            (user-error "Expected editable Org with undo"))
          (save-excursion
            (goto-char (magic-object-start target))
            (unless (org-at-heading-p) (user-error "The Org target is no longer a heading"))
            (let ((stars (make-string (1+ (org-outline-level)) ?*)))
              (org-end-of-subtree t t)
              (unless (= (point) (magic-object-end target)) (user-error "Incomplete Org subtree"))
              (undo-boundary)
              (atomic-change-group
                (dolist (entry (nreverse entries))
                  (let* ((item (car entry)) (key (cadr entry)))
                    (unless (bolp) (insert "\n"))
                    (push (copy-marker (point)) markers)
                    (insert stars " TODO ")
                    (insert-text-button (magic-emacs--note-text (plist-get item :note))
                                        'follow-link t 'action (lambda (_) (magic-work-visit item)))
                    (insert "\n:PROPERTIES:\n:MAGIC_QUOTE: " key "\n:END:\n"
                            ": " (magic-emacs--note-text (plist-get item :quote)) "\n"))))
              (undo-boundary)))
          (nreverse markers))))))

(cl-defun magic-update-commitments (instruction objects &key preview)
  "Reconcile source OBJECTS in order, then update the final Org subtree.
The destination is never a source. No correspondence is sent or saved."
  (require 'magic-work)
  (unless (>= (length objects) 2) (user-error "Supply sources followed by a target Org subtree"))
  (let* ((target (car (last objects)))
         (sources (magic-emacs--targets (butlast objects) '(buffer section defun region org)))
         (_ (magic-emacs--targets (list target) '(org)))
         (ledger (magic-work-reconcile instruction sources :preview preview)))
    (if (or preview (not (eq (plist-get ledger :status) :ok)))
        ledger
      (let ((inserted (magic-org-write-open target ledger)))
        (list :status :ok :ledger ledger :inserted inserted
              :summary (format "Inserted %d open commitments into %s · unsaved"
                               (length inserted) (buffer-name (magic-object-buffer target))))))))

(cl-defun magic-review-in-place (question objects &key split (minimum 0.1) preview)
  "Relate live document sections to Magit hunks, then annotate both sides.
Objects before SPLIT are the document. By default Magit hunks start the
second collection. A checked cross-reading produces two linked overlays."
  (require 'magic-development)
  (let ((n (or split (cl-position 'magit objects :key #'magic-object-kind))))
    (unless (and n (< 0 n (length objects))) (user-error "Supply document sections then Magit hunks"))
    (magic-emacs--targets (seq-take objects n) '(region section org defun))
    (magic-emacs--targets (seq-drop objects n) '(magit) t)
    (let ((review (magic-dev-watch question objects :split n :minimum minimum :preview preview)))
      (if (or preview (not (eq (plist-get review :status) :ok))) review
        (let* ((pair (mapcar (lambda (row) (magic-object-check (plist-get row :object)))
                             (plist-get review :focus)))
               (note (plist-get review :answer))
               (overlays nil) done)
          (unless (and (= 2 (length pair)) (stringp note)) (user-error "No checked pair to annotate"))
          (unwind-protect
              (progn
                (dolist (item pair)
                  (let* ((other (if (eq item (car pair)) (cadr pair) (car pair)))
                         (ov (make-overlay (magic-object-start item) (magic-object-end item)
                                           (magic-object-buffer item) t nil))
                         (map (make-sparse-keymap)))
                    (push ov overlays)
                    (overlay-put ov 'magic-semantic-highlight t)
                    (overlay-put ov 'face 'highlight)
                    (overlay-put ov 'help-echo note)
                    (overlay-put ov 'magic-peer other)
                    (define-key map (kbd "C-c C-j")
                      (lambda () (interactive)
                        (magic-object-check item)
                        (magic-object-visit other)))
                    (overlay-put ov 'keymap map)
                    (overlay-put ov 'modification-hooks
                                 (list (lambda (overlay &rest _) (delete-overlay overlay))))))
                (setq done t)
                (append (list :overlays (nreverse overlays)) review))
            (unless done (mapc #'delete-overlay overlays))))))))

(magic-library-register
 'destinations nil
 '((magic-brief-into "Replace the final selected span with a brief of the preceding sources."
                     "focus objects &key preview" ("summarize" "summarize_system") "focus" action)
   (magic-update-commitments "Reconcile earlier sources and insert unresolved items in the final Org subtree."
                             "instruction objects &key preview" ("work_commitments" "work_followups")
                             "instruction" acting-molecule)
   (magic-review-in-place "Connect a document passage to a Magit hunk with reciprocal overlays."
                          "question objects &key split minimum preview" ("dev_passage" "dev_nominate" "dev_doc_drift")
                          "question" acting-molecule)))

(provide 'magic-emacs)
;;; magic-emacs.el ends here
