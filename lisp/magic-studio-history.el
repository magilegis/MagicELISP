;;; magic-studio-history.el --- Inspect retained Magic calls without inference -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

;; M-x magic-studio-history-open reads data only.  It never loads an Atom,
;; follows a filename inside an artifact or dispatches the retained request.

(require 'cl-lib)
(require 'magic-studio-keys)
(require 'json)
(require 'subr-x)

(defvar magic-studio-history-events nil
  "Collect [stage wall-s Emacs-CPU-s success] newest first.
Outer stages include substeps.  These measure local inspection only.")

(defmacro magic-studio-history--time (stage &rest body)
  (declare (indent 1))
  (let ((wall (gensym)) (cpu (gensym)) (ok (gensym)))
    `(let ((,wall (current-time)) (,cpu (current-cpu-time)) ,ok)
       (unwind-protect (prog1 (progn ,@body) (setq ,ok t))
         (push (vector ,stage (float-time (time-since ,wall))
                       (float-time (time-subtract (current-cpu-time) ,cpu))
                       (or ,ok :false))
               magic-studio-history-events)))))

(defun magic-studio-history--get (value &rest keys)
  (dolist (key keys)
    (setq value (and (hash-table-p value) (gethash key value))))
  (unless (eq value :null) value))

(defun magic-studio-history--string (&rest candidates)
  (cl-find-if #'stringp candidates))

(defun magic-studio-history--hash (&rest candidates)
  (cl-find-if #'hash-table-p candidates))

(defun magic-studio-history--parts (array key)
  (when (vectorp array)
    (cl-loop for obj across array
             for role = (magic-studio-history--get obj "role")
             for text = (magic-studio-history--get obj key)
             when (and (stringp role) (stringp text))
             collect (list :role role :text text))))

(defun magic-studio-history--call-p (object)
  (let ((schema (magic-studio-history--get object "schema")))
    (or (equal schema "magic.call/1")
        ;; Native MagicELISP 0.3.2 terminal lines have no schema.
        (and (null schema) (hash-table-p object)
             (stringp (gethash "id" object)) (stringp (gethash "atom" object))
             (stringp (gethash "outcome" object))
             (memq (gethash "ok" object) '(t :false))))))

(defun magic-studio-history--record (raw file line)
  "Normalize one RAW object from FILE at LINE without inferring missing data."
  (let* ((get #'magic-studio-history--get)
         (call (cl-find-if #'magic-studio-history--call-p
                           (list raw (funcall get raw "record") (funcall get raw "trace"))))
         (bundle (funcall get raw "bundle"))
         (result (funcall get raw "result"))
         (rc (magic-studio-history--hash
              (funcall get call "receipt") (funcall get result "receipt")
              (funcall get raw "receipt")
              (and (equal (funcall get raw "schema") "llmkit.receipt/4") raw)))
         (selected (funcall get rc "selected"))
         (material (funcall get rc "materialization"))
         (identity (magic-studio-history--hash
                    (funcall get rc "provider_identity") (funcall get raw "identity")))
         (payload (funcall get raw "payload"))
         (ok (or (funcall get call "ok") (funcall get result "ok") (funcall get rc "ok")))
         (values (funcall get bundle "values"))
         (named (make-hash-table :test 'equal))
         (variant (magic-studio-history--string
                   (funcall get selected "variant") (funcall get material "variant")))
         (variants (funcall get bundle "variants"))
         (choice (and variant (vectorp variants)
                      (cl-find variant variants :key (lambda (v) (funcall get v "name"))
                               :test #'equal)))
         (ids (delete-dups (delq nil (list (funcall get call "id")
                                            (funcall get bundle "call_id")
                                            (funcall get rc "call_id")))))
         (atoms (delete-dups (delq nil (list (funcall get call "atom")
                                              (funcall get bundle "atom")
                                              (funcall get rc "atom"))))))
    (unless (and (or call (equal (funcall get rc "schema") "llmkit.receipt/4")
                     (and (equal (funcall get bundle "schema") "magic.dispatch/1")
                          (hash-table-p result)))
                 (stringp (car ids)) (stringp (car atoms)))
      (user-error "Expected a retained Magic call at %s line %d" file line))
    (when (or (cdr ids) (cdr atoms))
      (user-error "Conflicting Magic call identities at %s line %d" file line))
    (when (hash-table-p values)
      (maphash (lambda (key value) (when (stringp value) (puthash key value named))) values))
    (list
     :id (car ids) :atom (car atoms) :file file :line line :raw raw
     :call call :bundle bundle :receipt rc :identity identity
     :tier (magic-studio-history--string (funcall get call "tier")
                                         (funcall get bundle "tier")
                                         (funcall get rc "tier_requested"))
     :arm (magic-studio-history--string (funcall get call "arm") (funcall get bundle "arm"))
     :selected-tier (magic-studio-history--string (funcall get selected "tier"))
     :selected-arm (magic-studio-history--string (funcall get selected "arm"))
     :variant-arm (magic-studio-history--string (funcall get choice "arm"))
     :variant variant :binding (magic-studio-history--string (funcall get selected "binding_id"))
     :provider (magic-studio-history--string (funcall get selected "provider_id")
                                             (funcall get identity "provider_id"))
     :model (magic-studio-history--string (funcall get selected "model_id")
                                          (funcall get identity "model_id"))
     :resolved-model (magic-studio-history--string (funcall get identity "resolved_model_id"))
     :generation (magic-studio-history--hash
                  (funcall get material "generation") (funcall get rc "generation")
                  (funcall get payload "generation") (funcall get rc "application_generation")
                  (funcall get bundle "generation") (funcall get call "generation"))
     :values named :components (magic-studio-history--parts (funcall get bundle "components") "text")
     :messages (magic-studio-history--parts (funcall get material "messages") "content")
     :text (magic-studio-history--string (funcall get result "text") (funcall get raw "text")
                                         (funcall get call "text") (funcall get raw "answer"))
     :status (or (magic-studio-history--string (funcall get call "outcome")
                                               (funcall get result "outcome"))
                 (pcase ok ('t "ok") (:false "error") (_ "unknown")))
     :error (or (funcall get call "error") (funcall get result "error") (funcall get rc "error"))
     :usage (magic-studio-history--hash (funcall get call "usage") (funcall get rc "usage")
                                        (funcall get raw "usage") (funcall get rc "result" "usage"))
     :phase (funcall get call "phase")
     :budget-charged (funcall get call "budget_charged")
     :provider-entered (funcall get call "provider_entered")
     :prepare-ms (funcall get call "prepare_ms")
     :review-ms (funcall get call "review_ms")
     :provider-ms (funcall get call "provider_ms")
     :emacs-cpu-ms (funcall get call "emacs_cpu_ms")
     :duration-ms (cl-find-if #'numberp (list (funcall get call "duration_ms")
                                               (funcall get rc "duration_ms")))
     :events (funcall get raw "events") :unix-s (funcall get raw "unix_s"))))

(defun magic-studio-history--unpack (data file line)
  (let ((traces (magic-studio-history--get data "trace")))
    (cond
     ((vectorp data)
      (cl-loop for item across data append (magic-studio-history--unpack item file line)))
     ((vectorp traces)
      ;; Never attribute a shared answer to one member of a multi-call trace.
      (if (= (length traces) 1)
          (let ((single (copy-hash-table data)))
            (puthash "trace" (aref traces 0) single)
            (list (plist-put (magic-studio-history--record single file line) :raw data)))
        (cl-loop for call across traces collect (magic-studio-history--record call file line))))
     (t (list (magic-studio-history--record data file line))))))

(defun magic-studio-history--file (path)
  (unless (file-regular-p path) (user-error "Expected a regular file"))
  (with-temp-buffer
    (magic-studio-history--time "read UTF-8"
      (insert-file-contents-literally path)
      (decode-coding-region (point-min) (point-max) 'utf-8-unix))
    (goto-char (point-min))
    (let ((last (point)) (line 1) entries)
      (while (progn (skip-chars-forward " \r\n\t") (not (eobp)))
        ;; Count only new lines since the preceding record, once per byte.
        (cl-incf line (count-lines last (line-beginning-position)))
        (setq last (line-beginning-position))
        (let ((obj (magic-studio-history--time "parse JSON"
                      (condition-case nil (json-parse-buffer)
                        (json-parse-error (user-error "Invalid JSON at %s line %d" path line))))))
          (skip-chars-forward " \r\t")
          (unless (eolp) (user-error "Trailing data at %s line %d" path line))
          (dolist (record (magic-studio-history--time "index call"
                            (magic-studio-history--unpack obj path line)))
            (push record entries))))
      (nreverse entries))))

(declare-function magic-studio-example-read "magic-studio-example" (dir))

(defun magic-studio-history-read (path)
  "Return ordered record plists from local PATH (JSON, JSONL or directory).
An explicit directory selects immediate non-symlink .json and .jsonl files.
Files retain input order.  Directory records sort by unix_s if all have
it, otherwise by filename.  Invalid records signal an error.

:id, :atom, :status are strings.  :tier and :arm are requested strings.
:selected-tier, :selected-arm, :binding, :variant, :model, :provider,
:resolved-model and :text are strings when retained.  :generation is
the most specific settings hash available, including request-only policy.
:usage and :receipt are JSON hashes.  :duration-ms is numeric.  Missing
fields are nil.  :values is an equal hash of named Text strings.  Each
:components or :messages entry has :role and :text strings.  :file, :line
and :raw retain origin and parsed JSON (null :null, false :false)."
  (magic-studio-history--time "read history"
    (when (file-remote-p path) (user-error "Choose a local Magic history file"))
    (let* ((file-name-handler-alist nil)
           (file (expand-file-name path))
           (directory (file-directory-p file))
           (records
            (cond
             ((and directory (file-regular-p (expand-file-name "manifest.json" file))
                   (file-regular-p (expand-file-name "template/structure.jsonl" file)))
              (require 'magic-studio-example)
              (list (magic-studio-example-read file)))
             (directory
                (cl-loop for name in (directory-files file t "\\.jsonl?\\'")
                         when (and (not (file-symlink-p name)) (file-regular-p name))
                         append (magic-studio-history--file name)))
             (t (magic-studio-history--file file)))))
      (unless records (user-error "No Magic calls in %s" file))
      (if (and directory (cl-every (lambda (r) (numberp (plist-get r :unix-s))) records))
          (magic-studio-history--time "order calls"
            (cl-stable-sort records #'< :key (lambda (r) (plist-get r :unix-s))))
        records))))

(defvar-local magic-studio-history--all nil)
(defvar-local magic-studio-history--visible nil)
(defvar-local magic-studio-history--index 0)
(defvar-local magic-studio-history--callback nil)
(defvar-local magic-studio-history--filter "")
(defvar-local magic-studio-history--view nil)
(defvar-local magic-studio-history--sections nil)
(defvar-local magic-studio-present--cache nil)
(defvar-local magic-studio-present--expanded nil)
(defvar-local magic-studio-present--all nil)
(defvar-local magic-studio-present--focus nil)
(autoload 'magic-studio-present-render "magic-studio-present")
(autoload 'magic-studio-present-toggle "magic-studio-present" nil t)
(autoload 'magic-studio-present-enter "magic-studio-present" nil t)
(autoload 'magic-studio-present-judgment "magic-studio-present" nil t)
(autoload 'magic-studio-present-policy "magic-studio-present" nil t)
(autoload 'magic-studio-present-value "magic-studio-present" nil t)

(defun magic-studio-history-current ()
  "Return the current history record."
  (aref magic-studio-history--visible magic-studio-history--index))

(defun magic-studio-history--format (value &optional pretty)
  (cond ((null value) "unavailable")
        ((stringp value) value)
        (pretty (let ((json-encoding-pretty-print t) (json-null :null) (json-false :false))
                  (json-encode value)))
        (t (json-serialize value))))

(defun magic-studio-history--heading (label)
  (insert "\n")
  (push (cons label (point)) magic-studio-history--sections)
  (insert (propertize label 'face 'font-lock-function-name-face) "\n"))

(defun magic-studio-history-section (label)
  "Go to a section LABEL without matching any text inside the evidence."
  (interactive
   (progn
     (when (and (derived-mode-p 'magic-studio-history-mode) (null magic-studio-history--view))
       (magic-studio-history-technical))
     (list (completing-read "Section: " (reverse magic-studio-history--sections)
                            nil t nil 'no-history))))
  (when (and (derived-mode-p 'magic-studio-history-mode) (null magic-studio-history--view))
    (magic-studio-history-technical))
  (let ((destination (cdr (assoc label magic-studio-history--sections))))
    (unless destination (user-error "No such history section"))
    (goto-char destination)
    (when-let* ((fold (cdr (assoc label (bound-and-true-p magic-studio-review--folds)))))
      (funcall (overlay-get fold 'isearch-open-invisible) fold))))

(defun magic-studio-history--field (label value)
  (insert (propertize (format "%-20s" label) 'face 'font-lock-keyword-face)
          (magic-studio-history--format value) "\n"))

(defun magic-studio-history--parts-view (label parts)
  (magic-studio-history--heading label)
  (if parts
      (dolist (part parts)
        (insert (propertize (plist-get part :role) 'face 'bold) "\n"
                (plist-get part :text) "\n"))
    (insert "unavailable\n")))

(defun magic-studio-history--overview (record)
  (let* ((rc (plist-get record :receipt))
         (call (plist-get record :call))
         (bundle (plist-get record :bundle))
         (raw (plist-get record :raw))
         (get #'magic-studio-history--get)
         (field #'magic-studio-history--field)
         (selected (funcall get rc "selected"))
         (payload (funcall get raw "payload"))
         (values (plist-get record :values)))
    (funcall field "Call" (plist-get record :id))
    (when (plist-get record :phase)
      (funcall field "Terminal phase" (plist-get record :phase))
      (funcall field "Budget charged" (plist-get record :budget-charged))
      (funcall field "Provider entered" (plist-get record :provider-entered))
      (when (and (eq (plist-get record :provider-entered) t)
                 (not (equal (plist-get record :status) "ok"))
                 (null (funcall get rc "committed")))
        (insert (propertize "Provider entered. Remote commitment unknown.\n" 'face 'warning)))
      (when (eq (plist-get record :provider-entered) :false)
        (insert (propertize "Stopped locally before provider handoff.\n" 'face 'bold))))
    (when (plist-get record :example)
      (funcall field "Component origin" (plist-get record :component-origin))
      (funcall field "Message origin" (plist-get record :message-origin))
      (funcall field "Same user Text" (pcase (plist-get record :provider-match)
                                        ('t "yes") (:false "no") (_ "unknown"))))
    (when (funcall get raw "unix_s") (funcall field "Unix seconds" (funcall get raw "unix_s")))
    (when (and (funcall get raw "id") (not (equal (funcall get raw "id") (plist-get record :id))))
      (funcall field "Archive ID" (funcall get raw "id")))
    (funcall field "Receipt" (funcall get rc "receipt_id"))
    (funcall field "Committed" (funcall get rc "committed"))
    (when (eq t (funcall get rc "outcome_unknown"))
      (insert (propertize "Provider outcome unknown\n" 'face 'warning)))
    (when (plist-get record :error)
      (funcall field "Error" (plist-get record :error)))
    (magic-studio-history--heading "Response Text")
    (insert (magic-studio-history--format (plist-get record :text)) "\n")
    (magic-studio-history--heading "Request")
    (funcall field "Tier" (plist-get record :tier))
    (funcall field "Arm" (or (plist-get record :arm)
                             (and (or (eq (gethash "arm" (or call raw)) :null)
                                      (and (hash-table-p bundle) (eq (gethash "arm" bundle) :null)))
                                  "unarmed")))
    (funcall field "Variants in order"
             (let ((variants (funcall get bundle "variants")))
               (and (vectorp variants)
                    (vconcat (cl-loop for v across variants collect (funcall get v "name"))))))
    (when (funcall get bundle "tiers") (funcall field "Tier configuration" (funcall get bundle "tiers")))
    (funcall field "Authored settings" (or (funcall get bundle "generation")
                                            (funcall get call "generation")))
    (funcall field "Application policy" (funcall get rc "application_generation"))
    (funcall field "Payload endpoint" (funcall get payload "endpoint"))
    (funcall field "Payload settings" (funcall get payload "generation"))
    (magic-studio-history--heading "Receipt selection")
    (funcall field "Tier" (plist-get record :selected-tier))
    (funcall field "Variant" (plist-get record :variant))
    (funcall field "Arm" (plist-get record :selected-arm))
    (when (plist-get record :variant-arm)
      (funcall field "Variant declaration" (plist-get record :variant-arm)))
    (funcall field "Placement" (funcall get selected "placement"))
    (funcall field "Binding" (plist-get record :binding))
    (funcall field "Provider" (plist-get record :provider))
    (funcall field "Model" (plist-get record :model))
    (funcall field "Resolved model" (plist-get record :resolved-model))
    (funcall field "Backend provider" (funcall get (plist-get record :identity) "provider_id"))
    (funcall field "Config revision" (funcall get rc "config_revision"))
    (funcall field "Receipt settings" (or (funcall get rc "materialization" "generation")
                                           (funcall get rc "generation")))
    (magic-studio-history--heading "Accounting")
    (funcall field "Call ms" (funcall get call "duration_ms"))
    (when (plist-get record :phase)
      (dolist (item '(("Preparation ms" . :prepare-ms) ("Review ms" . :review-ms)
                      ("Provider ms" . :provider-ms) ("Emacs CPU ms" . :emacs-cpu-ms)))
        (when (numberp (plist-get record (cdr item)))
          (funcall field (car item) (plist-get record (cdr item)))))
      (when (plist-get record :review-ms)
        (insert "Call time includes local review. Provider time excludes it.\n")))
    (funcall field "Receipt ms" (funcall get rc "duration_ms"))
    (funcall field "Usage" (plist-get record :usage))
    (funcall field "Replay" (funcall get raw "replay"))
    (let ((attempts (funcall get rc "attempts")))
      (magic-studio-history--heading "Attempts")
      (if (vectorp attempts)
          (if (zerop (length attempts)) (insert "None recorded\n")
            (cl-loop for a across attempts do
                     (insert (mapconcat (lambda (k)
                                          (concat k "=" (magic-studio-history--format
                                                         (funcall get a k))))
                                        '("status" "binding_id" "tier" "variant" "duration_ms")
                                        "   ") "\n")))
        (insert "unavailable\n")))
    (let ((events (plist-get record :events)))
      (magic-studio-history--heading "Recorded stages (times may overlap)")
      (if (and (vectorp events) (> (length events) 0))
          (cl-loop for event across events do
                   (insert (magic-studio-history--format event) "\n"))
        (insert "unavailable\n")))
    (insert "Unreported worker CPU, GPU and backend stages are unavailable.\n")
    (magic-studio-history--heading "Named Text values")
    (if (zerop (hash-table-count values))
        (insert (if (hash-table-p (funcall get bundle "values")) "No Text values\n" "unavailable\n"))
      (dolist (key (sort (hash-table-keys values) #'string<))
        (insert (propertize key 'face 'bold) "\n" (gethash key values) "\n")))
    (magic-studio-history--parts-view
     (if (plist-get record :example) "Reconstructed components" "Authored components")
     (plist-get record :components))
    (magic-studio-history--parts-view "Materialized messages" (plist-get record :messages))
    (magic-studio-history--parts-view
     "Payload messages" (magic-studio-history--parts (funcall get payload "messages") "content"))))

(defun magic-studio-history--render ()
  (magic-studio-history--time "render history"
    (let* ((inhibit-read-only t)
           (record (magic-studio-history-current))
           (status (plist-get record :status)))
      (erase-buffer)
      (setq magic-studio-history--sections nil)
      (if (null magic-studio-history--view)
          (magic-studio-present-render record)
        (insert (propertize (format "Magic history   %d/%d   %s   "
                                 (1+ magic-studio-history--index)
                                 (length magic-studio-history--visible)
                                 (plist-get record :atom)) 'face 'bold)
              (propertize status 'face (if (equal status "ok") 'success 'warning)) "\n"
              "n/p step  j jump  f filter  i section  d receipt  r raw  "
              (if magic-studio-history--callback "s source   " "") "q quit\n")
      (when (featurep 'magic-studio)
        (insert "m mark   = compare   D decisions   W worksheet   . describe\n"))
      (unless (string-empty-p magic-studio-history--filter)
        (insert "Filter  " magic-studio-history--filter "   (f RET clears)\n"))
      (insert (propertize (format "%s  line %d\n" (plist-get record :file)
                                  (plist-get record :line)) 'face 'shadow))
      (pcase magic-studio-history--view
        ('raw (magic-studio-history--heading "Retained JSON (reformatted)")
              (insert (magic-studio-history--format (plist-get record :raw) t) "\n"))
        ('receipt (magic-studio-history--heading "Receipt including attempts and admission decisions")
                  (insert (magic-studio-history--format (plist-get record :receipt) t) "\n"))
        (_ (magic-studio-history--overview record)))
        (goto-char (point-min)))
      (set-buffer-modified-p nil))))

(defun magic-studio-history-technical ()
  "Toggle the complete technical report for this call."
  (interactive)
  (setq magic-studio-history--view (unless (eq magic-studio-history--view 'technical) 'technical))
  (magic-studio-history--render))

(defun magic-studio-history-next (&optional count)
  "Step forward COUNT records in the current selection."
  (interactive "p")
  (let ((index (+ magic-studio-history--index (or count 1))))
    (unless (and (>= index 0) (< index (length magic-studio-history--visible)))
      (user-error "End of history in this direction"))
    (setq magic-studio-history--index index
          magic-studio-present--focus nil magic-studio-present--expanded nil
          magic-studio-present--all nil magic-studio-history--view nil)
    (magic-studio-history--render)))

(defun magic-studio-history-previous (&optional count)
  "Step back COUNT records."
  (interactive "p")
  (magic-studio-history-next (- (or count 1))))

(defun magic-studio-history-jump ()
  "Choose a retained call by index, Atom, status or ID."
  (interactive)
  (let* ((choices (cl-loop for r across magic-studio-history--visible for i from 0
                           collect (cons (format "%d   %s   %s   %s" (1+ i) (plist-get r :atom)
                                                 (plist-get r :status) (plist-get r :id)) i)))
         (choice (completing-read "Call: " choices nil t nil 'no-history)))
    (when-let ((i (cdr (assoc choice choices))))
      (magic-studio-history-next (- i magic-studio-history--index)))))

(defun magic-studio-history-filter (query)
  "Match literal QUERY in call metadata.  Empty QUERY restores all calls."
  (interactive (list (read-string "Call metadata (empty clears): " nil 'no-history)))
  (magic-studio-history--time "filter calls"
    (let* ((case-fold-search t)
           (current (magic-studio-history-current))
           (pattern (regexp-quote query))
           (matches
            (if (string-empty-p query) magic-studio-history--all
              (vconcat
               (cl-loop for r across magic-studio-history--all
                        when (cl-some (lambda (k) (string-match-p pattern (or (plist-get r k) "")))
                                      '(:id :atom :status :arm :tier :variant :selected-tier
                                        :binding :model :provider :resolved-model))
                        collect r)))))
      (when (zerop (length matches)) (user-error "No matching calls"))
      (setq magic-studio-present--cache nil magic-studio-present--focus nil
            magic-studio-present--expanded nil magic-studio-present--all nil
            magic-studio-history--view nil
            magic-studio-history--filter query magic-studio-history--visible matches
            magic-studio-history--index (or (cl-position current matches :test #'eq) 0))
      (magic-studio-history--render))))

(defun magic-studio-history-details ()
  "Toggle the complete receipt."
  (interactive)
  (setq magic-studio-history--view (unless (eq magic-studio-history--view 'receipt) 'receipt))
  (magic-studio-history--render))

(defun magic-studio-history-raw ()
  "Toggle a reformatted view of the retained JSON."
  (interactive)
  (setq magic-studio-history--view (unless (eq magic-studio-history--view 'raw) 'raw))
  (magic-studio-history--render))

(defun magic-studio-history-source ()
  "Ask the owning Studio to locate this record's Atom."
  (interactive)
  (unless magic-studio-history--callback (user-error "Open history from a Studio program for source"))
  (funcall magic-studio-history--callback (magic-studio-history-current)))

(autoload 'magic-inputs-history "magic-inputs" nil t)
(defvar-keymap magic-studio-history-mode-map
  "I" #'magic-inputs-history
  "RET" #'magic-studio-present-enter "TAB" #'magic-studio-present-toggle
  "v" #'magic-studio-present-value "c" #'magic-studio-present-policy
  "T" #'magic-studio-history-technical "D" #'magic-studio-present-judgment
  "n" #'magic-studio-history-next "p" #'magic-studio-history-previous
  "j" #'magic-studio-history-jump "f" #'magic-studio-history-filter
  "d" #'magic-studio-history-details "r" #'magic-studio-history-raw
  "i" #'magic-studio-history-section "s" #'magic-studio-history-source)

(define-derived-mode magic-studio-history-mode special-mode "Magic History"
  "Step through retained Magic calls without executing any of them."
  (setq-local truncate-lines nil
              header-line-format '(:eval (concat "  History    "
                              (magic-studio-hints
                               '(("next" magic-studio-history-next "J" "n")
                                 ("previous" magic-studio-history-previous "K" "p")
                                 ("value" magic-studio-present-value "o" "v")
                                 ("technical" magic-studio-history-technical "T")
                                 ("receipt" magic-studio-history-details "d")
                                 ("actions" magic-studio-actions "?") ("back" quit-window "q"))))))
  (visual-line-mode 1)
  (setq-local bidi-paragraph-direction 'left-to-right)
  (buffer-disable-undo))

(defun magic-studio-history-show (records &optional index callback)
  "Display RECORDS at zero-based INDEX and return the new history buffer.
Optional CALLBACK receives the current record on an explicit source jump."
  (setq index (or index 0))
  (unless (and (natnump index) (< index (length records)))
    (user-error "No call at that history index"))
  (let ((buffer (generate-new-buffer "*Magic History*")))
    (with-current-buffer buffer
      (magic-studio-history-mode)
      (setq magic-studio-history--all (vconcat records)
            magic-studio-history--visible magic-studio-history--all
            magic-studio-history--index index magic-studio-history--callback callback)
      (set-buffer-modified-p nil))
    (pop-to-buffer-same-window buffer)
    (magic-studio-history--render)
    buffer))

;;;###autoload
(defun magic-studio-history-open (path)
  "Inspect a retained local Magic call file or explicitly selected directory PATH."
  (interactive "fRetained Magic calls: ")
  (magic-studio-history-show (magic-studio-history-read path)))

(provide 'magic-studio-history)
;;; magic-studio-history.el ends here
