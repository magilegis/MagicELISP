;;; magic-studio.el --- Native, navigable readings of Magic programs -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later
;; Package-Requires: ((emacs "30.1"))

;;; Commentary:
;; M-x magic-studio in an ordinary source buffer. C-c m a keeps code
;; visible and hides detected prompt expressions. C-c m p expands the
;; authored templates. All display commands work offline.
;;; Code:
(require 'magic-studio-index)
(defvar magic-studio-source-mode)
(require 'magic-studio-text)
(require 'magic-studio-history)
(require 'magic-studio-prepared)
(declare-function magic-studio-compare-text "magic-studio-compare" (old new old-label new-label))
(require 'button)
(require 'xref)
(require 'seq)
(require 'magic-studio-compare)
(declare-function magic-studio-decisions-open "magic-studio-decisions" (record &optional collection))
(require 'easy-mmode)
(declare-function magic-studio-value-open "magic-studio-value" (key text &optional origin))
(defvar magic-studio-capture-records)

(defcustom magic-studio-radius 96
  "Number of literal characters to show beside each Hole in the close view."
  :type 'natnum :group 'magic-studio)
(defface magic-studio-title '((t :inherit font-lock-function-name-face :weight bold))
  "Semantic operation name." :group 'magic-studio)
(defface magic-studio-hole '((t :inherit font-lock-variable-name-face :weight bold :underline t))
  "Named insertion." :group 'magic-studio)
(defface magic-studio-context '((t :inherit font-lock-string-face))
  "Recorded or temporarily supplied value." :group 'magic-studio)

(cl-defstruct (magic-studio--session (:constructor magic-studio--make))
  source index tick root roots browser records
  (cache (make-hash-table :test 'equal))
  (selected (make-hash-table :test 'equal))
  (states (make-hash-table :test 'equal))
  (overrides (make-hash-table :test 'equal))
  (view 'outline) (focus 0) anchor previous)
(defvar-local magic-studio--session nil)
(defvar-local magic-studio--overlays nil)
(defvar-local magic-studio--display nil)
(defvar-local magic-studio--owner nil)
(defvar-local magic-studio--context nil)

(defun magic-studio--session ()
  (or magic-studio--session (user-error "Open a Magic program first")))
(defun magic-studio--ops ()
  (plist-get (magic-studio--session-index (magic-studio--session)) :operations))
(defun magic-studio--op (index)
  (nth index (magic-studio--ops)))
(defun magic-studio--id ()
  (or (get-text-property (point) 'magic-operation)
      (and (> (point) (point-min)) (get-text-property (1- (point)) 'magic-operation))
      (magic-studio--session-focus (magic-studio--session))))
(defun magic-studio--state (key)
  (gethash key (magic-studio--session-states (magic-studio--session))))
(defun magic-studio--flip (key)
  (let ((table (magic-studio--session-states (magic-studio--session))))
    (if (gethash key table) (remhash key table) (puthash key t table))))
(defun magic-studio--record (id)
  (gethash id (magic-studio--session-selected (magic-studio--session))))
(defun magic-studio--override-key (id)
  (list id (cl-position (magic-studio--record id)
                        (magic-studio--session-records (magic-studio--session)) :test #'eq)))
(defun magic-studio--overrides (id)
  (gethash (magic-studio--override-key id)
           (magic-studio--session-overrides (magic-studio--session))))
(defun magic-studio--values (id)
  (let* ((record (magic-studio--record id))
         (values (or (and record (copy-hash-table (plist-get record :values)))
                     (make-hash-table :test 'equal))))
    (dolist (entry (magic-studio--overrides id))
      (puthash (car entry) (cdr entry) values))
    values))

(defun magic-studio--fmt (value)
  (cond ((null value) "—") ((stringp value) value)
        ((hash-table-p value) (json-serialize value))
        (t (format "%S" value))))
(defun magic-studio--brief (text &optional n)
  (truncate-string-to-width (replace-regexp-in-string "[ \t\n\r]+" " " text)
                            (or n 100) nil nil "…"))
(defun magic-studio--small (s)
  (propertize s 'face 'shadow))
(defun magic-studio--size (s)
  (format "%d chars · %d bytes" (length s) (string-bytes (encode-coding-string s 'utf-8-unix))))
(defun magic-studio--action (title fn &optional hint)
  (insert-text-button title 'follow-link t 'action (lambda (_) (funcall fn))
                      'help-echo (or hint title)))
(defun magic-studio--target (line &optional file)
  (when (integerp line)
    (magic-studio--action (format "L%d" line)
      (lambda () (magic-studio--source line file))
      (format "Open %s at line %d" (or file "source") line))))
(defun magic-studio--dir (name)
  (let* ((key (cons 'directory name))
         (cache (magic-studio--session-cache (magic-studio--session)))
         (known (gethash key cache)))
    (cdr (or known (puthash key (cons t (magic-studio--resolve-directory name)) cache)))))

(defun magic-studio--resolve-directory (name)
  (when (and (stringp name) (string-match-p "\\`[A-Za-z0-9_-]+\\'" name))
    (let* ((s (magic-studio--session))
           (roots (cons (magic-studio--session-root s)
                        (append (magic-studio--session-roots s) magic-studio-template-roots))))
      (cl-loop for root in roots
               when (and root (not (file-remote-p root)))
               thereis (let ((dir (expand-file-name (concat "templates/t_" name) root)))
                         (and (file-regular-p (expand-file-name "structure.jsonl" dir)) dir))))))

(defun magic-studio--parts (op)
  "User, system and variant stores, kept in author order."
  (delq nil
        (append (list (and (plist-get op :system) (list "System" (plist-get op :system)))
                      (and (plist-get op :template) (list "User" (plist-get op :template))))
                (cl-loop for v in (plist-get op :variants)
                         when (and (listp v) (plist-get v :template))
                         collect (list (format "Variant %s" (plist-get v :name))
                                       (plist-get v :template) v)))))

(defun magic-studio--reading-parts (op)
  "Include indirect construction sites without extending the Atom signature."
  (append (magic-studio--parts op)
          (cl-loop for entry in (plist-get op :builders)
                   collect (list (format "Upstream · L%d" (plist-get entry :line))
                                 (plist-get entry :name) nil entry))))

(defun magic-studio--part (part)
  (let* ((name (nth 1 part)) (dir (magic-studio--dir name))
         (table (magic-studio--session-cache (magic-studio--session))))
    (cond
     ((null dir) (list :error (format "No local template for %s" name)))
     ((gethash dir table))
     (t (puthash dir
                 (condition-case err
                     (list :dir dir :nodes (magic-studio-text-read dir))
                   (error (list :error (error-message-string err))))
                 table)))))

(defun magic-studio--holes (op)
  (let (names)
    (dolist (part (magic-studio--parts op))
      (dolist (node (plist-get (magic-studio--part part) :nodes))
        (when (eq (plist-get node :kind) 'hole) (push (plist-get node :value) names))))
    (delete-dups (nreverse names))))

(defun magic-studio--summary (op)
  (let ((occurrences 0) (bytes 0) (unresolved 0)
        (names (magic-studio--holes op)))
    (dolist (part (magic-studio--parts op))
      (let ((item (magic-studio--part part)))
        (if (plist-get item :error) (cl-incf unresolved)
          (dolist (node (plist-get item :nodes))
            (if (eq (plist-get node :kind) 'hole)
                (cl-incf occurrences)
              (cl-incf bytes (string-bytes (encode-coding-string (plist-get node :value) 'utf-8-unix))))))))
    (concat (cond
             ((equal (plist-get op :kind) "spell") "delegated assignment")
             ((= unresolved (length (magic-studio--parts op))) "hole count unknown")
             (t (format "%s%d holes · %d occurrences · %d literal bytes%s"
                        (if (> unresolved 0) "partial · " "") (length names) occurrences bytes
                        (if (plist-get op :variants) " across family" ""))))
            (if names (concat "   " (string-join names " · ")) "")
            (if (zerop unresolved) "" (format "   [%d stores unresolved]" unresolved)))))

(defun magic-studio--binding (op key)
  (gethash key (plist-get op :bindings)))
(defun magic-studio--where (id name)
  (let ((op (magic-studio--op id)))
    (or (gethash name (plist-get op :origins)) (plist-get op :line))))

(defun magic-studio--preview (nodes values)
  "Materialize current source against available bindings. Do not infer."
  (let (pieces missing)
    (dolist (node nodes)
      (let* ((v (plist-get node :value))
             (item (if (eq (plist-get node :kind) 'hole) (gethash v values) v)))
        (if (stringp item) (push item pieces) (push v missing))))
    (if missing (cons nil (delete-dups (nreverse missing)))
      (cons (apply #'concat (nreverse pieces)) nil))))

(defun magic-studio--snippet (value left right)
  (let* ((n (length value)) (r magic-studio-radius)
         (a (if left (min r n) 0)) (b (if right (max 0 (- n r)) n)))
    (if (>= a b) value
      (concat (substring value 0 a)
              (magic-studio--small (format " … [%d chars] … " (- b a)))
              (substring value b)))))

(defun magic-studio--inline (op level)
  (let (parts)
    (dolist (part (magic-studio--reading-parts op))
      (let* ((tpl (magic-studio--part part)) (nodes (plist-get tpl :nodes))
             (string (if-let ((err (plist-get tpl :error))) err
                       (cl-loop for (node . tail) on nodes
                                for i from 0
                                concat (if (eq (plist-get node :kind) 'hole)
                                           (propertize (format "⟨%s⟩" (plist-get node :value))
                                                       'face 'magic-studio-hole)
                                         (if (or (eq level 'full) (null (cdr nodes)))
                                             (plist-get node :value)
                                           (magic-studio--snippet
                                            (plist-get node :value)
                                            (and (> i 0) (eq (plist-get (nth (1- i) nodes) :kind) 'hole))
                                            (eq (plist-get (car tail) :kind) 'hole))))))))
        (push (concat (propertize (format "  %s  ·  %s\n" (car part) (cadr part)) 'face 'bold)
                      string "\n") parts)))
    (apply #'concat (nreverse parts))))

(defun magic-studio--mark (start &rest props)
  (when (< start (point)) (add-text-properties start (point) props)))

(defun magic-studio--display-hole (id key &optional expression occurrence)
  (let* ((a (point))
         (override (assoc key (magic-studio--overrides id)))
         (val (gethash key (magic-studio--values id)))
         (toggle (list 'value id key occurrence))
         (show (magic-studio--state toggle)))
    (insert (propertize (format "⟨%s⟩" key) 'face 'magic-studio-hole
                        'mouse-face 'highlight 'help-echo "TAB expands · v inspects · o follows the expression"))
    (when expression (insert "  " (propertize expression 'face 'font-lock-variable-name-face)))
    (when (stringp val)
      (insert (magic-studio--small
               (if show (if override "  [temporary]" "  [recorded]")
                 (format "  [%s · %s]" (if override "temporary" "recorded") (magic-studio--size val)))))
      (when show
        (insert "\n" (propertize val 'face 'magic-studio-context) "\n")))
    (magic-studio--mark a 'magic-hole key 'magic-value-key toggle)))

(defun magic-studio--author-source (dir)
  "Resolve an authored .magic.tpl from a local 0.3 manifest, when supplied."
  (let* ((root (expand-file-name "../.." dir))
         (manifest (expand-file-name "magic-template-manifest.json" root)))
    (when (and (file-regular-p manifest) (not (file-symlink-p manifest)))
      (condition-case nil
          (let* ((data (with-temp-buffer
                         (insert-file-contents manifest)
                         (json-parse-buffer)))
                 (name (substring (file-name-nondirectory (directory-file-name dir)) 2))
                 (item (magic-studio-history--get data "templates" name))
                 (source (magic-studio-history--get item "source"))
                 (path (and (stringp source) (not (file-name-absolute-p source))
                            (expand-file-name source root))))
            (when (and (equal (gethash "schema" data) "magic.template-manifest/1")
                       (equal (magic-studio-history--get item "store") (concat "templates/t_" name))
                       path (string-suffix-p ".magic.tpl" path) (file-regular-p path)
                       (file-in-directory-p path root))
              path))
        (error nil)))))

(defun magic-studio--transport-p (part)
  "Return non-nil for a one-Hole template without surrounding instructions."
  (let ((nodes (plist-get (magic-studio--part part) :nodes)))
    (and (= 1 (cl-count 'hole nodes :key (lambda (n) (plist-get n :kind))))
         (cl-every (lambda (n) (or (eq 'hole (plist-get n :kind))
                                     (string-blank-p (plist-get n :value)))) nodes))))

(defun magic-studio--insert-store (id part)
  (let* ((tpl (magic-studio--part part))
         (dir (plist-get tpl :dir))
         (nodes (plist-get tpl :nodes))
         (builder (nth 3 part))
         (idx (point)) (token (list 'store id (car part) (cadr part)))
         (hidden (magic-studio--state token)))
    (insert (magic-studio--small (if hidden "▸ " "▾ ")))
    (insert (propertize (if builder (format "%s" (cadr part)) (car part))
                        'face 'font-lock-keyword-face))
    (when dir
      (insert "  ")
      (if builder
          (magic-studio--target (plist-get builder :line))
        (insert (magic-studio--small (format "%s" (cadr part)))))
      (insert "  ")
      (magic-studio--action "Edit" (lambda () (magic-studio--edit id dir 0 0 builder))
                            (concat "Edit the shared store " (abbreviate-file-name dir)))
      (unless builder
        (insert "  ")
        (magic-studio--action "Preview" (lambda () (magic-studio--show-preview id dir))))
      (when-let ((source (magic-studio--author-source dir)))
        (insert "\n    ")
        (magic-studio--action "Author source"
          (lambda () (magic-studio--source 1 source)))
        (insert (propertize "  Generated store · rebuilding can replace edits" 'face 'warning))))
    (when-let ((variant (nth 2 part)))
      (insert (magic-studio--small (format "  arm %s" (or (plist-get variant :arm) "base")))))
    (insert "\n")
    (magic-studio--mark idx 'magic-toggle token 'magic-directory dir)
    (cond
     ((plist-get tpl :error)
      (insert (propertize (concat "  " (plist-get tpl :error) " · use t to add a store\n")
                          'face 'warning)))
     ((not hidden)
      (cl-loop for node in nodes for i from 0
               do
               (let ((a (point)) (value (plist-get node :value)))
                 (if (eq 'hole (plist-get node :kind))
                     (if builder
                         (insert (propertize (format "⟨%s⟩" value) 'face 'magic-studio-hole))
                       (magic-studio--display-hole id value nil (list (car part) dir i)))
                   (insert value))
                 (magic-studio--mark a 'magic-physical node 'magic-directory dir
                                     'magic-node-index i)))
      (unless (bolp) (insert "\n"))))
    (magic-studio--mark idx 'magic-part (car part))
    (when builder (magic-studio--mark idx 'magic-builder builder))
    (insert "\n")))

(defun magic-studio--source-snippets (op)
  "Show host-authored instructions associated with this operation."
  (let* ((session (magic-studio--session)) (index (magic-studio--session-index session))
         (prompts (plist-get index :prompts))
         (inputs (plist-get op :inputs))
         (line (plist-get op :line)))
    (dolist (fragment prompts)
      (let ((start (plist-get fragment :start)) (end (plist-get fragment :end)))
        (when (or (and (<= line start) (<= start (plist-get op :end)))
                  (cl-some (lambda (item)
                             (and (<= (plist-get item :line) start)
                                  (<= start (or (plist-get item :end) (plist-get item :line)))))
                           inputs))
          (magic-studio--target start)
          (insert (magic-studio--small (format "  Host · %s · L%d–%d\n" (plist-get fragment :label) start end)))
          (let ((n start))
            (dolist (row (split-string (plist-get fragment :text) "\n"))
              (insert (propertize row 'face 'font-lock-string-face 'magic-source-line n) "\n")
              (cl-incf n)))
          (insert "\n"))))))

(defun magic-studio--rows (id title rows)
  (when rows
    (let* ((key (list 'rows id title))
           (more (magic-studio--state key)) (start (point)))
      (insert (propertize (format "  %s  %s  (%d)\n" (if more "▾" "▸") title (length rows)) 'face 'bold))
      (magic-studio--mark start 'magic-toggle key)
      (dolist (item (if more rows (seq-take rows 3)))
        (insert "    ")
        (magic-studio--target (plist-get item :line))
        (insert "  " (if more (or (plist-get item :text) "")
                      (magic-studio--brief (or (plist-get item :text) ""))) "\n"))
      (when (and (not more) (> (length rows) 3))
        (let ((m (point)))
          (insert (magic-studio--small (format "    … %d more · TAB to expand\n" (- (length rows) 3))))
          (magic-studio--mark m 'magic-toggle key))))))

(defun magic-studio--context-body (op id)
  (let* ((bindings (plist-get op :bindings))
         (declared (magic-studio--holes op))
         (values (magic-studio--values id))
         (keys (delete-dups (append declared (hash-table-keys bindings) (hash-table-keys values)))))
    (unless keys (insert "  No statically resolved bindings or recorded values.\n"))
    (dolist (name keys)
      (let ((expr (magic-studio--binding op name)))
        (insert "  ")
        (magic-studio--display-hole id name expr)
        (when (gethash name (plist-get op :origins))
          (insert "  ") (magic-studio--target (magic-studio--where id name)))
        (when (and (not expr) (not (gethash name values)))
          (insert (magic-studio--small "  No observed value")))
        (insert "\n")
        (when-let ((tx (gethash name (plist-get op :transforms))))
          (insert (magic-studio--small (format "    via %s\n" tx))))))
    (magic-studio--rows id "Construction" (plist-get op :inputs))))

(defun magic-studio--link (id link)
  (let* ((line (plist-get (magic-studio--op id) :line))
         (from (plist-get link :from)) (to (plist-get link :to))
         (target (if (= line from) to from))
         (other (and (or (= line from) (= line to))
                     (cl-position target (magic-studio--ops) :key (lambda (x) (plist-get x :line))))))
    (when other
      (let ((pos (point)))
        (insert "    " (if (= line from) "→ " "← "))
        (magic-studio--action (format "%s · L%d" (plist-get (magic-studio--op other) :name) target)
                              (lambda () (magic-studio--jump other)))
        (insert (format "   via %s\n" (plist-get link :via)))
        (magic-studio--mark pos 'magic-edge other)))))

(defun magic-studio--flow-body (op id)
  (let* ((index (magic-studio--session-index (magic-studio--session))))
    (dolist (edge (plist-get index :links)) (magic-studio--link id edge))
    (when-let ((wrapper (plist-get op :wrapper)))
      (insert (magic-studio--small (format "  through %s\n" wrapper))))
    (magic-studio--rows id "Called from" (plist-get op :callers))
    (dolist (limit (plist-get op :flow_limits))
      (insert (propertize (format "  Partial analysis · %s\n" limit) 'face 'warning)))
    (magic-studio--rows id "Branch conditions" (plist-get op :guards))
    (magic-studio--context-body op id)
    (insert (propertize "  Result   " 'face 'bold) (or (plist-get op :result) "no named assignment found") "\n")
    (let ((rows (plist-get op :consumers)))
      (magic-studio--rows id "Consumers" (cl-remove-if (lambda (r) (plist-get r :function)) rows))
      (dolist (fn (delete-dups (delq nil (mapcar (lambda (r) (plist-get r :function)) rows))))
        (magic-studio--rows id (format "Inside %s" fn)
                            (cl-remove-if-not (lambda (r) (equal (plist-get r :function) fn)) rows))))))

(defun magic-studio--inference-body (op id)
  (insert (propertize (format "  Authored   %s\n" (plist-get op :name)) 'face 'bold))
  (insert (format "    tier  %s  ·  system  %s\n" (or (plist-get op :tier) "unknown")
                  (or (plist-get op :system) "—")))
  (maphash (lambda (k v)
             (unless (member k '("template" "system" "tier" "variants"))
               (insert "    " k "   " (magic-studio--fmt v) "\n")))
           (plist-get op :parameters))
  (magic-studio--rows id "Setting sources" (plist-get op :settings))
  (dolist (v (plist-get op :variants))
    (insert (format "    %s   arm %s   selector %s\n" (plist-get v :name)
                    (or (plist-get v :arm) "default") (magic-studio--fmt (plist-get v :for)))))
  (let ((record (magic-studio--record id)))
    (if (null record) (insert (magic-studio--small "  No call selected. Use H for retained evidence.\n"))
      (insert (propertize "  Observed\n" 'face 'bold))
      (dolist (key '(:id :status :tier :arm :selected-tier :selected-arm :binding :variant
                     :variant-arm :model :resolved-model :provider :duration-ms
                     :phase :budget-charged :provider-entered :prepare-ms :review-ms :provider-ms))
        (when (plist-get record key)
          (insert (format "    %-15s %s\n" (substring (symbol-name key) 1)
                          (magic-studio--fmt (plist-get record key))))))
      (dolist (key '(:generation :usage))
        (when-let ((data (plist-get record key)))
          (insert (format "    %s\n" (if (eq key :generation) "retained generation settings" "usage")))
          (if (hash-table-p data)
              (maphash (lambda (k v) (insert (format "      %s  %s\n" k (magic-studio--fmt v)))) data)
            (insert (magic-studio--small "      unavailable\n"))))))))

(defconst magic-studio--layers
  '((prompts . "Prompt") (context . "Holes") (flow . "Flow") (code . "Code")
    (inference . "Settings") (result . "Result")))

(defun magic-studio--open-p (id view part)
  "Combine a default perspective with location-specific choices."
  (let ((explicit (magic-studio--state (list 'layer id part))))
    (if explicit (eq explicit 'show) (eq part view))))

(defun magic-studio--layer-toggle (id part)
  (magic-studio--check-source)
  (magic-studio--remember)
  (let* ((s (magic-studio--session)) (view (magic-studio--session-view s))
         (key (list 'layer id part)))
    (puthash key (if (magic-studio--open-p id view part) 'hide 'show)
             (magic-studio--session-states s))
    (magic-studio--redisplay-operation id)
    (goto-char (or (magic-studio--property-pos key) (point)))))

(defun magic-studio--inline-code (op)
  "Include ordinary source through the next call site in the same function."
  (let* ((s (magic-studio--session)) (src (magic-studio--session-source s))
         (line (plist-get op :line))
         (fn (plist-get op :function))
         (scope (cl-find-if (lambda (item)
                              (and (equal (plist-get item :kind) "function")
                                   (<= (plist-get item :start) line (plist-get item :end))))
                            (plist-get (magic-studio--session-index s) :folds)))
         (next (cl-find-if (lambda (item) (and (equal fn (plist-get item :function))
                                               (> (plist-get item :line) line)))
                           (magic-studio--ops)))
         (start (if (and scope (not (cl-some
                                      (lambda (item) (and (equal fn (plist-get item :function))
                                                           (< (plist-get item :line) line)))
                                      (magic-studio--ops))))
                    (plist-get scope :start) line))
         (end (if scope (min (plist-get scope :end)
                             (if next (1- (plist-get next :line)) (plist-get scope :end)))
                (or (plist-get op :end) line))))
    (when (buffer-live-p src)
      (let ((text (with-current-buffer src
                    (save-restriction
                      (widen)
                      (buffer-substring-no-properties
                       (magic-studio--line-pos start) (magic-studio--line-pos (1+ end)))))))
        (magic-studio--target start)
        (insert (magic-studio--small (format "–%d   Original host source\n" end)))
        (let ((n start))
          (dolist (row (split-string (string-remove-suffix "\n" text) "\n"))
            (let ((a (point)))
              (insert (propertize (format "%5d  " n) 'face 'shadow) row "\n")
              (magic-studio--mark a 'magic-source-line n)
              (cl-incf n))))))))

(defun magic-studio--layer (id part op)
  (let ((start (point)))
    (pcase part
      ('prompts
       (let* ((parts (magic-studio--reading-parts op))
              (hollow (cl-remove-if-not #'magic-studio--transport-p parts))
              (authored (cl-set-difference parts hollow :test #'equal)))
         (dolist (item (cl-stable-sort authored #'>
                         :key (lambda (p)
                                (if (nth 3 p)
                                    (cl-count 'hole (plist-get (magic-studio--part p) :nodes)
                                              :key (lambda (n) (plist-get n :kind)))
                                  0))))
           (magic-studio--insert-store id item))
         (magic-studio--source-snippets op)
         (when hollow
           (insert (magic-studio--small "Call inputs   "))
           (dolist (item hollow)
             (let* ((tpl (magic-studio--part item)) (dir (plist-get tpl :dir))
                    (nodes (plist-get tpl :nodes))
                    (i (cl-position 'hole nodes :key (lambda (n) (plist-get n :kind))))
                    (node (nth i nodes)) (at (point)))
               (magic-studio--display-hole id (plist-get node :value) nil (list (car item) dir i))
               (magic-studio--mark at 'magic-physical node 'magic-node-index i 'magic-part (car item)
                                   'magic-directory dir)
               (insert "   ")))
           (insert "\n\n")))
       (when (null (magic-studio--parts op)) (magic-studio--context-body op id)))
      ('context (magic-studio--context-body op id))
      ('flow (magic-studio--flow-body op id))
      ('code (magic-studio--inline-code op))
      ('inference (magic-studio--inference-body op id))
      ('result
       (let* ((record (magic-studio--record id)) (text (plist-get record :text)))
         (if text
             (progn
               (insert "  ")
               (magic-studio--action "Inspect result" (lambda ()
                 (require 'magic-studio-value)
                 (magic-studio-value-open "response" text)))
               (insert (magic-studio--small (format "   %s\n" (magic-studio--size text))))
               (insert (if (> (length text) 1200) (concat (substring text 0 1200) "…") text) "\n"))
           (insert (magic-studio--small "  No response Text retained here. H attaches a history.\n"))))))
    (magic-studio--mark start 'magic-layer part)))

(defun magic-studio--layer-buttons (id op view)
  (let ((layers
         (cl-remove-if
          (lambda (entry)
            (and (equal (plist-get op :role) "store")
                 (memq (car entry) '(flow code inference))))
          magic-studio--layers)))
    (insert "     ")
    (dolist (entry layers)
      (let* ((part (car entry)) (start (point)) (key (list 'layer id part)))
        (magic-studio--action
         (concat (if (magic-studio--open-p id view part) "−" "+") (cdr entry))
         (lambda () (magic-studio--layer-toggle id part)))
        (magic-studio--mark start 'magic-toggle key)
        (insert "  ")))
    (insert "\n")
    (dolist (entry layers)
      (let ((part (car entry)))
        (when (magic-studio--open-p id view part)
          (insert "\n")
          (magic-studio--layer id part op))))))

(defun magic-studio-reset-visibility ()
  "Reset local folds and layers while retaining calls and temporary values."
  (interactive)
  (let ((id (magic-studio--id)))
    (clrhash (magic-studio--session-states (magic-studio--session)))
    (magic-studio--render id)))

(defun magic-studio-history-decisions ()
  "Reconsider the native decisions of a selected recorded call, offline."
  (interactive)
  (require 'magic-studio-decisions)
  (let ((record (if (derived-mode-p 'magic-studio-history-mode)
                    (magic-studio-history-current)
                  (magic-studio--record (magic-studio--id)))))
    (unless record (user-error "Select a retained decision call first with H"))
    (magic-studio-decisions-open
     record (if (derived-mode-p 'magic-studio-history-mode)
                magic-studio-history--visible
              (magic-studio--session-records (magic-studio--session))))))

(defun magic-studio-uses (needle)
  "Search retained materializations, bindings and results for exact text NEEDLE.
Matching text establishes occurrence only.  Derived uses may be invisible."
  (interactive
   (list (if (use-region-p) (buffer-substring-no-properties (region-beginning) (region-end))
           (read-string "Find literal text in this history: " nil 'no-history))))
  (let* ((s (magic-studio--session)) (records (magic-studio--session-records s))
         (case-fold-search nil) (pattern (regexp-quote needle)) rows)
    (unless (and records (not (string-empty-p needle)))
      (user-error "Attach history with H and choose nonempty text"))
    (magic-studio--timed 'occurrences
      (cl-loop for entry in records for i from 0 do
               (let (fields)
                 (dolist (role '(:components :messages))
                   (dolist (msg (plist-get entry role))
                     (when (string-match-p pattern (plist-get msg :text))
                       (push (format "%s/%s" (substring (symbol-name role) 1) (plist-get msg :role)) fields))))
                 (maphash (lambda (name value)
                            (when (string-match-p pattern value) (push (concat "hole/" name) fields)))
                          (plist-get entry :values))
                 (when (string-match-p pattern (or (plist-get entry :text) "")) (push "result" fields))
                 (when fields (push (list i (plist-get entry :atom) fields) rows)))))
    (unless rows (user-error "No exact occurrence in attached fields"))
    (pop-to-buffer-same-window (generate-new-buffer "*Magic occurrences*"))
    (insert "Literal occurrences   ·   matching text alone cannot establish cause\n\n")
    (dolist (row (nreverse rows))
      (let ((id (car row)))
        (magic-studio--action
         (format "%3d  %s" (1+ id) (nth 1 row))
         (lambda () (magic-studio-history-show records id (lambda (record) (magic-studio--use-record s record)))))
        (insert "    " (string-join (reverse (nth 2 row)) "   ") "\n")))
    (goto-char 1)
    (special-mode)))

(defun magic-studio--instruction-preview (op)
  "Use the earliest substantial authored sentence, never a generated summary."
  (cl-loop for part in (magic-studio--reading-parts op)
           for nodes = (plist-get (magic-studio--part part) :nodes)
           thereis (cl-loop for node in nodes for value = (plist-get node :value)
                            when (and (eq 'text (plist-get node :kind)) (> (length value) 42))
                            return (magic-studio--brief (substring value 0 (min (length value) 250))
                                                        (max 32 (min 92 (- (window-body-width) 9)))))))

(defun magic-studio--operation (id op view)
  (let* ((begin (point)) (title-key (list 'body id))
         (closed (magic-studio--state title-key))
         (record (magic-studio--record id)))
    (insert (magic-studio--small (format "%s %02d   " (if closed "▸" "▾") (1+ id))))
    (let* ((method (plist-get op :wrapper))
           (caption (cond ((equal method "magic-decision-choose") "Choose one")
                          ((and (equal method "magic-decision-ask")
                                (member "magic-decision-predicate" (plist-get op :used-names)))
                           "Assess independently")
                          ((equal method "magic-decision-ask") "Grouped questions")
                          (t (plist-get op :name)))))
      (insert (propertize caption 'face 'magic-studio-title) "   "))
    (magic-studio--target (plist-get op :line))
    (insert (magic-studio--small
             (concat (if (equal (plist-get op :kind) "spell") "   Spell" "")
                     (if (equal (plist-get op :role) "declaration") "   declaration" "")
                     (if (equal (plist-get op :resolution) "inferred") "   inferred" ""))))
    (when (plist-get op :declaration)
      (insert "  ")
      (magic-studio--action "definition" (lambda ()
        (magic-studio--source (plist-get op :declaration) (plist-get op :decl-file)))))
    (insert "\n")
    (magic-studio--mark begin 'magic-toggle title-key 'magic-heading t)
    (when (or closed (eq view 'outline))
      (let ((holes (magic-studio--holes op)))
        (when holes
          (insert "     " (magic-studio--small (format "%d inputs    %s" (length holes)
                                                      (string-join holes "  ·  "))) "\n"))))
    (when record
      (insert (propertize (format "     Reference   %s · %s\n"
                                  (or (plist-get record :model) (plist-get record :tier) "retained")
                                  (plist-get record :status))
                          'face (if (equal (plist-get record :status) "ok") 'success 'warning))))
    (unless closed
      (when (eq view 'outline)
        (when-let ((result (plist-get op :result))) (insert "     → " result "\n"))
        (when-let ((description (magic-studio--instruction-preview op)))
          (insert "     " description "\n"))
        (dolist (edge (plist-get (magic-studio--session-index (magic-studio--session)) :links))
          (magic-studio--link id edge)))
      (magic-studio--layer-buttons id op view))
    (insert "\n")
    (magic-studio--mark begin 'magic-operation id)))

(defun magic-studio--insert-operation (id op view)
  "Reuse the physical reading only for an unmodified, unbound source site."
  (let* ((s (magic-studio--session))
         (cache (magic-studio--session-cache s))
         (key (and (not (magic-studio--record id))
                   (zerop (hash-table-count (magic-studio--session-states s)))
                   (zerop (hash-table-count (magic-studio--session-overrides s)))
                   (list 'site id view (window-body-width))))
         (fragment (and key (gethash key cache))))
    (if fragment (insert fragment)
      (let ((start (point)))
        (magic-studio--operation id op view)
        (when (and key (< (- (point) start) 65536))
          (puthash key (buffer-substring start (point)) cache))))))

(defun magic-studio--redisplay-operation (id)
  "Redraw only ID's site, retaining markers, windows and other sections."
  (magic-studio--timed 'local-render
    (let* ((s (magic-studio--session))
           (a (magic-studio--property-pos (list 'body id)))
           (b (and a (next-single-property-change a 'magic-operation nil (point-max))))
           (inhibit-read-only t))
      (if (not a) (magic-studio--render id)
        (atomic-change-group
          (delete-region a b)
          (goto-char a)
          (magic-studio--insert-operation id (magic-studio--op id) (magic-studio--session-view s)))
        (setf (magic-studio--session-focus s) id)
        (magic-studio--position id)
        (set-buffer-modified-p nil)))))

(defun magic-studio--heading (id)
  (let ((key (list 'body id)))
    (unless (magic-studio--property-pos key)
      (remhash (list 'group (plist-get (magic-studio--op id) :function))
               (magic-studio--session-states (magic-studio--session)))
      (magic-studio--render id))
    (or (magic-studio--property-pos key) (point-min))))

(defun magic-studio--node-offset ()
  ;; Derived from the current boundaries, so edits before the current
  ;; operation cannot invalidate the underlying physical source position.
  (if (get-text-property (point) 'magic-physical)
      (- (point) (previous-single-property-change (1+ (point)) 'magic-node-index nil (point-min)))
    0))

(defun magic-studio--remember ()
  (when (derived-mode-p 'magic-studio-mode)
    (let* ((session (magic-studio--session)) (id (magic-studio--id))
           (hole (get-text-property (point) 'magic-hole))
           (physical (get-text-property (point) 'magic-physical))
           (previous (magic-studio--session-anchor session)))
      (setf (magic-studio--session-focus session) id)
      (cond
       (physical
        (setf (magic-studio--session-anchor session)
              (list id hole physical (magic-studio--node-offset))))
       ((and hole (not (and (eq id (car previous)) (equal (nth 1 previous) hole))))
        (setf (magic-studio--session-anchor session) (list id hole)))
       ((not (eq id (car previous)))
        (setf (magic-studio--session-anchor session) nil))))))

(defun magic-studio--position (id)
  (let* ((s (magic-studio--session))
         (anchor (magic-studio--session-anchor s))
         (here (or (magic-studio--property-pos (list 'body id))
                   (text-property-any (point-min) (point-max) 'magic-operation id)))
         (end (when here (or (next-single-property-change here 'magic-operation) (point-max))))
         (hole (and (eq id (car anchor)) (nth 1 anchor)))
         (node (and (eq id (car anchor)) (nth 2 anchor))))
    (goto-char (or here (point-min)))
    (when here
      (let ((p here) found)
        (when node
          (while (and (< p end) (not found))
            (when (equal (get-text-property p 'magic-physical) node)
              (setq found (min (+ p (nth 3 anchor))
                               (1- (or (next-single-property-change p 'magic-physical) end)))))
            (setq p (or (next-single-property-change p 'magic-physical) end))))
        (when (and hole (not found))
          (setq p here)
          (while (and (< p end) (not found))
            (when (equal (get-text-property p 'magic-hole) hole) (setq found p))
            (setq p (or (next-single-property-change p 'magic-hole) end))))
        (when found (goto-char found))))))

(defconst magic-studio--views
  '((outline "b" "Outline") (prompts "p" "Prompts") (context "c" "Context")
    (flow "f" "Flow") (inference "i" "Inference")))

(defun magic-studio--render (&optional focus)
  (magic-studio--timed 'render
    (let* ((s (magic-studio--session))
           (src (magic-studio--session-source s)) (view (magic-studio--session-view s))
           (ops (magic-studio--ops))
           (inhibit-read-only t) (last-function :none)
           (id (or focus (magic-studio--session-focus s))))
      (erase-buffer)
      (insert (propertize (if (buffer-live-p src) (buffer-name src)
                            (or (magic-studio--session-root s) "Store"))
                          'face 'bold)
              (magic-studio--small (format "    %d operations · static source\n" (length ops))))
      (when (memq view '(outline flow))
        (insert (magic-studio--small "Links describe source. Recorded calls are separate observations.\n")))
      (when (magic-studio--session-records s)
        (insert (magic-studio--small "Reference by name only · source site unverified\n")))
      (insert "\n")
      (unless ops
        (insert "No MagicELISP operations resolved in this buffer.\n"
                "Use M-x magic-studio-store to inspect a template tree directly.\n"))
      (cl-loop for op in ops for n from 0
               for fn = (plist-get op :function)
               for key = (list 'group fn)
               do (unless (equal fn last-function)
                    (let ((start (point)))
                      (insert (propertize
                               (format "%s  %s\n" (if (magic-studio--state key) "▸" "▾")
                                       (or fn "Declarations and top-level calls"))
                               'face 'font-lock-keyword-face))
                      (magic-studio--mark start 'magic-toggle key 'magic-operation n))
                    (setq last-function fn))
               unless (magic-studio--state key)
               do (magic-studio--insert-operation n op view))
      (setf (magic-studio--session-focus s) id)
      (magic-studio--position id)
      (set-buffer-modified-p nil))))

(defun magic-studio--source-line ()
  "Prefer the narrowest call containing point, otherwise the nearest start."
  (let ((n (line-number-at-pos nil t)) best (distance most-positive-fixnum))
    (cl-loop for op in (magic-studio--ops) for i from 0
             for start = (or (plist-get op :line) 1)
             for end = (or (plist-get op :end) start)
             for delta = (if (<= start n end) (- end start (point-max)) (abs (- n start)))
             when (< delta distance) do (setq distance delta best i))
    (or best 0)))

(defun magic-studio--check-source ()
  (let* ((s (magic-studio--session)) (src (magic-studio--session-source s)))
    (when (and src (not (buffer-live-p src))) (user-error "The source buffer was closed"))
    (when (and (buffer-live-p src)
               (/= (magic-studio--session-tick s)
                   (buffer-chars-modified-tick src)))
      (user-error "Source changed. Press g in Studio or C-c m g in the source to reindex"))))

(defun magic-studio--jump (id)
  (let ((s (magic-studio--session)))
    (unless (magic-studio--op id) (user-error "No more operations"))
    (magic-studio--remember)
    (push (list (magic-studio--id) (magic-studio--session-view s)
                (magic-studio--session-anchor s))
          (magic-studio--session-previous s))
    (setf (magic-studio--session-anchor s) nil (magic-studio--session-focus s) id)
    (goto-char (magic-studio--heading id))))

(defun magic-studio-back ()
  "Return to the previous Studio location."
  (interactive)
  (let* ((s (magic-studio--session)) (previous (pop (magic-studio--session-previous s))))
    (unless previous (user-error "No earlier Studio location"))
    (setf (magic-studio--session-view s) (nth 1 previous)
          (magic-studio--session-anchor s) (nth 2 previous))
    (magic-studio--render (car previous))))

(defun magic-studio-next (&optional backwards)
  "Go to the next operation, independent of its host implementation."
  (interactive)
  (let ((i (+ (magic-studio--id) (if backwards -1 1))))
    (unless (>= i 0) (user-error "First operation"))
    (magic-studio--jump i)))

(defun magic-studio-previous ()
  (interactive) (magic-studio-next t))

(defun magic-studio-select ()
  "Locate a particular site, with separate entries for repeated calls."
  (interactive)
  (let ((menu (cl-loop for op in (magic-studio--ops) for i from 0
                       collect (cons (format "%02d  %s   %s   %s" (1+ i) (plist-get op :name)
                                             (or (plist-get op :function) "") (or (plist-get op :line) ""))
                                     i))))
    (magic-studio--jump (cdr (assoc (completing-read "Operation: " menu nil t) menu)))))

(defun magic-studio--open-local-file (file)
  (when (file-remote-p file) (user-error "Select local source"))
  (let ((enable-local-variables nil) (enable-local-eval nil))
    (find-file-noselect file)))

(defun magic-studio--source (line &optional file)
  (magic-studio--check-source)
  (magic-studio--remember)
  (let* ((s (magic-studio--session))
         (src (if file (magic-studio--open-local-file file) (magic-studio--session-source s))))
    (unless (buffer-live-p src) (user-error "No associated host source buffer"))
    (unless (eq src (current-buffer)) (xref-push-marker-stack))
    (pop-to-buffer-same-window src)
    (when line
      (widen) (goto-char (point-min)) (forward-line (1- line)) (back-to-indentation))))

(defun magic-studio-source ()
  "Go to the host call, or the physical source at point with a prefix."
  (interactive)
  (let* ((id (magic-studio--id)) (op (magic-studio--op id))
         (node (get-text-property (point) 'magic-physical)))
    (cond
     ((and node (or current-prefix-arg (equal "store" (plist-get op :role))))
      (magic-studio--source (plist-get node :line) (plist-get node :file)))
     (t (magic-studio--source (or (get-text-property (point) 'magic-source-line)
                                   (plist-get op :line)))))))

(defun magic-studio-origin ()
  "Follow an input to its binding expression, or to the authored literal."
  (interactive)
  (let* ((id (magic-studio--id)) (hole (get-text-property (point) 'magic-hole)))
    (cond
     ((get-text-property (point) 'magic-builder)
      (magic-studio--source (plist-get (get-text-property (point) 'magic-builder) :line)))
     (hole (magic-studio--source (magic-studio--where id hole)))
     ((get-text-property (point) 'magic-physical)
      (let ((current-prefix-arg t)) (magic-studio-source)))
     (t (magic-studio-source)))))

(defun magic-studio--property-pos (key)
  (let ((p (point-min)))
    (while (and (< p (point-max)) (not (equal key (get-text-property p (quote magic-toggle)))))
      (setq p (or (next-single-property-change p (quote magic-toggle)) (point-max))))
    (and (< p (point-max)) p)))

(defun magic-studio-toggle ()
  "Fold locally, without changing unrelated sections."
  (interactive)
  (let* ((id (magic-studio--id)) (hole (get-text-property (point) 'magic-hole))
         (key (cond (hole (get-text-property (point) 'magic-value-key))
                    ((get-text-property (point) 'magic-toggle))
                    (t (list 'body id))))
         (pos (point)))
    (cond
     ((eq (car-safe key) 'layer) (magic-studio--layer-toggle id (nth 2 key)))
     ((and hole (not (gethash hole (magic-studio--values id))))
        (user-error "No value for %s. Attach a trace with H or use x for temporary Text" hole))
     (t (magic-studio--remember)
      (magic-studio--flip key)
      (if (eq (car-safe key) 'group) (magic-studio--render id)
        (magic-studio--redisplay-operation id))
      (unless hole
        (goto-char (or (magic-studio--property-pos key)
                       (min pos (point-max)))))))))

(defun magic-studio--inspect (id key)
  (let ((value (gethash key (magic-studio--values id))) (s (magic-studio--session)))
    (unless (stringp value) (user-error "No available Text for %s" key))
    (require 'magic-studio-value)
    (magic-studio-value-open key value
      (lambda ()
        (let ((magic-studio--session s))
          (magic-studio--source (magic-studio--where id key)))))))

(defun magic-studio-value ()
  "Inspect a Hole's contents, including nested JSON when present."
  (interactive)
  (let* ((id (magic-studio--id))
         (key (or (get-text-property (point) 'magic-hole)
                  (completing-read "Hole: " (hash-table-keys (magic-studio--values id)) nil t))))
    (magic-studio--inspect id key)))

(defun magic-studio-override (key &optional clear)
  "Edit a local Hole value for this site and reference call only.
With a prefix remove the local override.  Does not alter a record or invoke."
  (interactive (list (or (get-text-property (point) 'magic-hole)
                         (completing-read "Hole: "
                          (delete-dups (append (magic-studio--holes (magic-studio--op (magic-studio--id)))
                                              (hash-table-keys (magic-studio--values (magic-studio--id)))))
                          nil t))
                     current-prefix-arg))
  (let* ((id (magic-studio--id)) (s (magic-studio--session))
         (where (magic-studio--override-key id)) (table (magic-studio--session-overrides s)))
    (if clear
        (progn
          (puthash where (assoc-delete-all key (gethash where table)) table)
          (magic-studio--render id))
      (let ((initial (gethash key (magic-studio--values id)))
            (index (magic-studio--session-index s))
            (record (magic-studio--record id)))
        (magic-studio--check-source)
        (magic-studio--remember)
        (pop-to-buffer-same-window (generate-new-buffer (format "*Magic temporary %s*" key)))
        (text-mode)
        (setq-local buffer-offer-save nil buffer-auto-save-file-name nil)
        (insert (or initial ""))
        (set-buffer-modified-p nil)
        (setq-local header-line-format " Temporary Text   C-c C-c  preview locally    C-c C-k  discard")
        (use-local-map (copy-keymap text-mode-map))
        (local-set-key (kbd "C-c C-k") (lambda () (interactive) (kill-buffer)))
        (local-set-key (kbd "C-c C-c")
          (lambda ()
            (interactive)
            (let ((value (buffer-substring-no-properties (point-min) (point-max))))
              (unless (and (buffer-live-p (magic-studio--session-browser s))
                           (eq index (magic-studio--session-index s))
                           (eq record (gethash id (magic-studio--session-selected s))))
                (user-error "This reading or reference changed. Copy your draft and reopen x"))
              (with-current-buffer (magic-studio--session-browser s)
                (magic-studio--check-source)
                (unless (equal initial (gethash key (magic-studio--values id)))
                  (user-error "Another edit changed this Hole. Your draft is still open")))
              (puthash where (cons (cons key value) (assoc-delete-all key (gethash where table))) table)
              (set-buffer-modified-p nil)
              (kill-buffer)
              (pop-to-buffer-same-window (magic-studio--session-browser s))
              (magic-studio--render id)
              (message "Local override for %s. V previews without sending" key))))))))

(defun magic-studio--edit (id dir index offset &optional builder)
  (let ((s (magic-studio--session)))
    (magic-studio--remember)
    (let ((buffer (magic-studio-text-open dir (unless builder (magic-studio--values id)) index offset)))
      (setq-local magic-studio--owner s)
      (unless builder
        (setq-local magic-studio--context
                    (list id (magic-studio--session-index s) dir))
        (use-local-map (copy-keymap (current-local-map)))
        (local-set-key (kbd "C-c C-b") #'magic-studio-prepare-draft))
      (add-hook 'magic-studio-text-after-save-hook
                (lambda ()
                  (clrhash (magic-studio--session-cache s))
                  (when (buffer-live-p (magic-studio--session-browser s))
                    (with-current-buffer (magic-studio--session-browser s)
                      (magic-studio--render (magic-studio--session-focus s))))
                  (when (buffer-live-p (magic-studio--session-source s))
                    (with-current-buffer (magic-studio--session-source s)
                      (when (and magic-studio--overlays
                                 (= (buffer-chars-modified-tick) (magic-studio--session-tick s)))
                        (magic-studio--overlay-view magic-studio--display)))))
                nil t)
      buffer)))

(defun magic-studio--choose-part (id)
  (let ((dir (get-text-property (point) 'magic-directory)))
    (or dir
        (let* ((parts (magic-studio--parts (magic-studio--op id)))
               (choices (cl-loop for part in parts for path = (magic-studio--dir (cadr part))
                                 when path collect (cons (concat (car part) " · " (cadr part)) path))))
          (cond ((null choices) (user-error "No store resolved. Use t to select a template root"))
                ((not (cdr choices)) (cdar choices))
                (t (cdr (assoc (completing-read "Template: " choices nil t) choices))))))))

(defun magic-studio--instruction-sources (op)
  "Prefer authored instructions, including upstream construction sites."
  (let* ((index (magic-studio--session-index (magic-studio--session)))
         (inputs (cons op (plist-get op :inputs)))
         (sources
          (cl-loop for p in (magic-studio--reading-parts op)
                   for store = (magic-studio--part p)
                   for nodes = (plist-get store :nodes)
                   when (and nodes (not (magic-studio--transport-p p)))
                   collect (let* ((literal (cl-find-if (lambda (n) (eq (plist-get n :kind) 'text))
                                                          nodes))
                                  (example (magic-studio--brief (or (plist-get literal :value) "") 56)))
                             (list (format "%s · %s    %s" (car p) (cadr p) example)
                                   'template (plist-get store :dir) (nth 3 p))))))
    (dolist (fragment (plist-get index :prompts))
      (let ((line (plist-get fragment :start)))
        (when (cl-some (lambda (row)
                         (and (plist-get row :line)
                              (<= (plist-get row :line) line
                                  (or (plist-get row :end) (plist-get row :line))))) inputs)
          (push (list (format "Host · %s · L%d    %s" (plist-get fragment :label) line
                              (magic-studio--brief (plist-get fragment :text) 54))
                      'source line) sources))))
    (cl-stable-sort sources #'>
                    :key (lambda (item)
                           (if (eq (nth 1 item) 'source) 1
                             (if (and (nth 3 item)
                                      (string-match-p "(cons " (or (plist-get (nth 3 item) :expression) "")))
                                 2 0))))))

(defun magic-studio-edit (&optional physical)
  "Edit instructions at point. With prefix PHYSICAL edit the actual store."
  (interactive "P")
  (magic-studio--check-source)
  (let* ((id (magic-studio--id)) (op (magic-studio--op id))
         (dir (get-text-property (point) 'magic-directory))
         (builder (get-text-property (point) 'magic-builder))
         (line (get-text-property (point) 'magic-source-line))
         (hollow (and dir (not builder)
                      (cl-some (lambda (p)
                                 (and (equal dir (magic-studio--dir (cadr p)))
                                      (magic-studio--transport-p p))) (magic-studio--parts op))))
         (sources (and (not physical) (or (not dir) hollow)
                       (magic-studio--instruction-sources op))))
    (cond
     ((and line (not physical)) (magic-studio--source line))
     (sources
      (let ((choice (if (cdr sources)
                        (assoc (completing-read "Edit instructions: " sources nil t nil 'no-history)
                               sources)
                      (car sources))))
        (pcase (nth 1 choice)
          ('source (magic-studio--source (nth 2 choice)))
          ('template (magic-studio--edit id (nth 2 choice) 0 0 (nth 3 choice))))))
     ((and hollow (not physical) (not (equal (plist-get op :role) "store"))
           (get-text-property (point) 'magic-hole))
      (let ((key (get-text-property (point) 'magic-hole)))
        (if (gethash key (plist-get op :origins))
            (magic-studio-origin)
          (user-error "Only a Hole here. x edits this input, C-u e opens the store"))))
     (t (magic-studio--edit id (magic-studio--choose-part id)
                            (or (get-text-property (point) 'magic-node-index) 0)
                            (magic-studio--node-offset) builder)))))

(defun magic-studio--show-preview (id dir)
  (let* ((nodes (magic-studio-text-read dir))
         (pair (magic-studio--preview nodes (magic-studio--values id))))
    (when (cdr pair) (user-error "Missing Text for %s" (string-join (cdr pair) ", ")))
    (let ((text (car pair)))
      (pop-to-buffer-same-window (generate-new-buffer "*Magic current render*"))
      (insert text)
      (goto-char 1)
      (special-mode)
      (setq-local header-line-format
                  (format " Current render · %s · no model selected or called   q back"
                          (magic-studio--size text))))))

(defun magic-studio-preview ()
  "Render this template locally using the active reference and overrides."
  (interactive)
  (when (get-text-property (point) 'magic-builder)
    (user-error "Upstream construction requires host values. Use o to follow its expression"))
  (let ((id (magic-studio--id)))
    (magic-studio--show-preview id (magic-studio--choose-part id))))

(defun magic-studio--matching (name)
  (cl-remove-if-not (lambda (r) (equal (plist-get r :atom) name))
                    (magic-studio--session-records (magic-studio--session))))

(defun magic-studio--choose-site (record)
  "Select the source site explicitly if a name is ambiguous."
  (let* ((name (plist-get record :atom))
         (sites (cl-loop for entry in (magic-studio--ops) for i from 0
                         when (equal (plist-get entry :name) name)
                         collect (cons (format "%02d   %s   %s   L%s" (1+ i) name
                                               (or (plist-get entry :function) "declaration")
                                               (plist-get entry :line)) i))))
    (cond ((null sites) (user-error "No source site named %s in this buffer" name))
          ((null (cdr sites)) (cdar sites))
          (t (cdr (assoc (completing-read "Use as a reference at site: " sites nil t) sites))))))

(defun magic-studio--use-record (session record &optional id)
  (unless (and (memq record (magic-studio--session-records session))
               (buffer-live-p (magic-studio--session-browser session)))
    (user-error "The attached history changed or this reading was closed"))
  (pop-to-buffer-same-window (magic-studio--session-browser session))
  (magic-studio--check-source)
  (let ((site (or id (magic-studio--choose-site record))))
    (unless (equal (plist-get (magic-studio--op site) :name) (plist-get record :atom))
      (user-error "Recorded name differs from source operation"))
    (puthash site record (magic-studio--session-selected session))
    (setf (magic-studio--session-focus session) site
          (magic-studio--session-view session) 'context
          (magic-studio--session-anchor session) nil)
    (magic-studio--render site)))

(defun magic-studio-attach (path)
  "Attach a local history PATH to the current reading.
Lisp callers can provide an ordered list of paths as one collection.
A prefix uses the latest explicit in-memory capture.  For ambiguous sites
or several calls, choose a record in History and press s."
  (interactive (list (unless current-prefix-arg
                       (read-file-name "Magic history (file or directory): " nil nil t))))
  (magic-studio--check-source)
  (let* ((s (magic-studio--session))
         (records (cond ((null path) (bound-and-true-p magic-studio-capture-records))
                        ((listp path) (cl-mapcan #'magic-studio-history-read path))
                        (t (magic-studio-history-read (expand-file-name path))))))
    (unless records (user-error "No recorded calls"))
    (setf (magic-studio--session-records s) records)
    (clrhash (magic-studio--session-selected s))
    (clrhash (magic-studio--session-overrides s))
    (cl-loop for op in (magic-studio--ops) for id from 0
             for name = (plist-get op :name)
             for calls = (magic-studio--matching name)
             when (and calls (not (cdr calls))
                       (= 1 (cl-count name (magic-studio--ops)
                                      :key (lambda (x) (plist-get x :name)) :test #'equal)))
             do (puthash id (car calls) (magic-studio--session-selected s)))
    (let ((id (magic-studio--id)))
      (magic-studio--render id)
      (unless (magic-studio--record id) (magic-studio-history)))))

(defun magic-studio-history ()
  "Open the retracer at the current operation if it has a recording."
  (interactive)
  (let* ((s (magic-studio--session))
         (id (magic-studio--id)) (records (magic-studio--session-records s))
         (chosen (or (magic-studio--record id)
                     (car (magic-studio--matching (plist-get (magic-studio--op id) :name))))))
    (if records
        (magic-studio-history-show records (or (cl-position chosen records) 0)
          (lambda (record) (magic-studio--use-record s record)))
      (call-interactively #'magic-studio-attach))))

(defun magic-studio-cycle-record (&optional backward)
  "Move between retained observations of this named operation."
  (interactive)
  (let* ((id (magic-studio--id))
         (matches (magic-studio--matching (plist-get (magic-studio--op id) :name)))
         (pos (cl-position (magic-studio--record id) matches)))
    (unless matches (user-error "No matching records; H attaches history"))
    (let ((next (mod (+ (or pos (if backward 0 -1)) (if backward -1 1)) (length matches))))
      (magic-studio--remember)
      (puthash id (nth next matches) (magic-studio--session-selected (magic-studio--session)))
      (magic-studio--render id)
      (message "Reference %d of %d by name" (1+ next) (length matches)))))

(defun magic-studio-set-root (directory)
  "Select the program directory containing templates/.
With a prefix add a fallback root to this reading only."
  (interactive "DProgram root: ")
  (when (file-remote-p directory) (user-error "Choose a local directory"))
  (unless (file-directory-p (expand-file-name "templates" directory))
    (user-error "Expected a templates/ subdirectory"))
  (let ((s (magic-studio--session)))
    (if current-prefix-arg
        (cl-pushnew (expand-file-name directory) (magic-studio--session-roots s) :test #'equal)
      (setf (magic-studio--session-root s) (expand-file-name directory)))
    (magic-studio--forget-locations s)
    (magic-studio-refresh)))

(defun magic-studio--clear ()
  (mapc #'delete-overlay magic-studio--overlays)
  (setq magic-studio--overlays nil))

(defun magic-studio--invalidate (&rest _)
  (when magic-studio--overlays (magic-studio--clear)))

(defun magic-studio--line-pos (line)
  (save-excursion (goto-char 1) (forward-line (1- line)) (point)))

(defun magic-studio--fold-range (start end content)
  (when (< start end)
    (let ((ov (make-overlay start end)))
      (overlay-put ov 'display (propertize content 'face 'shadow))
      (overlay-put ov 'help-echo "Display only. C-c m 0 shows source. Editing clears overlays.")
      (overlay-put ov 'evaporate t)
      (push ov magic-studio--overlays))))

(defun magic-studio--overlay-view (level)
  "Show or hide semantic parts directly in the ordinary host buffer."
  (magic-studio--clear)
  (setq magic-studio--display level)
  (save-excursion
    (save-restriction
      (widen)
      (when level
        (let ((index (magic-studio--session-index (magic-studio--session)))
              (covered (make-hash-table :test 'eql)))
          (dolist (op (magic-studio--ops))
            (when (integerp (plist-get op :line))
              (goto-char (magic-studio--line-pos (plist-get op :line)))
              (let* ((start (point)) (end (progn (goto-char (magic-studio--line-pos
                                                              (or (plist-get op :end) (plist-get op :line))))
                                                 (line-end-position)))
                     (title (format "  ⟨%s · %s⟩" (plist-get op :name) (magic-studio--summary op))))
                (if (and (eq level 'algorithm) (equal (plist-get op :role) "declaration"))
                    (progn
                      (magic-studio--fold-range start end title)
                      (cl-loop for n from (plist-get op :line) to (plist-get op :end)
                               do (puthash n t covered)))
                  (let ((ov (make-overlay end end)))
                    (overlay-put ov 'after-string
                                 (concat (propertize title 'face 'font-lock-comment-face)
                                         (when (memq level '(near full))
                                           (concat "\n" (magic-studio--inline op level)))))
                    (push ov magic-studio--overlays))))))
          (when (eq level 'algorithm)
            (dolist (section (plist-get index :prompts))
              (unless (gethash (plist-get section :start) covered)
                (goto-char (magic-studio--line-pos (plist-get section :start)))
                (when (search-forward (plist-get section :text)
                                      (magic-studio--line-pos (1+ (plist-get section :end))) t)
                  (magic-studio--fold-range
                   (match-beginning 0) (match-end 0)
                   (format "⟨%s · %d chars⟩" (plist-get section :label) (length (plist-get section :text))))))))))))
  (force-window-update))

(defun magic-studio-code (&optional level)
  "Return to host source with optional LEVEL algorithm, summary, near or full."
  (interactive)
  (magic-studio--check-source)
  (when (derived-mode-p 'magic-studio-mode) (magic-studio-source))
  (unless (eq (current-buffer) (magic-studio--session-source (magic-studio--session)))
    (user-error "No host buffer for this reading"))
  (magic-studio--timed 'host-overlay (magic-studio--overlay-view level)))

(defun magic-studio-algorithm () (interactive) (magic-studio-code 'algorithm))
(defun magic-studio-inline () (interactive) (magic-studio-code 'full))
(defun magic-studio-near () (interactive) (magic-studio-code 'near))
(defun magic-studio-summary () (interactive) (magic-studio-code 'summary))

(defun magic-studio--forget-locations (s)
  (clrhash (magic-studio--session-selected s))
  (clrhash (magic-studio--session-overrides s))
  (clrhash (magic-studio--session-states s))
  (setf (magic-studio--session-anchor s) nil (magic-studio--session-previous s) nil))

(defun magic-studio-refresh ()
  "Reindex unsaved host source and fresh template content."
  (interactive)
  (let* ((s (magic-studio--session)) (src (magic-studio--session-source s)))
    (magic-studio--remember)
    (if (not src)
        (let ((index (magic-studio--store-index (magic-studio--session-root s))))
          (unless (equal index (magic-studio--session-index s))
            (magic-studio--forget-locations s))
          (setf (magic-studio--session-index s) index))
      (unless (buffer-live-p src) (user-error "Source buffer was killed"))
      (let ((index (magic-studio-index src)))
        (when (or (/= (magic-studio--session-tick s) (buffer-chars-modified-tick src))
                  (not (equal (plist-get index :operations)
                              (plist-get (magic-studio--session-index s) :operations))))
          ;; Never alias observations or local changes by a shifted source index.
          (magic-studio--forget-locations s))
        (setf (magic-studio--session-index s) index
              (magic-studio--session-tick s) (buffer-chars-modified-tick src))))
    (clrhash (magic-studio--session-cache s))
    (when (buffer-live-p (magic-studio--session-browser s))
      (with-current-buffer (magic-studio--session-browser s)
        (magic-studio--render (max 0 (min (magic-studio--id) (1- (length (magic-studio--ops))))))))
    (when src (with-current-buffer src (magic-studio--overlay-view magic-studio--display)))))

(defun magic-studio-view (view)
  "Read the current site from another perspective."
  (magic-studio--check-source)
  (let* ((s (magic-studio--session)) (in-view (derived-mode-p 'magic-studio-mode))
         (id (if in-view (magic-studio--id) (magic-studio--source-line))))
    (if in-view (magic-studio--remember)
      (unless (eq id (magic-studio--session-focus s))
        (setf (magic-studio--session-anchor s) nil)))
    (setf (magic-studio--session-view s) view)
    (unless (buffer-live-p (magic-studio--session-browser s))
      (setf (magic-studio--session-browser s)
            (generate-new-buffer (format "*Magic · %s*" (buffer-name))))
      (with-current-buffer (magic-studio--session-browser s)
        (magic-studio-mode)
        (setq magic-studio--session s)))
    (pop-to-buffer-same-window (magic-studio--session-browser s))
    (magic-studio--render id)))

(defun magic-studio-outline () (interactive) (magic-studio-view 'outline))
(defun magic-studio-prompts () (interactive) (magic-studio-view 'prompts))
(defun magic-studio-context () (interactive) (magic-studio-view 'context))
(defun magic-studio-flow () (interactive) (magic-studio-view 'flow))
(defun magic-studio-inference () (interactive) (magic-studio-view 'inference))

(defun magic-studio--store-index (dir)
  (let* ((base (expand-file-name "templates" dir)) ops)
    (when (file-remote-p base) (user-error "Only local stores are supported"))
    (dolist (file (directory-files base t "\\`t_.+" t))
      (when (and (file-directory-p file) (not (file-symlink-p file))
                 (file-regular-p (expand-file-name "structure.jsonl" file)))
        (let ((name (substring (file-name-nondirectory file) 2)))
          (push (list :name name :template name :kind "template" :role "store"
                      :bindings (make-hash-table :test 'equal)
                      :origins (make-hash-table :test 'equal)
                      :parameters (make-hash-table :test 'equal)
                      :transforms (make-hash-table :test 'equal)) ops))))
    (list :operations (sort ops (lambda (a b) (string< (plist-get a :name) (plist-get b :name)))))))

;;;###autoload
(defun magic-studio-store (root)
  "Open all authored templates under ROOT/templates, without a host program."
  (interactive "DMagic program root: ")
  (let ((s (magic-studio--make :root root :index (magic-studio--store-index root))))
    (unless (plist-get (magic-studio--session-index s) :operations)
      (user-error "No templates under %s" root))
    (let ((browser (generate-new-buffer (format "*Magic stores · %s*" (abbreviate-file-name root)))))
      (setf (magic-studio--session-browser s) browser)
      (pop-to-buffer-same-window browser)
      (magic-studio-mode)
      (setq magic-studio--session s)
      (magic-studio-view 'prompts))))

(defun magic-studio-activate ()
  (interactive)
  (let ((button (button-at (point))))
    (if button (button-activate button) (magic-studio-toggle))))

(defun magic-studio-diff ()
  "Compare the literal Text and Hole sequence of any two available templates."
  (interactive)
  (let* ((id (magic-studio--id))
         (options (magic-studio--parts (magic-studio--op id)))
         (dirs (cl-loop for p in options for path = (magic-studio--dir (cadr p))
                        when path collect (cons (concat (car p) " · " (cadr p)) path)))
         (base (or (get-text-property (point) 'magic-directory)
                   (cdr (assoc (completing-read "Base: " dirs nil t) dirs))))
         (other (cdr (assoc (completing-read "Compare to: " dirs nil t) dirs))))
    (unless (and base other) (user-error "No template selected"))
    (magic-studio-compare-templates base other)))

(defun magic-studio-compare-templates (base other)
  "Compare two authored templates BASE and OTHER in memory.
Separate Text from Hole records so a literal placeholder cannot mask a Hole."
  (interactive "DBase template directory: \nDCompare template directory: ")
  (cl-labels ((project (dir)
                (mapconcat (lambda (item)
                             (let ((kind (plist-get item :kind))
                                   (value (plist-get item :value)))
                               (format "%s %s" kind (json-serialize value))))
                           (magic-studio-text-read dir) "\n")))
    (magic-studio-compare-text (project base) (project other)
                               (abbreviate-file-name base) (abbreviate-file-name other))))

(defun magic-studio--component (record role &optional messages)
  (let ((matches (cl-remove-if-not (lambda (item) (equal (plist-get item :role) role))
                                   (plist-get record (if messages :messages :components)))))
    (unless (= (length matches) 1)
      (user-error "Need exactly one retained %s %s" role (if messages "message" "component")))
    (plist-get (car matches) :text)))

(defun magic-studio-compare-reference (&optional messages)
  "Compare current base Text against its retained component.
With a prefix compare a retained materialized message of the same role."
  (interactive "P")
  (magic-studio--check-source)
  (require 'magic-studio-compare)
  (let* ((id (magic-studio--id)) (op (magic-studio--op id))
         (record (or (magic-studio--record id) (user-error "Attach a reference first with H")))
         (dir (magic-studio--choose-part id))
         (part (get-text-property (point) 'magic-part))
         (role (cond
                ((equal part "System") "system")
                ((equal part "User") "user")
                (part (user-error "Compare a base component, not a projected variant or input builder"))
                ((and (equal dir (magic-studio--dir (plist-get op :template)))
                      (equal dir (magic-studio--dir (plist-get op :system))))
                 (user-error "Shared store. Choose an occurrence under System or User"))
                ((equal dir (magic-studio--dir (plist-get op :system))) "system")
                ((equal dir (magic-studio--dir (plist-get op :template))) "user")
                (t (user-error "Place point on a base or system template"))))
         (old (magic-studio--component record role messages))
         (new (magic-studio--preview (magic-studio-text-read dir) (magic-studio--values id))))
    (when (cdr new) (user-error "Missing Text for %s" (string-join (cdr new) ", ")))
    (magic-studio-compare-text old (car new)
      (format "%s · %s %s" (plist-get record :id) role (if messages "message" "component"))
      (format "Current %s template · %s" role (abbreviate-file-name dir)))))

(defun magic-studio--prepared-result (s id index record)
  "Retain a fresh RECORD in S, keeping earlier observations accessible."
  (when (and (buffer-live-p (magic-studio--session-browser s))
             (eq index (magic-studio--session-index s)))
    (with-current-buffer (magic-studio--session-browser s)
      (setf (magic-studio--session-records s)
            (append (magic-studio--session-records s) (list record)))
      (if (and (equal (plist-get record :atom) (plist-get (magic-studio--op id) :name))
               (buffer-live-p (magic-studio--session-source s))
               (= (buffer-chars-modified-tick (magic-studio--session-source s))
                  (magic-studio--session-tick s)))
          (progn
            (puthash id record (magic-studio--session-selected s))
            (magic-studio--render id))
        (message "Source changed. New observation retained, site left unassigned")))))

(defun magic-studio-prepare-draft (&optional tier)
  "Prepare the current unsaved template with the editor's opening inputs.
With a prefix choose the TIER for this preparation."
  (interactive (list (when current-prefix-arg (read-string "Tier for this one call: "))))
  (let* ((s magic-studio--owner)
         (site (car magic-studio--context))
         (index (nth 1 magic-studio--context))
         (dir (nth 2 magic-studio--context))
         (draft (magic-studio-text-draft))
         (values magic-studio-text--values))
    (unless (and index (eq (magic-studio--session-index s) index)
                 (buffer-live-p (magic-studio--session-browser s)))
      (user-error "Reopen the template from the current source reading"))
    (let ((magic-studio--session s))
      (magic-studio-prepare-at-point tier (list site dir draft values)))))

(defun magic-studio-prepare-at-point (&optional tier draft)
  "Freeze a native declaration and the current site inputs. Never evaluate source.
With a prefix supply an explicit TIER for this preparation only.
DRAFT carries a template editor snapshot, including its original site."
  (interactive (list (when current-prefix-arg (read-string "Tier for this one call: "))))
  (magic-studio--check-source)
  (let* ((s (magic-studio--session)) (id (or (car draft) (magic-studio--id)))
         (op (magic-studio--op id))
         (props (plist-get op :parameters)) (raw (gethash "variants" props))
         (variants (when (eq (car-safe raw) 'quote) (cadr raw)))
         (system (gethash "system" props)) (user (gethash "template" props))
         (effective (or tier (gethash "tier" props)))
         (policy (gethash "on-unsupported" props)))
    (unless (and (string-suffix-p ".el" (or (plist-get op :decl-file) ""))
                 (stringp user) (or (null system) (stringp system))
                 (or (null raw) (and (eq (car-safe raw) 'quote) (proper-list-p variants)))
                 (or (null policy) (stringp policy)))
      (user-error "B needs a literal native declaration. Use V for Text or W for a worksheet"))
    (unless (and (stringp effective) (not (string-empty-p effective)))
      (user-error "Tier is computed by host code. Use C-u B to name one explicitly"))
    (let* ((arms (delete-dups (cl-loop for v in variants for a = (plist-get (cdr v) :arm)
                                      when (stringp a) collect a)))
           (arm (when arms
                  (let ((a (completing-read "Arm (empty for base): " arms nil t)))
                    (unless (string-empty-p a) a))))
           (parts (append (delq nil (list user system))
                          (cl-loop for v in variants for a = (plist-get (cdr v) :arm)
                                   when (equal (unless (eq a :null) a) arm)
                                   collect (plist-get (cdr v) :template))))
           (templates (make-hash-table :test 'equal))
           (applied nil)
           (dirs (mapcar (lambda (name)
                           (let ((dir (or (magic-studio--dir name)
                                          (user-error "Unresolved template %s" name))))
                             (let ((nodes (if (and draft (equal dir (nth 1 draft)))
                                              (progn (setq applied t) (nth 2 draft))
                                            (magic-studio-text-read dir))))
                               (puthash name
                                        (magic-template-normalize
                                         (mapcar (lambda (n) (list (cons (plist-get n :kind)
                                                                         (plist-get n :value))))
                                                 nodes))
                                        templates))
                             (expand-file-name "../.." dir)))
                         parts))
           (spec (list :name (intern (plist-get op :name)) :tier effective
                       :system system :template user :on-unsupported policy :variants variants))
           (magic-env (plist-put (copy-sequence magic-env) :template-path (car dirs))))
      (unless (= 1 (length (delete-dups dirs)))
        (user-error "The native loader requires one root for all active templates"))
      (when (and draft (not applied))
        (user-error "Draft is outside this preparation. Check the arm or template root"))
      (let ((item (magic-studio--timed 'prepare
                    (magic-studio-prepare spec (if draft (nth 3 draft) (magic-studio--values id))
                                          :arm arm :templates templates))))
        (magic-studio-inspect-prepared
         item (apply-partially #'magic-studio--prepared-result s id (magic-studio--session-index s)))))))

(autoload 'magic-studio-worksheet "magic-studio-worksheet" nil t)
(declare-function magic-studio-worksheet-from-record "magic-studio-worksheet" (record))

(defun magic-studio-worksheet-here ()
  "Take the current reference into a new worksheet."
  (interactive)
  (require 'magic-studio-worksheet)
  (magic-studio-worksheet-from-record
   (if (derived-mode-p 'magic-studio-history-mode) (magic-studio-history-current)
     (or (magic-studio--record (magic-studio--id)) (user-error "Select a retained call first")))))


(defun magic-studio--describe-node (op node index directory)
  "Locate a physical NODE inside the executable store at DIRECTORY."
  (when (and node index directory)
    (let* ((part (cl-find-if (lambda (item)
                              (equal directory (magic-studio--dir (cadr item))))
                             (magic-studio--reading-parts op)))
           (nodes (plist-get (magic-studio--part part) :nodes))
           (norm (magic-template-normalize
                  (mapcar (lambda (item)
                            (list (cons (plist-get item :kind) (plist-get item :value)))) nodes)))
           (ordinal 0) (offset 0))
      (dolist (item (seq-take nodes index))
        (if (eq (plist-get item :kind) 'hole) (progn (cl-incf ordinal) (setq offset 0))
          (cl-incf offset (length (plist-get item :value)))))
      (concat (format "Executable form   %d Text chunks · %d Hole occurrences\n"
                      (length (magic-template-chunks norm)) (length (magic-template-holes norm)))
              (if (eq (plist-get node :kind) 'hole)
                  (format "Insertion %d  ·  ⟨%s⟩\n" (1+ ordinal) (plist-get node :value))
                (format "Text chunk %d  ·  characters [%d, %d) of %d\n"
                        (1+ ordinal) offset (+ offset (length (plist-get node :value)))
                        (length (aref (magic-template-chunks norm) ordinal))))))))

(defun magic-studio--describe-site (id)
  (let* ((op (magic-studio--op id)) (record (magic-studio--record id))
         (node (get-text-property (point) 'magic-physical))
         (hole (get-text-property (point) 'magic-hole))
         (var (and hole (gethash hole (magic-studio--values id))))
         (dir (get-text-property (point) 'magic-directory))
         (matches (magic-studio--matching (plist-get op :name))))
    (unless op (user-error "No operation resolved here"))
    (concat
     (propertize (plist-get op :name) 'face 'magic-studio-title)
     (when (plist-get op :line) (format "   L%d" (plist-get op :line)))
     "   " (or (plist-get op :function) "declaration")
     (format "\n%s\n" (magic-studio--summary op))
     (when (or (plist-get op :system) (plist-get op :template))
       (format "System  %s    User  %s    Tier  %s    Variants  %d\n"
               (or (plist-get op :system) "—") (or (plist-get op :template) "—")
               (or (plist-get op :tier) "unknown") (length (plist-get op :variants))))
     (when dir
       (let* ((uses (cl-loop for entry in (magic-studio--ops)
                             count (cl-some
                                    (lambda (p) (equal (magic-studio--dir (cadr p)) dir))
                                    (magic-studio--reading-parts entry)))))
         (format "\n%s\nReferenced by %d resolved site(s) in this reading. Saving changes shared source.\n"
                 (abbreviate-file-name dir) uses)))
     (when node
       (format "%s node   %s   ·   ledger line %d   ·   %s\nRevision  %s\n"
               (plist-get node :kind) (or (plist-get node :id) "no ID")
               (plist-get node :ledger-line) (or (plist-get node :encoding) "inline")
               (plist-get node :revision)))
     (magic-studio--describe-node op node (get-text-property (point) 'magic-node-index) dir)
     (when hole
       (format "\n⟨%s⟩   %s\n%s\n%s\n"
               hole (if var (magic-studio--size var) "value unavailable")
               (cond ((assoc hole (magic-studio--overrides id)) "Local input for this site and reference")
                     ((magic-studio--binding op hole))
                     (t "Binding expression unresolved"))
               (or (gethash hole (plist-get op :transforms)) "")))
     (when (plist-get op :result)
       (format "Result  %s    %d possible source uses\n" (plist-get op :result)
               (length (plist-get op :consumers))))
     (format "\n%d matching calls by name    %s\n" (length matches)
             (if record (format "Reference  %s · %s · %s"
                                (plist-get record :id) (plist-get record :status)
                                (or (plist-get record :model) "unknown model"))
               "No reference selected"))
     "\nIn the reading, use p prompts, f flow, i settings, h history or o origin.")))

(defun magic-studio--describe-call (record)
  (concat (propertize (plist-get record :atom) 'face 'magic-studio-title) "   "
          (plist-get record :id) "   " (plist-get record :status) "\n\n"
          (mapconcat (lambda (k) (format "%-18s %s" (substring (symbol-name k) 1)
                                         (magic-studio--fmt (plist-get record k))))
                     '(:tier :arm :binding :variant :model :provider :duration-ms :usage) "\n")
          "\n\nMissing facts are unknown. Times include any recorded waits."))

;;;###autoload
(defun magic-studio-describe-at-point ()
  "Describe this site, Hole, recorded call or unsent preparation in place."
  (interactive)
  (let ((text
         (cond
          ((derived-mode-p 'magic-studio-history-mode)
           (magic-studio--describe-call (magic-studio-history-current)))
          ((derived-mode-p 'magic-studio-prepared-mode)
           (let* ((item magic-studio-prepared--item)
                  (request (magic-studio-prepared--read item)))
             (concat (format "%s · %s · frozen preparation\n\n"
                             (magic-studio-prepared-name item) (magic-studio-prepared-tier item))
                     (mapconcat (lambda (v) (format "%s   %s" (car v) (magic-studio--size (cdr v))))
                                (alist-get 'values request) "\n")
                     "\n\n" (magic-studio--size (magic-studio-prepared-json item))
                     " in the dispatch JSON. Provider token count and cost unknown.")))
          ((derived-mode-p 'magic-studio-mode)
           (magic-studio--check-source) (magic-studio--describe-site (magic-studio--id)))
          ((or magic-studio--session (derived-mode-p 'emacs-lisp-mode 'lisp-interaction-mode))
           (unless magic-studio--session (magic-studio-source-mode 1))
           (magic-studio--check-source)
           (magic-studio--describe-site (magic-studio--source-line)))
          (t (user-error "Use this command on a source site or in a Studio reading")))))
    (with-help-window "*Magic at point*"
      (with-current-buffer standard-output (insert text "\n")))))

(defun magic-studio-note (note)
  "Append NOTE and a small location to the unsaved *Magic notes* buffer.
No prompt, value, response or file path is included automatically."
  (interactive (list (read-string "Development note: " nil 'no-history)))
  (unless (string-blank-p note)
    (let* ((s magic-studio--session)
           (id (and s (if (derived-mode-p 'magic-studio-mode)
                          (magic-studio--id) (magic-studio--source-line))))
           (op (and s (magic-studio--op id)))
           (call (cond ((derived-mode-p 'magic-studio-history-mode) (magic-studio-history-current))
                       (s (magic-studio--record id))))
           (where (or (plist-get op :name) (plist-get call :atom)
                      (and magic-studio-prepared--item
                           (magic-studio-prepared-name magic-studio-prepared--item))))
           (view (if (and s (derived-mode-p 'magic-studio-mode))
                     (magic-studio--session-view s) major-mode))
           (buffer (get-buffer-create "*Magic notes*")))
      (with-current-buffer buffer
        (when (eq major-mode 'fundamental-mode) (text-mode))
        (setq-local buffer-auto-save-file-name nil)
        (goto-char (point-max))
        (insert (format "%s   %s   %s%s%s\n%s\n\n"
                        (format-time-string "%F %R") view (or where "")
                        (if (plist-get op :line) (format " · L%d" (plist-get op :line)) "")
                        (if call (concat " · " (plist-get call :id)) "") note)))
      (message "Added to *Magic notes*. Use C-x C-w there to keep a copy"))))

(defun magic-studio--example (relative)
  (expand-file-name (concat "../examples/" relative) magic-studio--lib))

;;;###autoload
(defun magic-studio-ask (question beg end)
  "Prepare a question about the region or accessible source, including folds.
Open a fresh reading of the included source-reading Atom with two local
inputs.  No application evaluation or model call occurs here."
  (interactive
   (list (read-string "Question about this source: " nil 'no-history)
         (if (use-region-p) (region-beginning) (point-min))
         (if (use-region-p) (region-end) (point-max))))
  (let ((source (buffer-substring-no-properties beg end))
        (file (magic-studio--example "read-magic-source/read-magic-source.el")))
    (when (or (string-blank-p source) (string-blank-p question))
      (user-error "Provide a question and source"))
    (unless (file-readable-p file)
      (user-error "The bundled source-reading example is not installed"))
    (with-current-buffer (magic-studio--open-local-file file)
      (when (buffer-modified-p) (user-error "Save or review the source-reading declaration first")))
    (let ((clone (with-current-buffer (find-buffer-visiting file)
                   (clone-indirect-buffer (generate-new-buffer-name "Source question.el") nil))))
      (pop-to-buffer-same-window clone)
      (setq-local magic-studio--session nil magic-studio--overlays nil magic-studio--display nil)
      ;; This indirect buffer shares an installed example. Edit the primary
      ;; source deliberately via its definition link.
      (setq-local buffer-read-only t)
      (goto-char 1)
      (magic-studio--initialize)
      (magic-studio (file-name-directory file)))
    (unless (and (= 1 (length (magic-studio--ops)))
                 (equal (plist-get (magic-studio--op 0) :name) "read-magic-source"))
      (user-error "The bundled declaration has changed"))
    (puthash (magic-studio--override-key 0)
             (list (cons "question" question) (cons "source" source))
             (magic-studio--session-overrides (magic-studio--session)))
    (magic-studio-prompts)
    (message "Local Text only. TAB expands. x edits. B prepares the actual bundle.")))


(defvar-keymap magic-studio-mode-map
  :doc "Keys for a Magic source reading."
  "!" #'magic-studio-note "." #'magic-studio-describe-at-point
  "B" #'magic-studio-prepare-at-point "C" #'magic-studio-compare-reference
  "W" #'magic-studio-worksheet-here
  "D" #'magic-studio-history-decisions "u" #'magic-studio-uses
  "R" #'magic-studio-reset-visibility
  "b" #'magic-studio-outline "p" #'magic-studio-prompts
  "c" #'magic-studio-context "f" #'magic-studio-flow
  "i" #'magic-studio-inference "h" #'magic-studio-history
  "H" #'magic-studio-attach "n" #'magic-studio-next "P" #'magic-studio-previous
  "j" #'magic-studio-select "g" #'magic-studio-refresh
  "v" #'magic-studio-value "o" #'magic-studio-origin
  "x" #'magic-studio-override "e" #'magic-studio-edit "V" #'magic-studio-preview
  "d" #'magic-studio-diff "t" #'magic-studio-set-root
  "]" #'magic-studio-cycle-record "[" (lambda () (interactive) (magic-studio-cycle-record t))
  "a" #'magic-studio-algorithm "l" #'magic-studio-inline
  "w" #'magic-studio-near "0" #'magic-studio-code
  "s" #'magic-studio-source "M-." #'magic-studio-origin "M-," #'magic-studio-back
  "TAB" #'magic-studio-toggle "RET" #'magic-studio-activate
  "?" #'describe-mode)

(define-derived-mode magic-studio-mode special-mode "Magic Studio"
  "Read Magic source without evaluating it.
. describes this site or Hole. E shows the active environment.
Local +Prompt, +Holes, +Flow, +Code, +Settings and +Result can be
combined independently. R clears local choices. D inspects decisions.
u finds exact occurrences of the region in attached observations.
b outline, p prompts, c context, f flow, i inference, H attach history,
h retrace, [ and ] choose records. TAB folds a section or reveals a Hole.
o follows its origin, v opens the value, x changes temporary Text and
C-u x clears it. e edits the authored document, V previews a render,
B prepares a native invocation. C compares a retained component with now.
W opens a retained call as a worksheet. d compares templates.
n and P step between sites. j selects one.
s visits source, a folds prompts in code, l shows full inline templates,
w shows context windows, 0 removes overlays. g rereads source. C-s searches."
  (setq-local header-line-format
              " Magic    b Outline   p Prompt   c Context   f Flow   i Settings   h History    S Start   ? Help")
  (setq-local truncate-lines nil)
  (setq-local bidi-paragraph-direction 'left-to-right)
  (visual-line-mode 1)
  (setq-local buffer-undo-list t))

(defun magic-studio-cycle-inline ()
  "Cycle the compact, Hole-context, full and plain source projections."
  (interactive)
  (magic-studio-code
   (pcase magic-studio--display ('summary 'near) ('near 'full) ('full nil) (_ 'summary))))

(defun magic-studio-visit-template ()
  "Open the current site's template selection from ordinary host source."
  (interactive)
  (magic-studio-prompts)
  (magic-studio-edit))

(defvar-keymap magic-studio-prefix-map
  "b" #'magic-studio-outline "p" #'magic-studio-prompts "c" #'magic-studio-context
  "f" #'magic-studio-flow "i" #'magic-studio-inference "a" #'magic-studio-algorithm
  "l" #'magic-studio-inline "w" #'magic-studio-near "0" #'magic-studio-code
  "!" #'magic-studio-note "v" #'magic-studio-cycle-inline "t" #'magic-studio-visit-template
  "." #'magic-studio-describe-at-point "?" #'magic-studio-ask
  "m" #'magic-studio "g" #'magic-studio-refresh "z" #'magic-studio-summary)

;;;###autoload
(define-minor-mode magic-studio-source-mode
  "Keep normal host editing and add the C-c m prefix."
  :lighter " Magic"
  :keymap (let ((map (make-sparse-keymap)))
            (define-key map (kbd "C-c m") magic-studio-prefix-map) map)
  (if magic-studio-source-mode
      (progn
        (add-hook 'before-change-functions #'magic-studio--invalidate nil t)
        (unless magic-studio--session (magic-studio--initialize)))
    (remove-hook 'before-change-functions #'magic-studio--invalidate t)
    (magic-studio--clear)))

(defun magic-studio--initialize ()
  (when (file-remote-p default-directory) (user-error "Only local programs are supported"))
  (let ((index (magic-studio-index (current-buffer)))
        (root (locate-dominating-file default-directory "templates")))
    (setq magic-studio--session
          (magic-studio--make :source (current-buffer) :root root :index index
                              :tick (buffer-chars-modified-tick)))))

;;;###autoload
(defun magic-studio (&optional root)
  "Open a reading of the current Emacs Lisp source at point.
With a prefix choose the program root explicitly."
  (interactive (list (and current-prefix-arg (read-directory-name "Program root: "))))
  (if (derived-mode-p 'magic-studio-mode)
      (magic-studio-outline)
    (unless magic-studio-source-mode (magic-studio-source-mode 1))
    (when root
      (let ((current-prefix-arg nil)) (magic-studio-set-root root)))
    (when (/= (magic-studio--session-tick (magic-studio--session)) (buffer-chars-modified-tick))
      (magic-studio-refresh))
    (magic-studio-view 'outline)))

;;;###autoload
(defun magic-studio-open (file &optional root)
  "Visit FILE as a Magic program.  Do not load it."
  (interactive "fMagic source: ")
  (unless (and (not (file-remote-p file)) (file-regular-p file))
    (user-error "Select an existing local source file"))
  (pop-to-buffer-same-window (magic-studio--open-local-file file))
  (magic-studio root))

(autoload 'magic-studio-pair-compare "magic-studio-pair" nil t)
(autoload 'magic-studio-pair-mark "magic-studio-pair" nil t)
(define-key magic-studio-history-mode-map (kbd "!") #'magic-studio-note)
(define-key magic-studio-prepared-mode-map (kbd "!") #'magic-studio-note)
(define-key magic-studio-history-mode-map (kbd "m") #'magic-studio-pair-mark)
(define-key magic-studio-history-mode-map (kbd "=") #'magic-studio-pair-compare)
(define-key magic-studio-history-mode-map (kbd ".") #'magic-studio-describe-at-point)
(define-key magic-studio-prepared-mode-map (kbd ".") #'magic-studio-describe-at-point)
(define-key magic-studio-history-mode-map (kbd "W") #'magic-studio-worksheet-here)
(define-key magic-studio-history-mode-map (kbd "D") #'magic-studio-present-judgment)
(autoload 'magic-repl-use-record "magic-repl" nil t)
(autoload 'magic-repl-use-selection "magic-repl" nil t)
(with-eval-after-load 'magic-studio-decisions
  (keymap-set (symbol-value 'magic-studio-decisions-mode-map) "R" #'magic-repl-use-record))
(with-eval-after-load 'magic-studio-consequences
  (keymap-set (symbol-value 'magic-studio-consequences-mode-map) "R" #'magic-repl-use-selection))
(define-key magic-studio-history-mode-map (kbd "R") #'magic-repl-use-record)
(autoload 'magic-studio-connect "magic-studio-start" nil t)
(autoload 'magic-studio-doctor "magic-studio-start" nil t)
(autoload 'magic-studio-start "magic-studio-start" nil t)
(define-key magic-studio-mode-map (kbd "S") #'magic-studio-start)
(define-key magic-studio-prefix-map (kbd "S") #'magic-studio-start)
(define-key magic-studio-history-mode-map (kbd "S") #'magic-studio-start)
(define-key magic-studio-mode-map (kbd "E") #'magic-studio-doctor)
(define-key magic-studio-prefix-map (kbd "E") #'magic-studio-doctor)
(dolist (command '(magic-explain-key magic-yank magic-draft-local-edit magic-demonstrate-preservation magic-demonstrate-edit magic-cancel-demonstration magic-teach-edit magic-repeat-edit))
  (autoload command "magic-editor" nil t))
(autoload 'magic-investigate-definition "magic-investigation" nil t)
(autoload 'magic-inquiry-show "magic-investigation")
(autoload 'magic-pin-passage "magic-passages" nil t)
(autoload 'magic-fill-from-pins "magic-passages" nil t)
(autoload 'magic-passage-visit "magic-passages" nil t)
(autoload 'magic-investigate-binding "magic-evidence" nil t)
(autoload 'magic-experiment "magic-experiment" nil t)
(autoload 'magic-try-routing "magic-routing" nil t)
(autoload 'magic-editor-do "magic-editor-actions" nil t)
(autoload 'magic-editor-do-checked "magic-editor-actions" nil t)
(autoload 'magic-editor-withdraw "magic-editor-actions" nil t)
(autoload 'magic-editor-visit "magic-editor-actions" nil t)
(autoload 'magic-organize-files "magic-filing" nil t)
(autoload 'magic-filing-example "magic-filing" nil t)
(autoload 'magic-filing-visit-related "magic-filing" nil t)
(autoload 'magic-filing-name-row "magic-filing" nil t)
(autoload 'magic-filing-show "magic-filing" nil t)
(require 'magic-studio-keys)
(dolist (command '(magic-macro-studio magic-teach-mode magic-macro-keys-mode magic-macro-example))
  (autoload command "magic-macro-studio" nil t))
(dolist (command '(magic-macro-register magic-macro-rehearse-selected))
  (autoload command "magic-macros" nil t))
(dolist (command '(magic-observe-command magic-keep-correction magic-abandon-correction
                    magic-revise-command magic-synthesize-edit))
  (autoload command "magic-corrections" nil t))
(dolist (command '(magic-introduce-name magic-proofread magic-proof-clear magic-proof-detail magic-proof-lens
                    magic-property-occur magic-next magic-previous magic-mark magic-count
                    magic-hide magic-unhide magic-narrow-to
                    magic-check-style magic-scan-buffer magic-order-by-role magic-style-changes))
  (autoload command "magic-proof" nil t))
(autoload 'magic-compose-context "magic-reading" nil t)
(autoload 'magic-request-selection "magic-occur")
(autoload 'magic-occur "magic-occur" nil t)
(autoload 'magic-occur-results "magic-occur")
(autoload 'magic-buffer-paragraphs "magic-occur")
(dolist (command '(magic-dired-mark-matching magic-dired-find-file magic-org-tag
                    magic-magit-focus magic-rewrite-region magic-highlight-sections
                    magic-clear-highlights))
  (autoload command "magic-emacs" nil t))
(autoload 'magic-repl "magic-repl" nil t)
(autoload 'magic-repl-here "magic-repl" nil t)
(autoload 'magic-repl-lisp "magic-repl" nil t)
(autoload 'magic-shelf "magic-shelf" nil t)
(autoload 'magic-studio-formula "magic-studio-formula" nil t)
(with-eval-after-load 'magic-studio-consequences
  (keymap-set (symbol-value 'magic-studio-consequences-mode-map) "e" #'magic-studio-formula))
(define-key magic-studio-prefix-map (kbd "r") #'magic-repl-here)
(define-key magic-studio-mode-map (kbd "r") #'magic-repl)
(autoload 'magic-repl-choose "magic-repl" nil t)
(autoload 'magic-repl-from-lisp "magic-repl" nil t)
(autoload 'magic-doom-mode "magic-doom" nil t)
(provide 'magic-studio)
(require 'magic-studio-actions)
(magic-studio-actions-install)
(when (and (featurep 'doom) (not (boundp 'magic-doom-mode)))
  (magic-doom-mode 1))
;;; magic-studio.el ends here
