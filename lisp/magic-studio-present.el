;;; magic-studio-present.el --- Read an outcome before opening its trace -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; One compact, derived reading. The retained evidence is never mutated.
;; A presentation policy is a suggested calculation, not a reconstruction
;; of the caller. Exact requests, timings and responses remain in History.
;;; Code:
(require 'magic-studio-history)
(require 'magic-studio-decisions)
(require 'magic-studio-consequences)
(require 'button)
(require 'seq)

(defface magic-reading-title '((t :inherit font-lock-function-name-face :weight bold :height 1.15))
  "Heading of an investigation." :group 'tools)
(defface magic-reading-key '((t :inherit font-lock-keyword-face :weight bold))
  "Actionable part of a reading." :group 'tools)
(defvar magic-studio-present-policies
  '((("inspect" "qualify" "revise" "unchanged") "Review" ("qualify" "revise")))
  "Suggested rankings by exact choice vocabulary, not application name.
Each entry contains sorted labels, a heading, and labels to aggregate.
Set to nil for the unmodified winners. No selection policy is inferred.")
(defvar-local magic-studio-present--cache nil)
(defvar-local magic-studio-present--expanded nil)
(defvar-local magic-studio-present--all nil)
(defvar-local magic-studio-present--focus nil)
(defvar-local magic-studio-present--width nil)

(defun magic-studio-present--plain-label (value)
  (if (stringp value)
      (replace-regexp-in-string "\\*\\([^*\n]+\\)\\*" "\\1"
        (replace-regexp-in-string "\\*\\*\\([^*\n]+\\)\\*\\*" "\\1"
          (replace-regexp-in-string "\\`#+[ \t]*" "" value)))
    value))

(defun magic-studio-present--resize (window)
  "Reflow the summary only after its displayed width actually changes."
  (when (window-live-p window)
    (with-current-buffer (window-buffer window)
      (when (and (derived-mode-p 'magic-studio-history-mode)
                 (null magic-studio-history--view) magic-studio-history--visible
                 (not (equal magic-studio-present--width (window-body-width window))))
        (let ((magic-studio-present--focus
               (or (plist-get (get-text-property (point) 'magic-judgment) :key)
                   magic-studio-present--focus)))
          (magic-studio-history--render))))))

(defun magic-studio-present--short (value &optional width)
  (if (stringp value)
      (let* ((n (or width 72))
             (s (substring-no-properties value 0 (min (length value) (* 3 n)))))
        (truncate-string-to-width
         (string-trim (replace-regexp-in-string "[[:space:]\n\r\t]+" " " s)) n nil nil "…"))
    ""))

(defun magic-studio-present--question (q)
  (let ((text (gethash "instructions" q)))
    (when (stringp text)
      (if (string-match "\\(?:Topic\\|Request\\|Question\\)[ \t]*:[ \t\n]*\\([^\n]+\\)\\s-*\\'" text)
          (match-string 1 text)
        (magic-studio-present--short text 126)))))

(defun magic-studio-present--member (object key)
  "Follow a direct key or a unique member of one nested collection."
  (when (and (hash-table-p object) key)
    (or (gethash key object)
        (let ((hits (cl-loop for group being the hash-values of object
                             when (and (hash-table-p group) (gethash key group))
                             collect (gethash key group))))
          (when (= 1 (length hits)) (car hits))))))

(defun magic-studio-present--describe (evidence id &optional fallback)
  (let* ((member (magic-studio-present--member evidence id))
         (text (if (stringp member) member (magic-studio-history--get member "text")))
         (label (or (magic-studio-history--get member "label")
                    (magic-studio-history--get member "section")
                    (magic-studio-history--get member "title")
                    fallback
                    (and text (car (split-string (substring text 0 (min (length text) 132)) "\n" t)))))
         (path (magic-studio-history--get member "path"))
         (line (magic-studio-history--get member "first")))
    (list :name (if (stringp label)
                    (replace-regexp-in-string "\\`#+[ \t]*" "" (magic-studio-present--short label 82))
                  id)
          :location (when (stringp path)
                      (concat (file-name-nondirectory path) (if (integerp line) (format " L%d" line) "")))
          :excerpt (when (stringp text) (magic-studio-present--short text 360)))))

(defun magic-studio-present--paired (record collection evidence keys)
  "Associate two groups only when evidence and candidate IDs agree.
The criteria still need to be read independently."
  (when (and (= (length collection) 2) (stringp evidence) (hash-table-p keys))
    (let ((other (if (eq record (aref collection 0)) (aref collection 1) (aref collection 0))))
      (when (not (eq record other))
        (with-temp-buffer
          (setq magic-studio-decisions--record other)
          (when (equal evidence (magic-studio-decisions--text "evidence" "user"))
            (magic-studio-decisions--decode)
            (when (and (not magic-studio-decisions--problem)
                       (= (length magic-studio-decisions--ids) (hash-table-count keys))
                       (cl-every (lambda (k)
                                   (and (gethash k keys)
                                        (equal "noul" (gethash "type" (gethash k magic-studio-decisions--questions)))))
                                 magic-studio-decisions--ids))
              (cons other magic-studio-decisions--batch))))))))

(defun magic-studio-present--choice (id q a evidence pair)
  (let* ((winner (gethash "choice" a))
         (criteria (gethash "criteria" q))
         (rows (cl-loop for (label . desc) in (magic-studio-decisions--options q)
                        collect (append
                                 (list :id id :key label :choice label :winner (equal label winner)
                                       :score (gethash label (gethash "probabilities" a))
                                       :secondary (when (and pair (gethash label evidence))
                                                    (magic-decision-noul (cdr pair) label)))
                                 (magic-studio-present--describe evidence label desc)))))
    (list :kind 'choice :title (magic-studio-present--question q) :paired (car pair)
          :subjects (when (hash-table-p evidence)
                      (cl-count-if (lambda (r) (gethash (plist-get r :key) evidence)) rows))
          :subtitle (format "Selected   %s" (magic-studio-present--plain-label
                                              (magic-studio-present--short (gethash winner criteria))))
          :columns (if pair '("Choice" "Independent") '("Choice"))
          :rows (cl-stable-sort rows #'> :key (lambda (r) (plist-get r :score))))))

(defun magic-studio-present--group (ids questions batch evidence)
  (let* ((first (gethash (car ids) questions))
         (signature (magic-studio-consequences--signature first))
         (policy (and (consp signature)
                      (assoc (mapcar #'car signature) magic-studio-present-policies)))
         (predicate (eq signature 'noul))
         (group (if (or predicate policy)
                    (cl-remove-if-not (lambda (key)
                                        (equal signature (magic-studio-consequences--signature
                                                          (gethash key questions)))) ids)
                  ids))
         (rows
          (cl-loop for id in group
                   for q = (gethash id questions)
                   for a = (magic-decision-answer batch id)
                   for winner = (gethash "choice" a)
                   for mass = (gethash "probabilities" a)
                   for score = (cond (policy (cl-loop for label in (nth 2 policy) sum (gethash label mass)))
                                     (winner (gethash winner mass))
                                     (t (or (gethash "noul" a) (gethash "score" a))))
                   collect (append (list :id id :key id :score score :verdict winner
                                         :kind (gethash "type" a)
                                         :instruction (magic-studio-present--question q))
                                   (magic-studio-present--describe
                                    evidence id (unless (magic-studio-present--member evidence id)
                                                  (magic-studio-present--question q)))))))
    (when (and (or predicate policy) (cl-every (lambda (r) (numberp (plist-get r :score))) rows))
      (setq rows (cl-stable-sort rows #'> :key (lambda (r) (plist-get r :score)))))
    (list :kind 'group :policy policy
          :title (cond (policy (concat (cadr policy) " priorities"))
                       (predicate (or (magic-studio-present--question first) "Independent assessments"))
                       (t "Recorded judgments"))
          :subtitle (cond (policy (format "Local ranking by P(%s)    ·    recorded verdicts unchanged"
                                          (string-join (nth 2 policy) " or ")))
                          (predicate "Independent assessments    ·    ranked by P(true)")
                          (t "Individual answers    ·    in request order"))
          :extra (- (length ids) (length rows))
          :columns (cond (policy (list (cadr policy) "Verdict"))
                         (predicate '("P(true)")) (t '("Result" "Verdict")))
          :rows rows)))

(defun magic-studio-present--result (record collection)
  "Decode a supported group only on first visit, with bounded preview work."
  (with-temp-buffer
    (setq magic-studio-decisions--record record)
    (let ((wire (magic-studio-decisions--text "questions" "system"))
          (answer (plist-get record :text)))
      (when (and (stringp wire) (stringp answer)
                 (< (length wire) 200000) (< (length answer) 200000)
                 (string-match-p "\\`[ \t\n\r]*{" wire))
        (magic-studio-decisions--decode)
        (unless magic-studio-decisions--problem
          (let* ((batch magic-studio-decisions--batch)
                 (ids magic-studio-decisions--ids)
                 (q (gethash (car ids) magic-studio-decisions--questions))
                 (text magic-studio-decisions--evidence)
                 (evidence (and (stringp text) (< (length text) 240000)
                                (condition-case nil (json-parse-string text) (json-error nil)))))
            (if (and (null (cdr ids)) (equal (gethash "type" q) "choice"))
                (magic-studio-present--choice
                 (car ids) q (magic-decision-answer batch (car ids)) evidence
                 (magic-studio-present--paired record collection text evidence))
              (magic-studio-present--group ids magic-studio-decisions--questions batch evidence))))))))

(defun magic-studio-present--summary (record)
  (unless magic-studio-present--cache (setq magic-studio-present--cache (make-hash-table :test 'eq)))
  (let ((cached (gethash record magic-studio-present--cache)))
    (if cached (cdr cached)
      (let ((result (magic-studio-history--time "summarize one observation"
                      (condition-case nil
                          (magic-studio-present--result record magic-studio-history--visible)
                        (error nil)))))
        (when (>= (hash-table-count magic-studio-present--cache) 32)
          (clrhash magic-studio-present--cache))
        (puthash record (cons t result) magic-studio-present--cache)
        result))))

(defun magic-studio-present--number (x)
  (if (numberp x) (format "%.2f%%" (* 100 x)) "—"))

(defun magic-studio-present--accounting (record)
  (let* ((usage (plist-get record :usage)) (input (magic-studio-history--get usage "input_tokens"))
         (cost (magic-studio-history--get usage "cost_usd"))
         (runtime (or (plist-get record :provider-ms) (plist-get record :duration-ms)))
         (kind (cond ((plist-get record :provider-ms) "provider")
                     ((magic-studio-history--get (plist-get record :call) "duration_ms") "call")
                     (t "receipt"))))
    (insert (propertize
             (string-join
              (delq nil (list (or (plist-get record :model) (plist-get record :tier))
                              (when (numberp input) (format "%d input tokens" input))
                              (when (numberp runtime) (format "%.0f ms %s" runtime kind))
                              (when (numberp cost) (format "$%.7f" cost)))) "   ·   ")
             'face 'shadow) "\n")))


(defun magic-studio-present--line (row columns width)
  (let* ((score (plist-get row :score))
         (winner (plist-get row :winner))
         (key (plist-get row :key))
         (item (plist-get row :name))
         (loc (plist-get row :location))
         (title (concat (if (or (not item) (equal key item)) key
                          (if (plist-get row :choice) item (concat key "   " item)))
                        (if loc (concat "  ·  " loc) "")))
         (bar (>= width 88))
         (w (max 10 (- width (if (cdr columns) 31 16) (if bar 12 0))))
         (start (point)))
    (insert (propertize (if winner "  ★ " "    ") 'face 'success)
            (propertize (truncate-string-to-width (magic-studio-present--plain-label title) w nil ?\s "…")
                        'face (if winner 'bold 'default))
            (if (not bar) ""
              (if (or (not (numberp score)) (equal (plist-get row :kind) "score")) "            "
                (let ((n (max 0 (min 10 (round (* 10 score))))))
                  (concat " " (propertize (make-string n ?━) 'face 'magic-reading-key)
                          (propertize (make-string (- 10 n) ?─) 'face 'shadow) " "))))
            (propertize (format " %9s" (if (equal (plist-get row :kind) "score")
                                            (format "%s" score) (magic-studio-present--number score)))
                        'face 'magic-reading-key))
    (when (cdr columns)
      (insert (format "  %12s" (or (plist-get row :verdict)
                                    (magic-studio-present--number (plist-get row :secondary))))))
    (insert "\n")
    (when (member key magic-studio-present--expanded)
      (dolist (field '(:location :excerpt :instruction))
        (when-let ((v (plist-get row field)))
          (insert "    " (propertize v 'face (if (eq field :excerpt) 'default 'shadow)) "\n")))
      (unless (or (plist-get row :location) (plist-get row :excerpt) (plist-get row :instruction))
        (insert (format "    %s    raw value %s\n" key score))))
    (add-text-properties start (point)
                         (list 'magic-judgment row 'mouse-face 'highlight
                               'help-echo "TAB excerpt   RET inspect judgment   c reconsider selection"))
    start))

(defun magic-studio-present--table (result width)
  (let* ((rows (plist-get result :rows)) (columns (plist-get result :columns))
         (w (max 10 (- width (if (cdr columns) 31 16))))
         (extra (plist-get result :extra))
         (limit (if magic-studio-present--all (length rows) (min 8 (length rows))))
         (focus nil))
    (insert "\n" (propertize (or (plist-get result :subtitle) "") 'face 'bold) "\n")
    (when (plist-get result :paired)
      (insert (propertize "Identical evidence    ·    two distinct questions\n" 'face 'shadow)))
    (insert "\n" (propertize
                   (concat "    " (truncate-string-to-width (format "%d %s" (length rows)
                                              (if (eq (plist-get result :kind) 'choice)
                                                  "alternatives" "judgments")) w nil ?\s)
                           (format " %9s" (car columns))
                           (if (cdr columns) (format "  %12s" (cadr columns)) "") "\n")
                   'face 'shadow))
    (dolist (row (seq-take rows limit))
      (let ((pos (magic-studio-present--line row columns width)))
        (when (equal (plist-get row :key) magic-studio-present--focus) (setq focus pos))))
    (when (> (length rows) 8)
      (let ((start (point)))
        (insert (propertize
                 (if magic-studio-present--all "    ▾ Show first eight\n"
                   (format "    ▸ %d more   TAB to expand\n" (- (length rows) limit)))
                 'face 'link))
        (put-text-property start (point) 'magic-more t)))
    (when (and (numberp extra) (> extra 0))
      (insert (propertize (format "    %d other questions    D then j to choose\n" extra)
                          'face 'shadow)))
    (when-let* ((winner (cl-find-if (lambda (r) (plist-get r :winner)) rows))
                (excerpt (plist-get winner :excerpt)))
      (unless (member (plist-get winner :key) magic-studio-present--expanded)
        (insert "\n" (propertize "Selected passage\n" 'face 'bold)
                (magic-studio-present--short (magic-studio-present--plain-label excerpt) (* 2 width)) "\n")))
    focus))

(defun magic-studio-present--plain (record width)
  (let ((text (plist-get record :text)) (error-text (plist-get record :error))
        (rc (plist-get record :receipt)))
    (when (eq t (magic-studio-history--get rc "outcome_unknown"))
      (insert (propertize "\nProvider outcome unknown\n" 'face 'warning)))
    (when (eq (plist-get record :provider-entered) :false)
      (insert "\nStopped locally before provider handoff.\n"))
    (when error-text
      (insert "\n" (propertize (magic-studio-present--short (magic-studio-history--format error-text)
                                                           (* width 2)) 'face 'error) "\n"))
    (cond
     ((null text) (insert (propertize "\nNo response Text retained.\n" 'face 'shadow)))
     ((and (string-match-p "\\`[ \n\t\r]*\\(?:{\\|\\[\\)" (substring text 0 (min 80 (length text))))
           (not (string-empty-p text)))
      (let* ((json (when (< (length text) 180000)
                     (condition-case nil (json-parse-string text) (json-error nil))))
             (answer (magic-studio-history--get json "answer")))
        (insert "\n")
        (when (stringp answer) (insert (magic-studio-present--short answer (* width 5)) "\n\n"))
        (insert (propertize
                 (cond ((hash-table-p json)
                        (format "Structured response   ·   %d fields\n%s"
                                (hash-table-count json)
                                (magic-studio-present--short
                                 (string-join (seq-take (hash-table-keys json) 12) "  ·  ") width)))
                       ((vectorp json) (format "Structured response   ·   %d items" (length json)))
                       (t (format "Response   ·   %d characters" (length text))))
                 'face 'bold) "\n")))
     (t (insert "\n" (substring text 0 (min (* width 8) (length text)))
                (if (> (length text) (* width 8)) "…" "") "\n")))
    (when (hash-table-p (plist-get record :values))
      (let ((keys (hash-table-keys (plist-get record :values))))
        (when keys
          (insert (propertize "\nSupplied Text\n" 'face 'bold))
          (dolist (key (seq-take (sort keys #'string<) 8))
            (let ((name key) (value (gethash key (plist-get record :values))))
              (insert "  ")
              (insert-text-button (magic-studio-present--short key 38)
                                  'follow-link t 'action (lambda (_) (magic-studio-value-open name value)))
              (insert (propertize (format "    %d characters\n" (length value)) 'face 'shadow)))))))))

(defun magic-studio-present-render (record)
  "Render only the useful portion of RECORD. Keep technical data lazy."
  (let* ((result (magic-studio-present--summary record))
         (status (plist-get record :status))
         (available (window-body-width (get-buffer-window (current-buffer))))
         (width (max 42 (min 108 (- available 3))))
         (title (or (plist-get result :title) (plist-get record :atom)))
         position)
    (setq magic-studio-present--width available)
    (add-hook 'window-size-change-functions #'magic-studio-present--resize nil t)
    (insert (propertize (if (string-empty-p title) (plist-get record :atom)
                          (concat (upcase (substring title 0 1)) (substring title 1)))
                        'face 'magic-reading-title) "\n")
    (insert (propertize (format "%s   ·   %s of %s   ·   %s"
                                (cond ((and (plist-get result :subjects) (> (plist-get result :subjects) 0))
                                       (format "Choice   ·   %d evidence items" (plist-get result :subjects)))
                                      (result "Recorded judgments")
                                      (t (plist-get record :atom)))
                                (1+ magic-studio-history--index) (length magic-studio-history--visible)
                                status)
                        'face (if (member status '("ok" "unknown")) 'shadow 'warning))
            (if (string-empty-p magic-studio-history--filter) ""
              (format "   ·   %s" magic-studio-history--filter)) "\n")
    (if result (setq position (magic-studio-present--table result width))
      (magic-studio-present--plain record width))
    (insert "\n")
    (magic-studio-present--accounting record)
    (insert "\n")
    (dolist (entry (append (when result '(("D  Answers" . magic-studio-present-judgment)
                                          ("c  Try a policy" . magic-studio-present-policy)))
                           (when (plist-get record :text) '(("v  Full value" . magic-studio-present-value)))
                           '(("T  Technical detail" . magic-studio-history-technical))))
      (let ((cmd (cdr entry)))
        (insert-text-button (car entry) 'follow-link t 'action (lambda (_) (call-interactively cmd)))
        (insert "    ")))
    (insert "\n")
    (goto-char (or position (point-min)))))

(defun magic-studio-present-judgment ()
  "Inspect the exact question or option at point, preserving selection."
  (interactive)
  (let ((row (get-text-property (point) 'magic-judgment)))
    (magic-studio-decisions-open (magic-studio-history-current) magic-studio-history--visible)
    (when (and row (not magic-studio-decisions--problem))
      (setq magic-studio-decisions--id (plist-get row :id))
      (magic-studio-decisions--render (plist-get row :choice)))))

(defun magic-studio-present-policy ()
  "Open an editable calculation on the current group or paired predicates."
  (interactive)
  (let* ((record (magic-studio-history-current))
         (result (magic-studio-present--summary record))
         (pair (plist-get result :paired))
         (row (get-text-property (point) 'magic-judgment))
         (id (if pair (plist-get row :key) (plist-get row :id)))
         (policy (plist-get result :policy)))
    (unless result (user-error "No supported Decision group. Try D for individual answers"))
    (magic-studio-decisions-open (or pair record) magic-studio-history--visible)
    (when (member id magic-studio-decisions--ids)
      (setq magic-studio-decisions--id id)
      (magic-studio-decisions--render))
    (magic-studio-consequences)
    (when policy
      (magic-studio-consequences-labels (nth 2 policy))
      (magic-studio-consequences-pin))))

(defun magic-studio-present-value ()
  (interactive)
  (let ((text (plist-get (magic-studio-history-current) :text)))
    (unless text (user-error "No retained answer Text"))
    (magic-studio-value-open "Response" text)))

(defun magic-studio-present-toggle ()
  "Show or hide the current passage or the remaining alternatives."
  (interactive)
  (let* ((row (get-text-property (point) 'magic-judgment))
         (key (plist-get row :key))
         (more (get-text-property (point) 'magic-more)))
    (cond
     (more (setq magic-studio-present--all (not magic-studio-present--all)
                 magic-studio-present--focus nil))
     (row (setq magic-studio-present--focus key)
          (if (member key magic-studio-present--expanded)
              (setq magic-studio-present--expanded (delete key magic-studio-present--expanded))
            (push key magic-studio-present--expanded)))
     (t (user-error "Move to a judgment or expansion row")))
    (magic-studio-history--render)
    (when more (goto-char (or (text-property-any (point-min) (point-max) 'magic-more t) 1)))))

(defun magic-studio-present-enter ()
  (interactive)
  (cond ((button-at (point)) (push-button))
        ((get-text-property (point) 'magic-more) (magic-studio-present-toggle))
        ((magic-studio-present--summary (magic-studio-history-current))
         (magic-studio-present-judgment))
        (t (magic-studio-present-value))))

(provide 'magic-studio-present)
;;; magic-studio-present.el ends here
