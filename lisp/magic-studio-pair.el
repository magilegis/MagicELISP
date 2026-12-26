;;; magic-studio-pair.el --- Compare two observed Magic calls -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

(require 'button)
(require 'magic-studio-history)
(require 'magic-studio-compare)

(defvar-local magic-studio-pair--baseline nil)
(defvar-local magic-studio-pair--ids nil)

(defun magic-studio-pair--current ()
  (unless (derived-mode-p 'magic-studio-history-mode)
    (user-error "Mark and select calls in a Magic history buffer"))
  (magic-studio-history-current))

(defun magic-studio-pair-mark ()
  "Mark the displayed call as this history buffer's comparison baseline."
  (interactive)
  (setq magic-studio-pair--baseline (magic-studio-pair--current))
  (let ((label (format " Baseline   %s   %s   ·   = compare   m replace"
                       (plist-get magic-studio-pair--baseline :atom)
                       (plist-get magic-studio-pair--baseline :id))))
    (setq-local header-line-format (replace-regexp-in-string "%" "%%" label t t))
    (message "%s" label))
  magic-studio-pair--baseline)

(defun magic-studio-pair-compare ()
  "Compare the marked call with the currently displayed call."
  (interactive)
  (unless magic-studio-pair--baseline (user-error "Mark a baseline with m first"))
  (magic-studio-pair-open magic-studio-pair--baseline (magic-studio-pair--current)))

(defun magic-studio-pair-quit ()
  "Discard this in-memory view and go back."
  (interactive)
  (quit-window t))

(defvar-keymap magic-studio-pair-mode-map
  "q" #'magic-studio-pair-quit
  "TAB" #'forward-button
  "<backtab>" #'backward-button
  "RET" #'push-button)

(define-derived-mode magic-studio-pair-mode special-mode "Magic Pair"
  "Inspect individual calls.  Activate a Text label for exact comparison."
  (setq-local buffer-auto-save-file-name nil buffer-offer-save nil
              bidi-paragraph-direction 'left-to-right
              header-line-format " A baseline   B selected   TAB fields   RET inspect Text   q back")
  (visual-line-mode 1)
  (buffer-disable-undo))

(defun magic-studio-pair--inspect (label a b ids)
  (let ((left (format "A · %s · %s" label (car ids)))
        (right (format "B · %s · %s" label (cdr ids))))
    (if (and (stringp a) (stringp b))
        (magic-studio-compare-text a b left right)
      ;; Never substitute an empty string for a missing retained field.
      (magic-studio-compare--time "pair-single-text"
        (let ((view (generate-new-buffer "*Magic retained Text*")))
          (with-current-buffer view
            (insert (substring-no-properties (or a b)))
            (goto-char (point-min))
            (magic-studio-pair-mode)
            (setq header-line-format
                  (concat " " (replace-regexp-in-string "%" "%%" (if a left right) t t)
                          "   ·   other side unavailable   q back"))
            (set-buffer-modified-p nil))
          (pop-to-buffer-same-window view))))))

(defun magic-studio-pair--display (value text)
  (cond ((null value) "unavailable")
        ((eq value :null) "null")
        (text (if (string-empty-p value) "empty Text" (format "%d chars" (length value))))
        (t (json-serialize value))))

(defun magic-studio-pair--equal (a b)
  "Compare retained JSON by value, independent of object member order."
  (cond ((and (hash-table-p a) (hash-table-p b))
         (and (= (hash-table-count a) (hash-table-count b))
              (cl-every (lambda (k)
                          (magic-studio-pair--equal (gethash k a) (gethash k b :missing)))
                        (hash-table-keys a))))
        ((and (vectorp a) (vectorp b))
         (and (= (length a) (length b)) (cl-every #'magic-studio-pair--equal a b)))
        (t (equal a b))))

(defun magic-studio-pair--field (label a b &optional text)
  (let* ((ids magic-studio-pair--ids)
         (unknown (or (memq a '(nil :null)) (memq b '(nil :null))))
         (same (and (not unknown) (magic-studio-pair--equal a b))))
    (insert (cond (unknown (propertize "?  " 'face 'shadow))
                  (same (propertize "=  " 'face 'shadow))
                  (t (propertize "≠  " 'face 'warning))))
    (if (and text (or (stringp a) (stringp b)))
        (insert-text-button label 'follow-link t 'magic-pair-field label
                            'help-echo "Inspect exact retained Text"
                            'action (lambda (_) (magic-studio-pair--inspect label a b ids)))
      (insert label))
    (insert (make-string (max 2 (- 25 (string-width label))) ?\s)
            (magic-studio-pair--display a text))
    (unless same (insert "    →    " (magic-studio-pair--display b text)))
    (insert "\n")))

(defun magic-studio-pair--heading (label)
  (insert "\n" (propertize label 'face 'font-lock-function-name-face) "\n"))

(defun magic-studio-pair--map (a b &optional text required)
  (magic-studio-pair--field "Fields" (and a (hash-table-count a)) (and b (hash-table-count b)))
  (dolist (k (sort (delete-dups (append required (and a (hash-table-keys a))
                                        (and b (hash-table-keys b)))) #'string<))
    (magic-studio-pair--field k (and a (gethash k a)) (and b (gethash k b)) text)))

(defun magic-studio-pair--values (r)
  (let ((v (plist-get r :values)))
    (and (hash-table-p v)
         (or (> (hash-table-count v) 0)
             (hash-table-p (magic-studio-history--get (plist-get r :bundle) "values"))
             (plist-get r :example))
         v)))

(defun magic-studio-pair--arm (r)
  (or (plist-get r :arm)
      (cl-loop for key in '(:call :bundle :raw)
               for source = (plist-get r key)
               when (and (hash-table-p source) (eq :null (gethash "arm" source)))
               return "unarmed (explicit null)")))

(defun magic-studio-pair--parts (r field)
  "Keep each role occurrence distinct, even with repeated roles."
  (let ((seen (make-hash-table :test 'equal)) entries)
    (dolist (part (plist-get r field))
      (let* ((role (plist-get part :role))
             (n (1+ (gethash role seen 0))))
        (puthash role n seen)
        (push (cons (format "%s #%d" role n) (plist-get part :text)) entries)))
    (nreverse entries)))

(defun magic-studio-pair--part-count (r field)
  (let ((items (plist-get r field))
        (raw (if (eq field :components)
                 (magic-studio-history--get (plist-get r :bundle) "components")
               (magic-studio-history--get (plist-get r :receipt) "materialization" "messages"))))
    (cond (items (length items))
          ((and (vectorp raw) (zerop (length raw))) 0))))

(defun magic-studio-pair--inputs (left right field title)
  (magic-studio-pair--heading title)
  (let* ((a (magic-studio-pair--parts left field)) (b (magic-studio-pair--parts right field))
         (origin (if (eq field :components) :component-origin :message-origin)))
    (when (or (plist-get left origin) (plist-get right origin))
      (magic-studio-pair--field "Origin" (plist-get left origin) (plist-get right origin)))
    (magic-studio-pair--field "Text count" (magic-studio-pair--part-count left field)
                              (magic-studio-pair--part-count right field))
    (when (or a b)
      (magic-studio-pair--field "Role order" (and a (vconcat (mapcar #'car a)))
                                (and b (vconcat (mapcar #'car b)))))
    (dolist (name (delete-dups (append (mapcar #'car a) (mapcar #'car b))))
      (magic-studio-pair--field (concat title " · " name)
                                (cdr (assoc name a)) (cdr (assoc name b)) t))))

(defun magic-studio-pair--generation-origin (r)
  (when-let ((settings (plist-get r :generation)))
    (cl-loop for (label key . path) in
             '(("Materialization" :receipt "materialization" "generation")
               ("Receipt" :receipt "generation") ("Payload" :raw "payload" "generation")
               ("Application" :receipt "application_generation")
               ("Request" :bundle "generation") ("Call" :call "generation"))
             when (eq settings (apply #'magic-studio-history--get (plist-get r key) path))
             return label)))

(defun magic-studio-pair--decoded (record)
  "Read JSON objects and arrays as Emacs values without altering the Text."
  (when-let ((text (plist-get record :text)))
    (when (string-match-p "\\`[ \t\r\n]*[{[]" text)
      (condition-case nil (json-parse-string text) (json-error nil)))))

(defun magic-studio-pair--render (a b)
  (magic-studio-compare--time "pair-overview"
    (insert (propertize "Two calls" 'face 'bold)
            "    = same    ≠ changed    ? incomplete    A → B\n")
    (cl-loop for r in (list a b) for label in '("A" "B") do
             (insert "\n" (propertize label 'face 'bold) "  " (plist-get r :atom)
                     "   " (plist-get r :id) "\n")
             (when (plist-get r :file)
               (insert (propertize (format "   %s  line %s\n" (plist-get r :file)
                                           (or (plist-get r :line) "unavailable")) 'face 'shadow))))
    (magic-studio-pair--heading "Request and selection")
    (magic-studio-pair--field "Requested arm" (magic-studio-pair--arm a) (magic-studio-pair--arm b))
    (pcase-dolist (`(,title ,key) '(("Requested tier" :tier) ("Selected tier" :selected-tier)
                                   ("Selected variant" :variant) ("Declared arm" :variant-arm)
                                   ("Selected arm" :selected-arm) ("Binding" :binding)
                                   ("Provider" :provider) ("Model" :model)
                                   ("Resolved model" :resolved-model) ("Outcome" :status)
                                   ("Terminal phase" :phase)
                                   ("Budget charged" :budget-charged)
                                   ("Provider entered" :provider-entered)
                                   ("Error" :error)))
      (magic-studio-pair--field title (plist-get a key) (plist-get b key)))
    (magic-studio-pair--field "Outcome unknown" (magic-studio-history--get (plist-get a :receipt) "outcome_unknown")
                              (magic-studio-history--get (plist-get b :receipt) "outcome_unknown"))
    (magic-studio-pair--field "Raw answer" (plist-get a :text) (plist-get b :text) t)
    (let ((x (magic-studio-pair--decoded a)) (y (magic-studio-pair--decoded b)))
      (when (and x y)
        (insert (if (magic-studio-pair--equal x y) "=  " "≠  ")
                "Parsed answer JSON       Emacs values · object order ignored\n")))
    (magic-studio-pair--inputs a b :components "Components")
    (magic-studio-pair--inputs a b :messages "Messages")
    (magic-studio-pair--heading "Named Text values")
    (magic-studio-pair--map (magic-studio-pair--values a) (magic-studio-pair--values b) t)
    (magic-studio-pair--heading "Retained generation settings")
    (magic-studio-pair--field "Origin" (magic-studio-pair--generation-origin a)
                              (magic-studio-pair--generation-origin b))
    (magic-studio-pair--map (plist-get a :generation) (plist-get b :generation))
    (magic-studio-pair--heading "Reported usage and costs")
    (magic-studio-pair--field
     "Duration source"
     (cl-loop for field in '(:call :receipt)
              when (numberp (magic-studio-history--get (plist-get a field) "duration_ms"))
              return (substring (symbol-name field) 1))
     (cl-loop for field in '(:call :receipt)
              when (numberp (magic-studio-history--get (plist-get b field) "duration_ms"))
              return (substring (symbol-name field) 1)))
    (magic-studio-pair--field "Duration (ms)" (plist-get a :duration-ms) (plist-get b :duration-ms))
    (dolist (row '(("Preparation ms" . :prepare-ms) ("Review ms" . :review-ms)
                   ("Provider ms" . :provider-ms) ("Emacs CPU ms" . :emacs-cpu-ms)))
      (when (or (plist-get a (cdr row)) (plist-get b (cdr row)))
        (magic-studio-pair--field (car row) (plist-get a (cdr row)) (plist-get b (cdr row)))))
    (magic-studio-pair--field "Replay" (magic-studio-history--get (plist-get a :raw) "replay")
                              (magic-studio-history--get (plist-get b :raw) "replay"))
    (magic-studio-pair--map (plist-get a :usage) (plist-get b :usage) nil '("cost_usd"))
    (insert "\nOnly retained figures are shown. Missing costs and backend timings are unknown.\n")))

(defun magic-studio-pair-open (left right)
  "Display two normalized history records LEFT and RIGHT, returning the buffer.
Component and message comparisons pair roles by occurrence, with order shown
separately.  All comparison timings are in `magic-studio-compare-events'."
  (magic-studio-compare--time "pair-open"
    (dolist (r (list left right))
      (unless (and (stringp (plist-get r :id)) (stringp (plist-get r :atom)))
        (user-error "Select two normalized Magic calls")))
    (let ((view (generate-new-buffer "*Magic call comparison*")) ready)
      (unwind-protect
          (progn
            (with-current-buffer view
              (magic-studio-pair-mode)
              (setq magic-studio-pair--ids (cons (plist-get left :id) (plist-get right :id)))
              (let ((inhibit-read-only t))
                (magic-studio-pair--render left right)
                (goto-char (point-min))
                (set-buffer-modified-p nil)))
            (prog1 (pop-to-buffer-same-window view) (setq ready t)))
        (unless ready (kill-buffer view))))))

(provide 'magic-studio-pair)
;;; magic-studio-pair.el ends here
