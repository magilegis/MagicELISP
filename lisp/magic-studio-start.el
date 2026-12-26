;;; magic-studio-start.el --- Enter and diagnose a Magic workspace -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Loading the workspace never invokes Magic or loads an application.
;;; Code:
(require 'magic-studio)
(require 'magic-studio-worksheet)
(declare-function magic-buffer-sections "magic-objects" (&optional buffer))

(defvar magic-studio-bookmarks nil
  "Optional list of local shortcuts, each (LABEL SOURCE ROOT HISTORY).
Use nil SOURCE to browse a history alone. A ROOT contains templates/.
HISTORY can be a file, directory or ordered list of files.
History is read only when that entry is opened. Do not publish private paths.")
(defvar magic-studio-gateway nil
  "Loopback URL selected for the Studio provider, or nil.")
(defvar magic-studio--connected nil)

(defun magic-studio-connect (url)
  "Use the Magic /dispatch service at loopback base URL for this Emacs.
No probe, inference or write occurs here. Set an empty URL to disconnect."
  (interactive (list (read-string "Loopback base URL (empty to disconnect): "
                                  magic-studio-gateway 'no-history)))
  (unless (or (string-empty-p url)
              (and (string-match "\\`http://\\(?:localhost\\|127\\.0\\.0\\.1\\):\\([0-9]+\\)\\'" url)
                   (<= 1 (string-to-number (match-string 1 url)) 65535)))
    (user-error "Use a loopback Magic dispatcher such as http://127.0.0.1:8080"))
  (when (and magic-provider (not (eq magic-provider magic-studio--connected))
             (not (and (called-interactively-p 'interactive)
                       (yes-or-no-p "Replace the existing Magic provider in this Emacs? "))))
    (user-error "Existing provider preserved"))
  (setq magic-studio-gateway (unless (string-empty-p url) url)
        magic-studio--connected (and magic-studio-gateway (magic-llmkit-provider url))
        magic-provider magic-studio--connected)
  (when (derived-mode-p 'magic-studio-start-mode) (magic-studio-start)))

(defun magic-studio--provider-status ()
  (cond ((null magic-provider) "No inference provider configured")
        ((eq magic-provider magic-studio--connected)
         (format "Configured   %s/dispatch   ·   no availability probe" magic-studio-gateway))
        (t "Custom Magic provider · routing belongs to its configuration")))

(defun magic-studio--tier-names ()
  (let ((tiers (magic-env :tiers)))
    (cond
     ((null tiers) "none locally · dispatcher resolves tier names")
     ((hash-table-p tiers) (mapconcat (lambda (k) (format "%s" k)) (hash-table-keys tiers) ", "))
     ((and (listp tiers) (cl-every #'consp tiers))
      (mapconcat (lambda (p) (format "%s" (car p))) tiers ", "))
     (t "custom runtime definition"))))

;;;###autoload
(defun magic-studio-doctor ()
  "Describe the active runtime, source, stores and dispatch configuration."
  (interactive)
  (let* ((s magic-studio--session)
         (current (and s (magic-studio--op (if (derived-mode-p 'magic-studio-mode)
                                              (magic-studio--id) (magic-studio--source-line)))))
         (paths (and s (delete-dups (delq nil
                       (mapcar (lambda (part) (magic-studio--dir (cadr part)))
                               (magic-studio--reading-parts current))))))
         (program (and s (magic-studio--session-source s)))
         (fields
          (list (cons "Emacs" emacs-version)
                (cons "Studio reader" (symbol-file 'magic-studio 'defun))
                (cons "Magic runtime" (symbol-file 'magic--dispatch 'defun))
                (cons "Template decoder" (symbol-file 'magic-template-load 'defun))
                (cons "Native preparation" (symbol-file 'magic-from-context 'defun))
                (cons "Source" (and (buffer-live-p program) (buffer-name program)))
                (cons "Operation" (plist-get current :name))
                (cons "Declared tier" (plist-get current :tier))
                (cons "Indexed sites" (and s (length (magic-studio--ops))))
                (cons "Current reading" (and s (magic-studio--session-root s)))
                (cons "Native env root" (magic-env :template-path))
                (cons "Native tiers" (magic-studio--tier-names))
                (cons "Experiment arm" magic-current-arm)
                (cons "Provider" (magic-studio--provider-status))
                (cons "Runtime trace" (magic-env :trace-file))
                (cons "Attached calls" (and s (length (magic-studio--session-records s))))
                (cons "Last capture" (length magic-studio-capture-records)))))
    (with-help-window "*Magic environment*"
      (with-current-buffer standard-output
        (insert (propertize "Magic    Active environment\n\n" 'face 'bold))
        (dolist (field fields)
          (insert (format "%-21s %s\n" (car field) (or (cdr field) "—"))))
        (when paths
          (insert "\nResolved at this site\n")
          (dolist (dir paths) (insert "  " (abbreviate-file-name dir) "\n")))
        (insert "\nModel, eligibility, reserves and cost depend on llm-kit.\n"
                "Use i or a retained receipt for observed selection and usage.\n")))))

(defun magic-studio--start-bookmark (entry)
  (pcase-let ((`(,_label ,source ,root ,history) entry))
    (cond
     (source (magic-studio-open source root)
             (when history (magic-studio-attach history)))
     ((consp history) (magic-studio-history-show (cl-mapcan #'magic-studio-history-read history)))
     (history (magic-studio-history-open history))
     (root (magic-studio-store root))
     (t (user-error "No source, store or recording configured")))))

(defface magic-start-key
  '((((class color) (background dark)) :background "#1c3939" :foreground "#99efe0" :weight bold)
    (((class color) (background light)) :background "#d9f3ee" :foreground "#005348" :weight bold)
    (t :inherit bold))
  "Local shortcuts in Studio." :group 'editing)

(defun magic-studio--start-entry (label action description)
  (let ((key (string-trim (substring label 0 (min 4 (length label)))))
        (name (string-trim (substring label (min 4 (length label))))))
    (insert "  " (if (string-empty-p key) "   "
                   (propertize (format " %s " key) 'face 'magic-start-key)) "  ")
    (insert-text-button name 'face 'bold 'mouse-face 'highlight 'follow-link t
                        'help-echo description 'action (lambda (_) (funcall action)))
    (insert (make-string (max 2 (- 24 (string-width name))) ?\s)
            (propertize description 'face 'shadow) "\n")))

(defun magic-studio--start-sheet ()
  (interactive)
  (magic-studio-worksheet-open ""))

(autoload 'magic-open-review "magic-investigation" nil t)
(defvar-keymap magic-studio-start-mode-map
  :parent special-mode-map
  "r" #'magic-repl "l" #'magic-repl-lisp "b" #'magic-shelf
  "/" #'magic-repl-choose
  "o" #'magic-studio-open
  "w" #'magic-studio--start-sheet "h" #'magic-studio-history-open
  "t" #'magic-studio-store "d" #'magic-studio-doctor
  "g" #'magic-studio-start "TAB" #'forward-button
  "<backtab>" #'backward-button "RET" #'push-button)

(define-derived-mode magic-studio-start-mode special-mode "Magic Studio"
  "Open an ordinary program, a local worksheet or a retained observation."
  (setq-local header-line-format "  Magic Studio     / choose operation    TAB move    RET open    ? actions    q back"
              line-spacing 5)
  (visual-line-mode 1))

;;;###autoload
(defun magic-studio-start ()
  "Open the local workspace. No application or provider is run."
  (interactive)
  (let ((buf (get-buffer-create "*Magic Studio*")))
    (pop-to-buffer-same-window buf)
    (magic-studio-start-mode)
    (let ((inhibit-read-only t))
      (erase-buffer)
      (insert "\n  " (propertize "Magic Studio" 'face '(:inherit magic-studio-title :height 1.4))
              (propertize "    Emacs Lisp  /  MagicELISP\n\n" 'face 'shadow))
      (magic-studio--start-entry "/   Find an operation" #'magic-repl-choose
                                  "Start typing a name to open its editable inputs")
      (magic-studio--start-entry "r   Prompt REPL" #'magic-repl
                                  "Try instructions and vary one input")
      (magic-studio--start-entry "l   Lisp REPL" #'magic-repl-lisp
                                  "Use your prompts, answers and live objects from IELM")
      (magic-studio--start-entry "b   Browse library" #'magic-shelf
                                  "Choose an Atom or Molecule and read its source")
      (insert "\n  " (propertize "Source and execution\n\n" 'face 'font-lock-keyword-face))
      (magic-studio--start-entry "o   Open source" (lambda () (call-interactively #'magic-studio-open))
                                  "Read without running the program")
      (magic-studio--start-entry "w   New worksheet" #'magic-studio--start-sheet
                                  "Turn a concrete prompt into an Atom")
      (magic-studio--start-entry "h   Read history" (lambda () (call-interactively #'magic-studio-history-open))
                                  "Compare retained calls or reconsider a decision")
      (magic-studio--start-entry "t   Browse templates" (lambda () (call-interactively #'magic-studio-store))
                                  "Choose the directory containing templates/")
      (when magic-studio-bookmarks
        (insert "\n  " (propertize "On this machine\n\n" 'face 'bold))
        (use-local-map (copy-keymap magic-studio-start-mode-map))
        (cl-loop for entry in magic-studio-bookmarks for i from 1 do
          (let* ((saved entry)
                 (choose (lambda () (interactive) (magic-studio--start-bookmark saved)))
                 (key (and (< i 10) (number-to-string i))))
            (when key (local-set-key key choose))
            (magic-studio--start-entry (concat (or key " ") "   " (car entry))
               choose
               (cond ((cadr entry) (if (nth 3 entry) "Source and history" "Source"))
                     ((nth 3 entry) "History") (t "Templates"))))))
      (insert "\n  " (propertize (magic-studio--provider-status) 'face 'font-lock-type-face) "\n")
      (magic-studio--start-entry "d   Environment" #'magic-studio-doctor "Inspect paths and routing")
      (goto-char 1)
      (forward-button 1)
      (set-buffer-modified-p nil))
    buf))

(provide 'magic-studio-start)
;;; magic-studio-start.el ends here
