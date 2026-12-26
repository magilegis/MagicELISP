;;; magic-studio-prepared.el --- Inspect one frozen native dispatch -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Freeze a projected native bundle as Text. A fresh call gets a new ID at
;; the ordinary budgeted dispatch boundary. Provider selection is still live.
;;; Code:
(require 'magic-context)
(require 'magic-studio-capture)
(require 'magic-studio-pause)

(cl-defstruct (magic-studio-prepared (:constructor magic-studio-prepared--create))
  json digest name tier arm local-names)
(defvar-local magic-studio-prepared--item nil)
(defvar-local magic-studio-prepared--callback nil)
(defvar-local magic-studio-prepared--independent nil
  "Whether the callback belongs to a session outside the preview buffer.")

(cl-defun magic-studio-prepare (atom context &key (arm magic-current-arm) validate-family templates)
  "Prepare a native ATOM against CONTEXT with no budget or provider call.
ATOM is an explicit declaration plist or a trusted loaded declaration symbol.
Use an explicit ARM or the current one.  Only needed Text leaves CONTEXT.
TEMPLATES supplies optional local drafts as in magic-from-context."
  (let* ((bundle (magic-from-context atom context :arm arm :dry-run t
                                     :validate-family validate-family :templates templates))
         (item (magic-studio-prepared--freeze bundle))
         (forwarded (mapcar (lambda (entry) (symbol-name (car entry))) (alist-get 'values bundle)))
         (available (if (hash-table-p context) (hash-table-keys context) (mapcar #'car-safe context))))
    ;; Keep a local inventory of names only. Do not retain, print, serialize
    ;; or force evaluation of surplus values, which may be arbitrary objects.
    (setf (magic-studio-prepared-local-names item)
          (sort (delete-dups (cl-loop for name in available
                                      when (and (stringp name) (not (member name forwarded)))
                                      collect (substring-no-properties name))) #'string<))
    item))

(defun magic-studio-prepared--freeze (bundle)
  (let ((json (magic--json-string bundle)))
    (magic-studio-prepared--create
     :json json :digest (secure-hash 'sha256 (encode-coding-string json 'utf-8-unix))
     :name (alist-get 'atom bundle) :tier (alist-get 'tier bundle)
     :arm (unless (eq (alist-get 'arm bundle) :null) (alist-get 'arm bundle)))))

(defun magic-studio-prepare-components (name tier system user &optional bindings)
  "Freeze a base call from already materialized worksheet components.
NAME, TIER and USER are strings. SYSTEM is nil or Text. BINDINGS is a
string-keyed hash table or alist of only the named Texts used to render
these components.  All supplied Text will be visible at dispatch."
  (unless (and (stringp name) (not (string-empty-p name))
               (stringp tier) (not (string-empty-p tier))
               (or (null system) (stringp system)) (stringp user))
    (user-error "A worksheet needs a name, tier and Text components"))
  (let* ((values (if (hash-table-p bindings)
                     (cl-loop for k being the hash-keys of bindings using (hash-values v)
                              collect (cons k v))
                   bindings))
         (magic-current-arm nil)
         (spec (list :name (intern name) :tier tier :template "user" :system (and system "system")))
         (templates (make-hash-table :test 'equal)))
    (unless (and (cl-every (lambda (item) (and (stringp (car item)) (stringp (cdr item)))) values)
                 (= (length values) (length (delete-dups (mapcar #'car values)))))
      (user-error "Use one Text value per named Hole"))
    (dolist (item (list (cons "user" user) (cons "system" system)))
      (when (cdr item)
        (puthash (car item) (magic-template-normalize (list (list (cons 'text (cdr item)))))
                 templates)))
    (magic-studio-prepared--freeze (magic--bundle spec values templates))))

(defun magic-studio-prepared--read (item)
  "Recover the complete bundle, checking the recorded preview identity."
  (let* ((text (magic-studio-prepared-json item))
         (bundle (json-parse-string text :object-type 'alist :array-type 'array)))
    (unless (and (equal (magic-studio-prepared-digest item)
                        (secure-hash 'sha256 (encode-coding-string text 'utf-8-unix)))
                 (equal (magic-studio-prepared-name item) (alist-get 'atom bundle))
                 (equal (magic-studio-prepared-tier item) (alist-get 'tier bundle))
                 (equal (or (magic-studio-prepared-arm item) :null) (alist-get 'arm bundle))
                 (equal text
                        (magic--json-string bundle)))
      (user-error "Prepared request changed or cannot round-trip. Prepare again"))
    bundle))

(defun magic-studio-invoke-prepared (item)
  "Execute prepared ITEM once using the caller's current provider.
No template reads.  The runtime still owns call identity, budget and traces.
A fresh execution can select another endpoint and give another answer."
  (unless magic-provider (user-error "Configure a trusted Magic provider first"))
  (let* ((bundle (magic-studio-prepared--read item))
         (spec (list :name (intern (alist-get 'atom bundle)) :tier (alist-get 'tier bundle)))
         (magic-current-arm (magic-studio-prepared-arm item)))
    (magic--dispatch spec
      (lambda ()
        (setf (alist-get 'call_id bundle) magic-current-call-id)
        bundle))))

(autoload 'magic-submit-at-point "magic-live" nil t)
(autoload 'magic-job-cancel "magic-live" nil t)
(autoload 'magic-job-show "magic-live" nil t)
(defvar-keymap magic-studio-prepared-mode-map
  "TAB" #'magic-studio-review-toggle "RET" #'magic-studio-review-toggle
  "n" #'magic-studio-review-move "p" (lambda () (interactive) (magic-studio-review-move t))
  "C-c C-a" #'magic-submit-at-point "C-c C-k" #'magic-job-cancel "C-c C-r" #'magic-job-show
  "C-c C-c" #'magic-studio-prepared-run
  "i" #'magic-studio-history-section)
(define-derived-mode magic-studio-prepared-mode special-mode "Magic Prepared"
  "Inspect a frozen bundle. C-c C-c confirms and sends a fresh request."
  (setq-local header-line-format
              '(:eval (if (and (bound-and-true-p magic-doom-mode) (bound-and-true-p evil-local-mode))
                          "  Preview    i sections    e submit with confirmation    q back"
                        "  Prepared locally    i sections    C-c C-c fresh inference    q quit")))
  (setq-local bidi-paragraph-direction 'left-to-right)
  (buffer-disable-undo))

(defun magic-studio-inspect-prepared (item &optional callback)
  "Open ITEM as a local, unsent invocation.
After explicit dispatch call CALLBACK, if supplied, on the captured record."
  (magic-studio-prepared--read item)
  (let ((buffer (generate-new-buffer "*Magic preparation*")))
    (with-current-buffer buffer
      (magic-studio-prepared-mode)
      (setq magic-studio-prepared--item item magic-studio-prepared--callback callback)
      (magic-studio-pause--render (magic-studio-prepared-json item)
                                  (magic-studio-prepared-digest item)
                                  (magic-studio-prepared-local-names item)))
    (pop-to-buffer-same-window buffer)))

(defun magic-studio-prepared-run ()
  "Make one fresh inference only after confirmation, then inspect its evidence."
  (interactive)
  (unless magic-studio-prepared--item (user-error "No prepared request"))
  (unless magic-provider (user-error "No trusted Magic provider configured"))
  (when (yes-or-no-p (format "Submit %s on tier %s via the current provider? "
                             (magic-studio-prepared-name magic-studio-prepared--item)
                             (magic-studio-prepared-tier magic-studio-prepared--item)))
    (let ((callback magic-studio-prepared--callback)
          (item magic-studio-prepared--item))
      (unwind-protect
          (magic-studio-capture (magic-studio-invoke-prepared item))
        (when magic-studio-capture-records
          (setq-local header-line-format
                      (format " Last attempt  %s    i sections    C-c C-c new inference    q quit"
                              (plist-get (car magic-studio-capture-records) :status)))
          (when callback
            (condition-case err
                (funcall callback (car magic-studio-capture-records))
              (error (message "Capture available. Callback failed (%s)" (error-message-string err)))))
          (magic-studio-capture-show))))))

(provide 'magic-studio-prepared)
;;; magic-studio-prepared.el ends here
