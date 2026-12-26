;;; magic-setup.el --- Configure and connect the local llm-kit helper -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Guided setup for MagicELISP.  The local llm-kit helper is owned by this
;; Emacs process and speaks JSON-RPC 2.0 over stdio.  No listening port or
;; user-managed server is required.  Provider credentials remain in the
;; environment/configuration of llm-kit, not in MagicELISP source.
;;; Code:
(require 'cl-lib)
(require 'json)
(require 'jsonrpc)
(require 'magic)
(require 'subr-x)

(defgroup magic-setup nil
  "Guided configuration for MagicELISP."
  :group 'magic)

(defcustom magic-setup-config-directory
  (expand-file-name "magicelisp"
                    (or (getenv "XDG_CONFIG_HOME")
                        (expand-file-name "~/.config")))
  "Directory holding private MagicELISP configuration."
  :type 'directory :group 'magic-setup)

(defcustom magic-setup-config-file
  (expand-file-name "config.json" magic-setup-config-directory)
  "Private configuration file for MagicELISP."
  :type 'file :group 'magic-setup)

(defcustom magic-setup-llmkit-command nil
  "Command list used to start llm-kit's stdio helper.
Nil discovers the `llmkit' executable in `exec-path', or reads
MAGIC_LLMKIT_COMMAND as a shell-quoted command."
  :type '(choice (const nil) (repeat string) string) :group 'magic-setup)

(defcustom magic-setup-request-timeout 600
  "Timeout in seconds for an inference request to the local llm-kit helper."
  :type 'number :group 'magic-setup)

(defvar magic-setup--connection nil "Current jsonrpc connection, or nil.")
(defvar magic-setup--provider nil "Provider closure created by this module.")
(defvar magic-setup--config nil "Last loaded configuration plist.")
(defvar magic-setup--server-info nil "Server info returned by llm-kit initialize.")

(defun magic-setup--command ()
  "Return the command list used to start llm-kit stdio."
  (let* ((configured magic-setup-llmkit-command)
         (env (getenv "MAGIC_LLMKIT_COMMAND"))
         (value (cond (configured configured)
                      ((and env (not (string-blank-p env))) env)
                      ((executable-find "llmkit") (list (executable-find "llmkit") "stdio"))
                      (t nil)))
         (result (cond ((stringp value) (split-string-and-unquote value))
                       ((listp value) value)
                       (t nil))))
    (unless result
      (user-error "llm-kit command not found. Install llm-kit or set magic-setup-llmkit-command"))
    (unless (cl-every #'stringp result)
      (user-error "Invalid llm-kit command"))
    result))

(defun magic-setup--process ()
  "Return the live jsonrpc child process, or nil."
  (and magic-setup--connection
       (ignore-errors (jsonrpc--process magic-setup--connection))
       (let ((proc (jsonrpc--process magic-setup--connection)))
         (and (process-live-p proc) proc))))

(defun magic-setup--start ()
  "Start or return the local llm-kit stdio connection."
  (if (and magic-setup--connection (magic-setup--process))
      magic-setup--connection
    (let* ((command (magic-setup--command))
             (stderr (get-buffer-create " *llmkit stderr*"))
             (proc (make-process
                    :name "llmkit"
                    :command command
                    :buffer nil
                    :connection-type 'pipe
                    :coding 'utf-8-emacs-unix
                    :noquery t
                    :stderr stderr
                    :sentinel (lambda (p _event)
                                (unless (process-live-p p)
                                  (when (and magic-setup--connection
                                             (eq (ignore-errors (jsonrpc--process magic-setup--connection)) p))
                                    (setq magic-setup--connection nil)))))))
        (setq magic-setup--connection
              (make-instance 'jsonrpc-process-connection
                             :name "llmkit"
                             :process proc
                             :request-dispatcher #'ignore
                             :notification-dispatcher #'ignore
                             :events-buffer-config '(:size 0 :format short)
                             :on-shutdown
                             (lambda (connection)
                               (when (eq connection magic-setup--connection)
                                 (setq magic-setup--connection nil))
                               (when-let ((events (get-buffer "*llmkit events*")))
                                 (ignore-errors (kill-buffer events))))))
        (setq magic-setup--server-info
              (jsonrpc-request magic-setup--connection 'initialize
                               (list :clientInfo (list :name "MagicELISP" :version "0.3.7"))
                               :timeout 30))
        magic-setup--connection)))

(defun magic-setup--json-false-p (value)
  (or (eq value :json-false) (eq value :false)))

(defun magic-setup--wire-key (key)
  (cond ((symbolp key) key)
        ((stringp key) (intern key))
        (t key)))

(defun magic-setup--wire-value (value)
  "Convert a Magic value into the JSONRPC encoder's representation."
  (cond
   ((eq value :null) nil)
   ((eq value :false) :json-false)
   ((eq value :json-false) :json-false)
   ((vectorp value) (vconcat (mapcar #'magic-setup--wire-value value)))
   ((and (consp value) (consp (car value)))
    (mapcar (lambda (entry)
              (cons (magic-setup--wire-key (car entry))
                    (magic-setup--wire-value (cdr entry))))
            value))
   ((listp value) (mapcar #'magic-setup--wire-value value))
   (t value)))

(defun magic-setup--decode-value (value)
  "Convert JSONRPC-decoded VALUE into a JSON-serializable Magic value."
  (cond
   ((member value '(:json-false :false)) :false)
   ((null value) :null)
   ((vectorp value) (vconcat (mapcar #'magic-setup--decode-value value)))
   ((and (consp value) (keywordp (car value)))
    (cl-loop for (key val) on value by #'cddr
             collect (cons (intern (substring (symbol-name key) 1))
                           (magic-setup--decode-value val))))
   ((and (consp value) (consp (car value)))
    (mapcar (lambda (entry)
              (cons (car entry) (magic-setup--decode-value (cdr entry))))
            value))
   ((listp value) (mapcar #'magic-setup--decode-value value))
   (t value)))

(defun magic-setup--request (method params &optional timeout)
  "Call llm-kit stdio METHOD with PARAMS and return decoded result."
  (condition-case err
      (jsonrpc-request (magic-setup--start) method params :timeout (or timeout 600))
    (jsonrpc-error
     (signal 'magic-error
             (list "llm-kit request failed"
                   (or (alist-get 'jsonrpc-error-message (cdr err))
                       (error-message-string err)))))))

(defun magic-setup--model-rows ()
  "Return model rows from llm-kit as a list of plists."
  (let* ((result (magic-setup--request 'models '() 30))
         (rows (plist-get result :models)))
    (append rows nil)))

(defun magic-setup--model-label (row)
  (format "%s:%s" (plist-get row :id) (plist-get row :endpoint_id)))

(defun magic-setup--tier-table ()
  "Return an equal hash table of currently configured tier mappings."
  (let ((table (make-hash-table :test 'equal)))
    (dolist (entry (append (magic-env :tiers) nil))
      (when (and (consp entry) (or (stringp (car entry)) (symbolp (car entry))))
        (puthash (if (symbolp (car entry)) (symbol-name (car entry)) (car entry))
                 (cdr entry) table)))
    table))

(defun magic-setup--declared-tiers ()
  "Return hash table of tier name -> list of declaring symbols."
  (let ((table (make-hash-table :test 'equal)))
    (when (require 'magic-library nil t)
      (dolist (entry (magic-library-catalog))
        (when-let* ((tier (plist-get entry :tier))
                    (name (format "%s" tier)))
          (puthash name (cons (plist-get entry :name) (gethash name table)) table))))
    (mapatoms
     (lambda (symbol)
       (when-let* ((decl (get symbol 'magic-declaration))
                   ((functionp decl)))
         (condition-case nil
             (let ((spec (funcall decl)))
               (when-let* ((tier (plist-get spec :tier))
                           (name (format "%s" tier)))
                 (unless (memq symbol (gethash name table))
                   (puthash name (cons symbol (gethash name table)) table))))
           (error nil)))))
    table))

(defun magic-setup--disabled-p (value)
  (or (eq value :disabled)
      (and (listp value) (equal (cdr (assq 'disabled value)) t))))

(defun magic-setup--storage-value (value)
  (if (eq value :disabled) '((disabled . t)) value))

(defun magic-setup--render-mapping (value)
  (cond
   ((null value) "inherit")
   ((magic-setup--disabled-p value) "disabled")
   ((stringp value) value)
   ((vectorp value) (mapconcat #'magic-setup--render-mapping value ", "))
   ((and (listp value) (consp (car value)) (stringp (car (car value))))
    (mapconcat #'magic-setup--render-mapping value ", "))
   ((listp value) (mapconcat #'magic-setup--render-mapping value ", "))
   (t (format "%s" value))))

(defun magic-setup--parse-mapping (input)
  "Parse comma-separated model:endpoint entries into a vector."
  (let ((trimmed (string-trim input)))
    (cond
     ((string-empty-p trimmed) nil)
     ((equal trimmed "!") :disabled)
     (t (vconcat
         (mapcar #'string-trim
                 (split-string trimmed "," t)))))))

(defun magic-setup--load-config ()
  "Load private configuration into `magic-setup--config` and `magic-env'."
  (let ((config nil))
    (when (file-readable-p magic-setup-config-file)
      (with-temp-buffer
        (insert-file-contents magic-setup-config-file)
        (setq config (json-parse-string (buffer-string)
                                        :object-type 'alist
                                        :array-type 'array
                                        :null-object nil
                                        :false-object nil))))
    (setq magic-setup--config config)
    (when-let ((tiers (alist-get 'tiers config)))
      (setq magic-env
            (magic-env-extend magic-env :tiers
                              (mapcar (lambda (entry) (cons (car entry) (cdr entry))) tiers))))
    config))

(defun magic-setup--save-config (tiers)
  "Save TIERS mapping privately and update `magic-env'."
  (make-directory magic-setup-config-directory t)
  (set-file-modes magic-setup-config-directory #o700)
  (let* ((entries (cl-loop for name being the hash-keys of tiers using (hash-values value)
                           collect (cons (intern name) (magic-setup--storage-value value))))
         (document `((version . 1)
                     (tiers . ,entries)))
         (temp (make-temp-file (expand-file-name ".config-" magic-setup-config-directory))))
    (setq magic-setup--config document)
    (unwind-protect
        (progn
          (with-temp-file temp
            (insert (magic--json-string document) "\n"))
          (set-file-modes temp #o600)
          (rename-file temp magic-setup-config-file t))
      (when (file-exists-p temp) (delete-file temp))))
  (setq magic-env
        (magic-env-extend magic-env :tiers
                          (cl-loop for name being the hash-keys of tiers using (hash-values value)
                                   collect (cons name (magic-setup--storage-value value)))))
  magic-setup-config-file)

(defun magic-setup--decode-dispatch-result (result)
  "Convert a decoded JSONRPC dispatch RESULT into a Magic provider result."
  (let* ((ok (eq (plist-get result :ok) t))
         (receipt (magic-setup--decode-value (plist-get result :receipt))))
    (if ok
        (let ((text (plist-get result :text)))
          (unless (and (stringp text)
                       (let ((r receipt))
                         (and (listp r)
                              (alist-get 'provider_identity r)
                              (let ((ledger (alist-get 'pair_ledger r)))
                                (and (vectorp ledger) (> (length ledger) 0)))
                              (member (alist-get 'status (alist-get 'usage r))
                                      '("exact" "estimate" "unknown")))))
            (signal 'magic-error (list "llm-kit success receipt incomplete" receipt)))
          (list :ok t :text text :receipt receipt))
      (list :ok nil
            :error (or (plist-get result :error) "dispatch_failed")
            :receipt receipt))))

(defun magic-setup--provider-call-sync (wire)
  (condition-case err
      (let ((result (jsonrpc-request (magic-setup--start) 'dispatch
                                     (list :bundle wire)
                                     :timeout magic-setup-request-timeout)))
        (magic-setup--decode-dispatch-result result))
    (magic-error (signal (car err) (cdr err)))
    (jsonrpc-error
     (let ((message (or (alist-get 'jsonrpc-error-message (cdr err))
                        (error-message-string err))))
       (if (string-match-p "timed out\\|Timed out" message)
           (list :ok nil :error "timeout"
                 :detail "llm-kit request timed out; it may already have been dispatched. Inspect the llm-kit trace before retrying.")
         (list :ok nil :error message))))))

(defun magic-setup--worker-call (method params timeout)
  "Run one JSONRPC request on the main thread and wait for its result.
Used by background Emacs worker threads, which must not own process output."
  (let* ((mutex (make-mutex "magic-setup-worker"))
         (condvar (make-condition-variable mutex "magic-setup-worker"))
         (done nil) (result nil) (failure nil))
    (run-at-time
     0 nil
     (lambda ()
       (condition-case err
           (progn
             (magic-setup--start)
             (jsonrpc-async-request
              magic-setup--connection method params
              :timeout timeout
              :success-fn
              (lambda (value)
                (with-mutex mutex
                  (setq result value done t)
                  (condition-notify condvar)))
              :error-fn
              (lambda (err)
                (with-mutex mutex
                  (setq failure (or (and (listp err) (plist-get err :message))
                                    (format "%S" err))
                        done t)
                  (condition-notify condvar)))
              :timeout-fn
              (lambda ()
                (with-mutex mutex
                  (setq failure "timed out" done t)
                  (condition-notify condvar)))))
         (error
          (with-mutex mutex
            (setq failure (error-message-string err) done t)
            (condition-notify condvar))))))
    (with-mutex mutex
      (while (not done)
        (condition-wait condvar)))
    (if failure
        (signal 'jsonrpc-error
                (list (format "request failed: %s" failure)
                      (cons 'jsonrpc-error-message failure)))
      result)))

(defun magic-setup--provider-call (bundle)
  (let ((wire (magic-setup--wire-value bundle)))
    (if (eq (current-thread) main-thread)
        (condition-case err
            (magic-setup--provider-call-sync wire)
          (magic-error (signal (car err) (cdr err)))
          (jsonrpc-error
           (let ((message (or (alist-get 'jsonrpc-error-message (cdr err))
                              (error-message-string err))))
             (if (string-match-p "timed out\\|Timed out" message)
                 (list :ok nil :error "timeout"
                       :detail "llm-kit request timed out; it may already have been dispatched. Inspect the llm-kit trace before retrying.")
               (list :ok nil :error message)))))
      (condition-case err
          (let ((result (magic-setup--worker-call 'dispatch (list :bundle wire)
                                                  magic-setup-request-timeout)))
            (magic-setup--decode-dispatch-result result))
        (jsonrpc-error
         (let ((message (or (alist-get 'jsonrpc-error-message (cdr err))
                            (error-message-string err))))
           (if (string-match-p "timed out\\|Timed out" message)
               (list :ok nil :error "timeout"
                     :detail "llm-kit request timed out; it may already have been dispatched. Inspect the llm-kit trace before retrying.")
             (list :ok nil :error message))))
        (magic-error (signal (car err) (cdr err)))))))

(defun magic-llmkit-stdio-provider ()
  "Return a Magic provider backed by the local llm-kit stdio helper."
  (lambda (bundle)
    (if (eq bundle :calls) nil (magic-setup--provider-call bundle))))

;;;###autoload
(defun magic-connect ()
  "Connect MagicELISP to the local llm-kit helper using saved configuration.
This starts the helper if needed and sets `magic-provider'.  No inference or
network provider call is performed."
  (interactive)
  (magic-setup--load-config)
  (magic-setup--start)
  (setq magic-setup--provider (magic-llmkit-stdio-provider)
        magic-provider magic-setup--provider)
  (message "MagicELISP connected to llm-kit stdio (%s)" (magic-env :tiers)))

;;;###autoload
(defun magic-disconnect ()
  "Stop the local llm-kit stdio helper used by MagicELISP."
  (interactive)
  (when magic-setup--connection
    (when-let ((proc (magic-setup--process)))
      (ignore-errors (process-send-eof proc))
      (accept-process-output proc 0.2)
      (when (process-live-p proc) (delete-process proc)))
    (setq magic-setup--connection nil))
  (when (and magic-setup--provider (eq magic-provider magic-setup--provider))
    (setq magic-provider nil))
  (setq magic-setup--provider nil)
  (message "MagicELISP disconnected"))

;;;###autoload
(defun magic-list-models ()
  "Display models exposed by the configured llm-kit installation."
  (interactive)
  (let ((rows (magic-setup--model-rows)))
    (with-help-window "*Magic models*"
      (with-current-buffer standard-output
        (insert "Model:endpoint  context\n")
        (dolist (row rows)
          (insert (format "%-44s %s\n"
                          (magic-setup--model-label row)
                          (or (plist-get row :context_window_tokens) "unknown"))))
        (when (null rows) (insert "No models configured.\n"))))
    rows))

;;;###autoload
(defun magic-configure-tiers ()
  "Create or edit arbitrary tier mappings for this MagicELISP environment.
Candidate values use `model:endpoint' strings in ranked order.  Enter `!' to
disable a tier, or leave empty to inherit the existing definition."
  (interactive)
  (let* ((models (ignore-errors (magic-setup--model-rows)))
         (declared (magic-setup--declared-tiers))
         (tiers (magic-setup--tier-table))
         (names (sort (delete-dups
                       (append (hash-table-keys declared)
                               (hash-table-keys tiers)))
                      #'string<)))
    (when models
      (message "Available models: %s"
               (mapconcat #'magic-setup--model-label models ", ")))
    (dolist (name names)
      (let* ((used (gethash name declared))
             (current (gethash name tiers))
             (prompt (format "Tier %s%s\nCandidates (model:endpoint, ...; empty inherit; ! disable): "
                             name
                             (if used (format " [used by %d Atoms]" (length (delete-dups used))) "")))
             (input (read-string prompt (unless (magic-setup--disabled-p current)
                                          (magic-setup--render-mapping current)))))
        (let ((parsed (magic-setup--parse-mapping input)))
          (cond
           ((string-empty-p (string-trim input)) nil)
           (parsed (puthash name parsed tiers))
           (t (remhash name tiers))))))
    (let ((extra ""))
      (while (not (string-empty-p (setq extra (string-trim (read-string "New tier name (empty to finish): ")))))
        (let ((value (read-string (format "Mapping for %s (model:endpoint, ...): " extra))))
          (when-let ((parsed (magic-setup--parse-mapping value)))
            (puthash extra parsed tiers)))))
    (magic-setup--save-config tiers)
    (message "Saved tier mappings to %s" magic-setup-config-file)
    tiers))

;;;###autoload
(defun magic-setup--buffer ()
  "Render the revisitable MagicELISP setup/status buffer."
  (let* ((buf (get-buffer-create "*Magic setup*"))
         (models (ignore-errors (magic-setup--model-rows)))
         (endpoints (when models (delete-dups (mapcar (lambda (r) (plist-get r :endpoint_id)) models))))
         (tiers (magic-setup--tier-table))
         (declared (magic-setup--declared-tiers))
         (unresolved nil)
         (server (plist-get magic-setup--server-info :serverInfo)))
    (maphash (lambda (name _)
               (unless (and (gethash name tiers)
                            (not (magic-setup--disabled-p (gethash name tiers))))
                 (push name unresolved)))
             declared)
    (with-current-buffer buf
      (magic-setup-mode)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert "MagicELISP setup\n\n")
        (insert (format "  MagicELISP         installed (%s)\n"
                        (or (locate-library "magic-setup") "loaded")))
        (insert (format "  llm-kit            %s\n"
                        (cond ((and server (plist-get server :version))
                               (format "%s · connected" (plist-get server :version)))
                              ((magic-setup--process) "connected")
                              (t "not connected"))))
        (insert (format "  Helper command     %S\n"
                        (ignore-errors (magic-setup--command))))
        (insert (format "  Config file        %s\n" magic-setup-config-file))
        (insert (format "  Configured endpoints %s\n"
                        (if endpoints (length endpoints) "unknown")))
        (insert (format "  Available models   %s\n"
                        (if models (length models) "unknown")))
        (insert (format "  Configured tiers   %s\n" (hash-table-count tiers)))
        (insert (format "  Unresolved tiers   %s\n\n"
                        (if unresolved (length unresolved) 0)))
        (insert "Tier mappings\n")
        (if (zerop (hash-table-count tiers))
            (insert "  (none configured)\n")
          (maphash (lambda (name value)
                     (insert (format "  %-22s -> %s%s\n" name
                                     (magic-setup--render-mapping value)
                                     (if (gethash name declared) "" "  [not declared]"))))
                   tiers))
        (when unresolved
          (insert "\nDeclared tiers needing a mapping\n")
          (dolist (name (sort unresolved #'string<))
            (insert (format "  %s\n" name))))
        (insert "\nActions\n")
        (insert "  t  Configure tiers\n")
        (insert "  m  List models\n")
        (insert "  c  Check configuration\n")
        (insert "  d  Describe effective environment\n")
        (insert "  g  Refresh\n")
        (insert "  q  Quit\n")
        (goto-char (point-min)))
      buf)))

(defvar-keymap magic-setup-mode-map
  :parent special-mode-map
  "t" #'magic-configure-tiers
  "m" #'magic-list-models
  "c" #'magic-check-configuration
  "d" #'magic-describe-environment
  "g" #'magic-setup
  "q" #'quit-window)

(define-derived-mode magic-setup-mode special-mode "Magic Setup"
  "Revisitable setup and status for MagicELISP.")

;;;###autoload
(defun magic-setup ()
  "Open the guided, revisitable MagicELISP setup and status interface."
  (interactive)
  (magic-setup--start)
  (magic-setup--load-config)
  (when (and (called-interactively-p 'interactive)
             (zerop (hash-table-count (magic-setup--tier-table)))
             (y-or-n-p "No tier mappings are configured. Configure tiers now? "))
    (magic-configure-tiers))
  (setq magic-setup--provider (magic-llmkit-stdio-provider)
        magic-provider magic-setup--provider)
  (let ((buf (magic-setup--buffer)))
    (pop-to-buffer-same-window buf)
    (message "MagicELISP setup ready. Actions: t tiers, m models, c check, d describe, q quit.")
    buf))

;;;###autoload
(defun magic-describe-environment ()
  "Display the effective MagicELISP and llm-kit configuration."
  (interactive)
  (let ((models (ignore-errors (magic-setup--model-rows)))
        (tiers (magic-setup--tier-table))
        (declared (magic-setup--declared-tiers)))
    (with-help-window "*Magic environment*"
      (with-current-buffer standard-output
        (insert "MagicELISP environment\n\n")
        (insert (format "Config file       %s\n" magic-setup-config-file))
        (insert (format "llm-kit command   %S\n" (ignore-errors (magic-setup--command))))
        (insert (format "Helper process    %s\n"
                        (if (magic-setup--process) "running" "not running")))
        (insert (format "Provider          %s\n"
                        (if magic-provider "configured" "none")))
        (insert (format "Template path     %s\n" (or (magic-env :template-path) "library default")))
        (insert (format "Models available  %s\n\n" (if models (length models) "unknown")))
        (insert "Tier mappings\n")
        (if (zerop (hash-table-count tiers))
            (insert "  (none configured)\n")
          (maphash (lambda (name value)
                     (insert (format "  %-22s -> %s%s\n" name
                                     (magic-setup--render-mapping value)
                                     (if (gethash name declared) "" "  [not declared]"))))
                   tiers))
        (insert "\nDeclared tiers without a mapping\n")
        (let ((missing nil))
          (maphash (lambda (name _syms)
                     (unless (gethash name tiers) (push name missing)))
                   declared)
          (if missing
              (dolist (name (sort missing #'string<))
                (insert (format "  %s\n" name)))
            (insert "  (none)\n")))))))

;;;###autoload
(defun magic-check-configuration ()
  "Check the helper, configured models and tier mappings without inference."
  (interactive)
  (let ((problems nil) (models nil))
    (unless (ignore-errors (magic-setup--command))
      (push "llm-kit command is not configured or discoverable" problems))
    (unless (magic-setup--process)
      (condition-case err
          (magic-setup--start)
        (error (push (format "Cannot start llm-kit helper: %s" (error-message-string err)) problems))))
    (when (magic-setup--process)
      (setq models (condition-case err
                       (magic-setup--model-rows)
                     (error (push (format "Cannot list models: %s" (error-message-string err)) problems)
                            nil))))
    (let* ((labels (mapcar #'magic-setup--model-label models))
           (tiers (magic-setup--tier-table))
           (declared (magic-setup--declared-tiers)))
      (maphash
       (lambda (name value)
         (unless (magic-setup--disabled-p value)
           (let ((entries (cond ((vectorp value) (append value nil))
                                ((listp value) (if (and (consp (car value)) (stringp (car (car value))))
                                                   (append value nil)
                                                 value))
                                (t (list value)))))
             (dolist (entry entries)
               (when (and models
                          (not (member (if (stringp entry) entry (format "%s" entry)) labels)))
                 (push (format "Tier %s references unknown/unconfigured model %S" name entry) problems))))))
       tiers)
      (maphash (lambda (name _)
                 (unless (gethash name tiers)
                   (push (format "Declared tier %s has no mapping" name) problems)))
               declared))
    (with-help-window "*Magic configuration check*"
      (with-current-buffer standard-output
        (if problems
            (progn (insert "Configuration issues:\n")
                   (dolist (problem (nreverse problems))
                     (insert (format "  - %s\n" problem))))
          (insert "Configuration OK.\n"))))
    (not problems)))

(provide 'magic-setup)
;;; magic-setup.el ends here
