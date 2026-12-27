;;; magic-setup.el --- Guided provider and tier setup for MagicELISP -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Guided first-run setup, passive status inspection, provider authentication
;; delegation and tier editing for MagicELISP.  The local llm-kit helper is
;; owned by this Emacs process and speaks JSON-RPC 2.0 over stdio.  Provider
;; credentials and login flows live in llm-kit; MagicELISP stores only tier
;; overrides in its private configuration file.  Opening setup performs no
;; inference, token refresh, login start, or external credential-store write.

;;; Code:
(require 'cl-lib)
(require 'json)
(require 'jsonrpc)
(require 'magic)
(require 'subr-x)

(declare-function magic-library-catalog "magic-library" ())
(declare-function magic-library-prepare "magic-library" (name context))
(declare-function magic-library-root "magic-library" ())
(declare-function magic-studio-invoke-prepared "magic-studio-prepared" (item))
(declare-function magic-studio-prepared-digest "magic-studio-prepared" (item))
(declare-function magic-studio-prepared-json "magic-studio-prepared" (item))

(defgroup magic-setup nil
  "Guided configuration for MagicELISP."
  :group 'magic)

(defconst magic-setup-client-version "0.3.10.1"
  "MagicELISP version reported to llm-kit.")

(defconst magic-setup-config-version 2
  "Current MagicELISP private configuration schema version.")

(defcustom magic-setup-config-directory
  (expand-file-name "magicelisp"
                    (or (getenv "XDG_CONFIG_HOME")
                        (expand-file-name "~/.config")))
  "Directory holding private MagicELISP configuration."
  :type 'directory :group 'magic-setup)

(defcustom magic-setup-config-file
  (expand-file-name "config.json" magic-setup-config-directory)
  "Private configuration file for MagicELISP tier overrides."
  :type 'file :group 'magic-setup)

(defcustom magic-setup-llmkit-command nil
  "Command list used to start llm-kit's stdio helper.
Nil discovers the `llmkit' executable in `exec-path', or reads
MAGIC_LLMKIT_COMMAND as a shell-quoted command."
  :type '(choice (const nil) (repeat string) string) :group 'magic-setup)

(defcustom magic-setup-request-timeout 600
  "Timeout in seconds for an inference request to the local llm-kit helper."
  :type 'number :group 'magic-setup)

(defcustom magic-setup-login-poll-delay-function #'sit-for
  "Function used to wait between device-code login polls.
Called with the polling interval in seconds.  Tests and unusual hosts can
replace this with a non-blocking or bounded wait."
  :type 'function :group 'magic-setup)

(defconst magic-setup--standard-tiers
  '(("generation" "Generation" "General Atom calls")
    ("decision" "Decision" "Native Decision Atoms")
    ("summarize" "Summarization / inheritance" "Lower-cost tier or alias")
    ("local" "Private / local" "Local-only models")
    ("expensive" "Expensive / disabled" "Costly fallback or disabled"))
  "Standard tier slots presented during guided setup.")

(defvar magic-setup--connection nil "Current jsonrpc connection, or nil.")
(defvar magic-setup--provider nil "Provider closure created by this module.")
(defvar magic-setup--config nil "Last loaded configuration alist.")
(defvar magic-setup--server-info nil "Server info returned by llm-kit initialize.")
(defvar magic-setup--base-tiers nil "Base tier mappings captured before config load.")
(defvar magic-setup--base-captured nil "Non-nil once base tiers were captured.")
(defvar magic-setup--overrides (make-hash-table :test 'equal)
  "User tier overrides currently loaded from private configuration.")
(defvar magic-setup--annotation-cache nil
  "Hash table mapping model labels to availability for completion annotations.")
(defvar magic-setup--login-session nil "Active login session id, if any.")

;;;; Connection and JSON-RPC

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

(defun magic-setup--make-connection (&rest args)
  "Construct a JSON-RPC connection with event logging disabled.
Use the option supported by the loaded jsonrpc library."
  (condition-case err
      (apply #'make-instance 'jsonrpc-process-connection
             :events-buffer-config '(:size 0 :format short) args)
    (invalid-slot-name
     (unless (eq (nth 2 err) :events-buffer-config)
       (signal (car err) (cdr err)))
     (apply #'make-instance 'jsonrpc-process-connection
            :events-buffer-scrollback-size 0 args))))

(defun magic-setup--start ()
  "Start or return the local llm-kit stdio connection."
  (if (and magic-setup--connection (magic-setup--process))
      magic-setup--connection
    (let* ((command (magic-setup--command))
           ;; jsonrpc.el kills and replaces " *llmkit stderr*" during setup.
           ;; Keep the actual helper's stderr pipe alive until shutdown.
           (stderr (generate-new-buffer " *magic-setup llmkit stderr*"))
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
                                           (eq (ignore-errors
                                                 (jsonrpc--process magic-setup--connection))
                                               p))
                                  (setq magic-setup--connection nil)))))))
      (setq magic-setup--connection
            (magic-setup--make-connection
             :name "llmkit"
             :process proc
             :request-dispatcher #'ignore
             :notification-dispatcher #'ignore
             :on-shutdown
             (lambda (connection)
               (when (eq connection magic-setup--connection)
                 (setq magic-setup--connection nil))
               (when (buffer-live-p stderr)
                 (ignore-errors (kill-buffer stderr)))
               (when-let ((events (get-buffer "*llmkit events*")))
                 (ignore-errors (kill-buffer events))))))
      (setq magic-setup--server-info
            (jsonrpc-request magic-setup--connection 'initialize
                             (list :clientInfo (list :name "MagicELISP"
                                                     :version magic-setup-client-version))
                             :timeout 30))
      magic-setup--connection)))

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
   ((and (listp value) (keywordp (car-safe value)))
    (let (result)
      (cl-loop for (key val) on value by #'cddr
               do (push (cons (intern (substring (symbol-name key) 1))
                              (magic-setup--wire-value val))
                        result))
      (nreverse result)))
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

(defun magic-setup--json-false-p (value)
  (or (eq value :json-false) (eq value :false)))

(defun magic-setup--bool (value)
  (and value (not (magic-setup--json-false-p value)) t))

(defun magic-setup--request (method params &optional timeout)
  "Call llm-kit stdio METHOD with PARAMS and return decoded result."
  (condition-case err
      (jsonrpc-request (magic-setup--start) method params :timeout (or timeout 60))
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

(defun magic-setup--providers ()
  "Return provider descriptor plists from llm-kit (passive)."
  (let ((result (magic-setup--request 'providers '() 30)))
    (append (plist-get result :providers) nil)))

(defun magic-setup--auth-status ()
  "Return passive credential status from llm-kit."
  (magic-setup--request 'auth/status '() 30))

(defun magic-setup--endpoint-configure (payload)
  "Configure an endpoint or credential in llm-kit without inference."
  (let ((result (magic-setup--request
                 'endpoint/configure
                 (list :endpoint (magic-setup--wire-value payload))
                 30)))
    (unless (eq (plist-get result :ok) t)
      (user-error "Endpoint configuration failed: %s"
                  (or (plist-get result :error) result)))
    result))

;;; Provider callback and lifecycle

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

(defun magic-setup--install-provider ()
  "Set `magic-provider' to the local llm-kit stdio provider."
  (setq magic-setup--provider (magic-llmkit-stdio-provider)
        magic-provider magic-setup--provider))

;;;###autoload
(defun magic-connect ()
  "Connect MagicELISP to the local llm-kit helper using saved configuration.
This starts the helper if needed and sets `magic-provider'.  No inference or
network provider call is performed."
  (interactive)
  (magic-setup--start)
  (magic-setup--load-config)
  (magic-setup--install-provider)
  (message "MagicELISP connected to llm-kit stdio (%s)"
           (or (magic-env :tiers) "no tier overrides")))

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

;;;; Tier mapping representation (structured internally, model:endpoint on screen)

(defun magic-setup--alist-get (key alist)
  (cond
   ((and (listp alist) (consp (car-safe alist)) (not (keywordp (car alist))))
    (let ((cell (assq key alist)))
      (if cell (cdr cell)
        (let ((string-key (symbol-name key)))
          (cdr (assoc string-key alist))))))
   (t nil)))

(defun magic-setup--binding-fields (value)
  "Return (MODEL . ENDPOINT) strings for structured binding VALUE."
  (cond
   ((and (listp value) (or (consp (car-safe value)) (keywordp (car-safe value))))
    (let ((model (or (magic-setup--alist-get 'model_id value)
                     (magic-setup--alist-get 'model value)
                     (plist-get value :model_id)
                     (plist-get value :model)))
          (endpoint (or (magic-setup--alist-get 'endpoint_id value)
                        (magic-setup--alist-get 'endpoint value)
                        (plist-get value :endpoint_id)
                        (plist-get value :endpoint))))
      (when (and (stringp model) (stringp endpoint)
                 (not (string-empty-p model)) (not (string-empty-p endpoint)))
        (cons model endpoint))))
   (t nil)))

(defun magic-setup--make-binding (model endpoint)
  "Build the canonical structured binding for MODEL and ENDPOINT."
  `((model_id . ,model) (endpoint_id . ,endpoint)))

(defun magic-setup--binding-label (value)
  (if-let ((fields (magic-setup--binding-fields value)))
      (format "%s:%s" (car fields) (cdr fields))
    (cond ((stringp value) value)
          ((null value) "")
          (t (format "%s" value)))))

(defun magic-setup--endpoint-ids (&optional models)
  (delete-dups
   (cl-loop for row in (or models (ignore-errors (magic-setup--model-rows)))
            for endpoint = (plist-get row :endpoint_id)
            when (stringp endpoint) collect endpoint)))

(defun magic-setup--parse-binding-string (input &optional endpoints allow-unknown)
  "Parse user-facing model:endpoint INPUT into a structured binding.
ENDPOINTS is the known endpoint-id list.  The suffix matching prevents colons
inside model ids (for example qwen:32b:local) from being split ambiguously."
  (let* ((text (string-trim input))
         (endpoint-ids (sort (delete-dups (append endpoints nil))
                             (lambda (a b) (> (length a) (length b))))))
    (unless (string-empty-p text)
      (let (found)
        (cl-loop for endpoint in endpoint-ids
                 for suffix = (concat ":" endpoint)
                 when (and (not found)
                           (string-suffix-p suffix text)
                           (> (length text) (length suffix)))
                 do (setq found (magic-setup--make-binding
                                 (substring text 0 (- (length text) (length suffix)))
                                 endpoint)))
        (unless found
          (cl-loop for endpoint in endpoint-ids
                   for prefix = (concat endpoint ":")
                   when (and (not found)
                             (string-prefix-p prefix text)
                             (> (length text) (length prefix)))
                   do (setq found (magic-setup--make-binding
                                   (substring text (length prefix))
                                   endpoint))))
        (cond
         (found found)
         (allow-unknown
          (let ((colon (cl-position ?: text :from-end t)))
            (when (and colon (> colon 0) (< colon (1- (length text))))
              (magic-setup--make-binding
               (substring text 0 colon)
               (substring text (1+ colon))))))
         (t (signal 'magic-error
                    (list (format "Binding %S must be model:endpoint using a known endpoint" text)
                          endpoint-ids))))))))

(defun magic-setup--normalize-binding (value &optional endpoints allow-unknown)
  (if-let ((fields (magic-setup--binding-fields value)))
      (magic-setup--make-binding (car fields) (cdr fields))
    (cond ((stringp value)
           (magic-setup--parse-binding-string value endpoints allow-unknown))
          (t (signal 'magic-error (list "Invalid structured model binding" value))))))

(defun magic-setup--disabled-p (value)
  (or (eq value :disabled)
      (and (listp value) (eq (magic-setup--alist-get 'disabled value) t))))

(defun magic-setup--inherit-p (value)
  (or (eq value :inherit)
      (and (listp value) (eq (magic-setup--alist-get 'inherit value) t))))

(defun magic-setup--alias-target (value)
  (when (and (listp value) (not (stringp value)))
    (let ((target (magic-setup--alist-get 'alias value)))
      (when (and (stringp target) (not (string-empty-p target)))
        target))))

(defun magic-setup--candidates-value (value)
  (cond
   ((and (listp value) (not (stringp value))
         (magic-setup--alist-get 'candidates value))
    (append (magic-setup--alist-get 'candidates value) nil))
   ((and (listp value) (not (stringp value))
         (magic-setup--alist-get 'bindings value))
    (append (magic-setup--alist-get 'bindings value) nil))
   ((vectorp value) (append value nil))
   ((and (listp value) (consp (car-safe value))
         (not (assq 'disabled value)) (not (assq 'alias value)))
    value)
   (t nil)))

(defun magic-setup--fallthrough-target (value)
  (when (and (listp value) (not (stringp value)))
    (let ((target (magic-setup--alist-get 'fallthrough value)))
      (when (and (stringp target) (not (string-empty-p target)))
        target))))

(defun magic-setup--normalize-tier-value (value &optional endpoints allow-unknown)
  "Normalize stored or legacy VALUE into a canonical override object."
  (cond
   ((or (null value) (magic-setup--inherit-p value)) :inherit)
   ((magic-setup--disabled-p value) '((disabled . t)))
   ((magic-setup--alias-target value)
    `((alias . ,(magic-setup--alias-target value))))
   ((stringp value)
    (if (string-match-p ":" value)
        `((candidates . ,(vector (magic-setup--parse-binding-string
                                  value endpoints allow-unknown))))
      (if (string-empty-p (string-trim value))
          :inherit
        `((alias . ,(string-trim value))))))
   ((magic-setup--candidates-value value)
    (let* ((raw (magic-setup--candidates-value value))
           (bindings
            (vconcat
             (mapcar (lambda (item)
                       (magic-setup--normalize-binding item endpoints allow-unknown))
                     raw)))
           (fallthrough (magic-setup--fallthrough-target value)))
      (if (zerop (length bindings))
          :inherit
        `((candidates . ,bindings)
          ,@(when fallthrough `((fallthrough . ,fallthrough)))))))
   (t (signal 'magic-error (list "Invalid tier mapping value" value)))))

(defun magic-setup--render-binding (value)
  (magic-setup--binding-label value))

(defun magic-setup--render-mapping (value)
  "Render a canonical tier mapping for display."
  (cond
   ((or (null value) (magic-setup--inherit-p value)) "inherit")
   ((magic-setup--disabled-p value) "disabled")
   ((magic-setup--alias-target value) (format "@%s" (magic-setup--alias-target value)))
   ((magic-setup--candidates-value value)
    (let ((items (mapcar #'magic-setup--render-binding (magic-setup--candidates-value value)))
          (fallthrough (magic-setup--fallthrough-target value)))
      (concat (mapconcat #'identity items ", ")
              (if fallthrough (format " -> %s" fallthrough) ""))))
   ((stringp value) value)
   (t (format "%s" value))))

(defun magic-setup--parse-mapping (input &optional endpoints)
  "Parse tier editor INPUT into a canonical override object.
Empty/`inherit' removes an override; `!' or `disabled' disables it;
`@name' aliases another tier; a comma-separated model:endpoint list preserves
order; `bindings -> tier' appends fall-through inheritance."
  (let ((trimmed (string-trim input)))
    (cond
     ((or (string-empty-p trimmed) (equal trimmed "inherit")
          (equal trimmed ":inherit"))
      :inherit)
     ((or (equal trimmed "!") (equal trimmed "disabled"))
      '((disabled . t)))
     ((string-prefix-p "@" trimmed)
      (let ((target (string-trim (substring trimmed 1))))
        (when (string-empty-p target)
          (user-error "Alias needs a target tier name"))
        `((alias . ,target))))
     (t
      (let ((fallthrough nil) (body trimmed))
        (when (string-match "\\(?:->\\|=>\\)\\s-*\\([A-Za-z0-9_.-]+\\)\\s-*\\'" body)
          (setq fallthrough (match-string 1 body)
                body (substring body 0 (match-beginning 0))))
        (let ((pieces (mapcar #'string-trim (split-string body "," t))))
          (when (cl-some #'string-empty-p pieces)
            (user-error "Empty candidate in tier mapping"))
          (when (and (null pieces) (null fallthrough))
            (user-error "Tier mapping is empty"))
          (let ((bindings
                 (vconcat
                  (mapcar (lambda (piece)
                            (magic-setup--parse-binding-string piece endpoints nil))
                          pieces))))
            (when (and fallthrough (zerop (length bindings)))
              (user-error "Fall-through requires at least one candidate"))
            `((candidates . ,bindings)
              ,@(when fallthrough `((fallthrough . ,fallthrough)))))))))))

(defun magic-setup--tier-table ()
  "Return hash table of effective tier mappings."
  (let ((table (make-hash-table :test 'equal)))
    (dolist (entry (append (magic-env :tiers) nil))
      (when (and (consp entry) (or (stringp (car entry)) (symbolp (car entry))))
        (puthash (if (symbolp (car entry)) (symbol-name (car entry)) (car entry))
                 (cdr entry) table)))
    table))

(defun magic-setup--override-table ()
  "Return a copy of the user override table."
  (let ((table (make-hash-table :test 'equal)))
    (maphash (lambda (key value) (puthash key (copy-tree value) table))
             magic-setup--overrides)
    table))

(defun magic-setup--base-table ()
  (let ((table (make-hash-table :test 'equal)))
    (dolist (entry (append magic-setup--base-tiers nil))
      (when (and (consp entry))
        (puthash (format "%s" (car entry)) (cdr entry) table)))
    table))

(defun magic-setup--effective-value (name overrides)
  "Return effective mapping for tier NAME given OVERRIDES."
  (let ((override (gethash name overrides)))
    (cond
     ((magic-setup--inherit-p override)
      (gethash name (magic-setup--base-table)))
     ((magic-setup--disabled-p override) override)
     (override override)
     (t (gethash name (magic-setup--base-table))))))

(defun magic-setup--apply-overrides ()
  "Apply `magic-setup--overrides' over base tiers into `magic-env'."
  (let ((effective nil))
    (maphash (lambda (name value)
               (let ((normalized (magic-setup--normalize-tier-value value nil t)))
                 (unless (magic-setup--inherit-p normalized)
                   ;; Native json-serialize requires symbol object keys; llm-kit
                   ;; sees their string names on the JSON wire.
                   (push (cons (intern name) normalized) effective))))
             magic-setup--overrides)
    (dolist (entry (append magic-setup--base-tiers nil))
      (when (consp entry)
        (let* ((name (if (symbolp (car entry)) (symbol-name (car entry))
                       (format "%s" (car entry))))
               (key (intern name))
               (normalized (magic-setup--normalize-tier-value (cdr entry) nil t)))
          (unless (or (magic-setup--inherit-p normalized) (assq key effective))
            (push (cons key normalized) effective)))))
    (setq magic-env
          (plist-put (copy-sequence magic-env) :tiers
                     (sort effective
                           (lambda (a b) (string< (symbol-name (car a))
                                                 (symbol-name (car b)))))))))

(defun magic-setup--load-raw-config ()
  (when (file-readable-p magic-setup-config-file)
    (condition-case err
        (with-temp-buffer
          (insert-file-contents magic-setup-config-file)
          (json-parse-string (buffer-string)
                             :object-type 'alist
                             :array-type 'array
                             :null-object nil
                             :false-object nil))
      (error (message "Ignoring unreadable MagicELISP config: %s"
                      (error-message-string err))
             nil))))

(defun magic-setup--load-config ()
  "Load private overrides into `magic-setup--overrides' and `magic-env'.
Only user overrides are stored in the file; base environment tiers stay
inherited.  Legacy version 1 effective tables are migrated in memory."
  (unless magic-setup--base-captured
    (setq magic-setup--base-tiers (copy-tree (magic-env :tiers))
          magic-setup--base-captured t))
  (let* ((config (magic-setup--load-raw-config))
         (raw-tiers (and config (alist-get 'tiers config)))
         (endpoints (ignore-errors
                      (magic-setup--endpoint-ids
                       (magic-setup--model-rows))))
         (version (or (and config (alist-get 'version config)) 1))
         (overrides (make-hash-table :test 'equal)))
    (dolist (entry (append raw-tiers nil))
      (when (and (consp entry)
                 (or (stringp (car entry)) (symbolp (car entry))))
        (let* ((name (if (symbolp (car entry)) (symbol-name (car entry)) (car entry)))
               (value (magic-setup--normalize-tier-value
                       (cdr entry) endpoints (< version 2))))
          (unless (magic-setup--inherit-p value)
            (puthash name value overrides)))))
    (setq magic-setup--overrides overrides
          magic-setup--config
          `((version . ,magic-setup-config-version)
            (tiers . ,(magic-setup--overrides-alist overrides))))
    (magic-setup--apply-overrides)
    config))

(defun magic-setup--overrides-alist (overrides)
  (let (entries)
    (maphash (lambda (name value)
               (let ((normalized (magic-setup--normalize-tier-value value nil t)))
                 (unless (magic-setup--inherit-p normalized)
                   (push (cons name normalized) entries))))
             overrides)
    (sort entries (lambda (a b) (string< (car a) (car b))))))

(defun magic-setup--save-config (overrides)
  "Save only OVERRIDES privately and update effective `magic-env' tiers."
  (make-directory magic-setup-config-directory t)
  (set-file-modes magic-setup-config-directory #o700)
  (let* ((entries (magic-setup--overrides-alist overrides))
         (document `((version . ,magic-setup-config-version)
                     (tiers . ,entries)))
         (temp (make-temp-file (expand-file-name ".config-" magic-setup-config-directory))))
    (setq magic-setup--config document
          magic-setup--overrides
          (let ((table (make-hash-table :test 'equal)))
            (dolist (entry entries)
              (puthash (car entry) (copy-tree (cdr entry)) table))
            table))
    (unwind-protect
        (progn
          (with-temp-file temp
            (insert (magic--cj document) "\n"))
          (set-file-modes temp #o600)
          (rename-file temp magic-setup-config-file t))
      (when (file-exists-p temp) (delete-file temp))))
  (magic-setup--apply-overrides)
  magic-setup-config-file)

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

;;;; Model browsing and completion

(defun magic-setup--model-label (row)
  (format "%s:%s" (plist-get row :id) (plist-get row :endpoint_id)))

(defun magic-setup--model-availability (row)
  (let ((value (plist-get row :availability)))
    (cond ((stringp value) value)
          ((symbolp value) (symbol-name value))
          (t "catalogued"))))

(defun magic-setup--availability-annotation (availability)
  (cond
   ((equal availability "verified") "verified")
   ((equal availability "usable") "usable")
   ((equal availability "authentication_required") "auth required")
   ((equal availability "quota_exhausted") "quota exhausted")
   ((equal availability "unavailable") "unavailable")
   ((equal availability "error") "verification failed")
   (t availability)))

(defun magic-setup--annotate-model (candidate)
  (when (hash-table-p magic-setup--annotation-cache)
    (when-let ((availability (gethash candidate magic-setup--annotation-cache)))
      (format "  [%s]" (magic-setup--availability-annotation availability)))))

(defun magic-setup--completion-properties (rows)
  (let ((cache (make-hash-table :test 'equal)))
    (dolist (row rows)
      (puthash (magic-setup--model-label row)
               (magic-setup--model-availability row)
               cache))
    (setq magic-setup--annotation-cache cache))
  (list :annotation-function #'magic-setup--annotate-model))

(defun magic-setup--model-status-summary (row)
  (format "%s (%s; credential %s%s)"
          (or (plist-get row :display_name) (plist-get row :id))
          (magic-setup--availability-annotation
           (magic-setup--model-availability row))
          (or (plist-get row :credential_status) "unknown")
          (if (magic-setup--bool (plist-get row :verified)) "; verified" "")))

(defun magic-setup--read-model (prompt &optional rows allow-empty)
  "Read a model using ordinary Emacs completion.
Returns a structured binding alist, or nil when ALLOW-EMPTY is non-nil and
the user submits empty input."
  (let* ((rows (or rows (magic-setup--model-rows)))
         (labels (mapcar #'magic-setup--model-label rows))
         (properties (magic-setup--completion-properties rows))
         (completion-extra-properties properties)
         (choice (completing-read prompt labels nil (not allow-empty) nil nil)))
    (cond
     ((and allow-empty (string-empty-p (string-trim choice))) nil)
     ((member choice labels)
      (let ((row (cl-find choice rows
                          :key #'magic-setup--model-label :test #'equal)))
        (magic-setup--make-binding (plist-get row :id)
                                   (plist-get row :endpoint_id))))
     (t (magic-setup--parse-binding-string
         choice (magic-setup--endpoint-ids rows) nil)))))

;;;###autoload
(defun magic-browse-models ()
  "Browse llm-kit models with ordinary Emacs completion.
Availability is shown as completion annotation and in the detail view."
  (interactive)
  (magic-setup--start)
  (let* ((rows (magic-setup--model-rows))
         (binding (magic-setup--read-model "Model: " rows nil))
         (fields (magic-setup--binding-fields binding))
         (model (car fields))
         (endpoint (cdr fields))
         (row (cl-find-if (lambda (r)
                            (and (equal (plist-get r :id) model)
                                 (equal (plist-get r :endpoint_id) endpoint)))
                          rows)))
    (with-help-window "*Magic model*"
      (with-current-buffer standard-output
        (if (null row)
            (insert "Model is not in the catalogue.  It can still be used as a custom model if the endpoint allows it.\n")
          (insert (format "Model:endpoint      %s\n" (magic-setup--model-label row)))
          (insert (format "Display name        %s\n" (or (plist-get row :display_name) "unknown")))
          (insert (format "Availability        %s\n"
                          (magic-setup--availability-annotation
                           (magic-setup--model-availability row))))
          (insert (format "Reason              %s\n"
                          (or (plist-get row :availability_reason) "unknown")))
          (insert (format "Catalogued          %s\n"
                          (if (magic-setup--bool (plist-get row :catalogued)) "yes" "no")))
          (insert (format "Credential required %s\n"
                          (if (magic-setup--bool (plist-get row :credential_required)) "yes" "no")))
          (insert (format "Credential state    %s\n"
                          (or (plist-get row :credential_status) "unknown")))
          (insert (format "Reachable           %s\n"
                          (let ((reachable (plist-get row :reachable)))
                            (cond ((eq reachable t) "yes")
                                  ((magic-setup--json-false-p reachable) "no")
                                  ((null reachable) "unknown")
                                  (t (format "%s" reachable))))))
          (insert (format "Verified            %s\n"
                          (if (magic-setup--bool (plist-get row :verified)) "yes" "no")))
          (insert (format "Quota exhausted     %s\n"
                          (if (magic-setup--bool (plist-get row :quota_exhausted)) "yes" "no")))
          (insert (format "Context tokens      %s\n"
                          (or (plist-get row :context_window_tokens) "unknown")))
          (insert "\n"))
        (insert "Selection binding (structured internally):\n")
        (insert (format "  %S\n" binding))))
    binding))

(defun magic-setup--render-models-buffer (rows)
  (let ((buf (get-buffer-create "*Magic models*")))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert "Catalogued models and current availability\n\n")
        (insert (format "%-48s %-22s %-14s %-10s %s\n"
                        "Model:endpoint" "Availability" "Credential" "Verified" "Context"))
        (dolist (row rows)
          (insert (format "%-48s %-22s %-14s %-10s %s\n"
                          (magic-setup--model-label row)
                          (magic-setup--availability-annotation
                           (magic-setup--model-availability row))
                          (or (plist-get row :credential_status) "unknown")
                          (if (magic-setup--bool (plist-get row :verified)) "yes" "no")
                          (or (plist-get row :context_window_tokens) "unknown"))))
        (when (null rows) (insert "No models are catalogued.\n"))))
    buf))

;;;###autoload
(defun magic-list-models ()
  "Display catalogue models with availability and credential distinctions."
  (interactive)
  (magic-setup--start)
  (let* ((rows (ignore-errors (magic-setup--model-rows)))
         (buf (magic-setup--render-models-buffer rows)))
    (with-current-buffer buf
      (special-mode)
      (setq-local revert-buffer-function (lambda (_ignore-auto _noconfirm)
                                           (magic-list-models))))
    (display-buffer buf)
    rows))

;;;; Interactive tier editing

(defun magic-setup--tier-suggestion-for (name overrides)
  (gethash name overrides))

(defun magic-setup--tier-source-label (name &optional overrides)
  (let ((override (gethash name (or overrides magic-setup--overrides)))
        (base (gethash name (magic-setup--base-table))))
    (cond
     ((magic-setup--inherit-p override) "inherited base")
     ((magic-setup--disabled-p override) "override: disabled")
     (override "override")
     (base "base environment")
     (t "unset"))))

(defun magic-setup--select-candidates (models endpoints)
  "Select candidate bindings in rank order with completion."
  (ignore endpoints)
  (let (bindings (more t))
    (while more
      (let ((binding (magic-setup--read-model
                      "Candidate model (empty finishes): " models t)))
        (if (null binding)
            (setq more nil)
          (push binding bindings)
          (message "Selected candidate %s (position %d)"
                   (magic-setup--binding-label binding)
                   (length bindings)))))
    (vconcat (nreverse bindings))))

(defun magic-setup--read-tier-action (name effective source)
  (let* ((options
          '(("skip" . "keep current")
            ("choose" . "choose ordered candidates with model completion")
            ("text" . "edit model:endpoint list as text")
            ("alias" . "inherit another tier (@name alias)")
            ("fallthrough" . "append another tier after this tier")
            ("clear" . "remove override and inherit base/unset")
            ("disable" . "disable explicitly")))
         (choice (completing-read
                  (format "Tier %s [%s] currently %s: "
                          name source (magic-setup--render-mapping effective))
                  (mapcar #'car options) nil t nil nil "skip")))
    choice))

(defun magic-setup--edit-tier (name models endpoints overrides declared)
  "Edit one tier override in OVERRIDES.  Return non-nil when changed."
  (let* ((effective (magic-setup--effective-value name overrides))
         (source (magic-setup--tier-source-label name overrides))
         (used (gethash name declared))
         (action (magic-setup--read-tier-action
                  (if used (format "%s [used by %d Atoms]" name (length (delete-dups used)))
                    name)
                  effective source)))
    (pcase action
      ("skip" nil)
      ("choose"
       (let ((selected (magic-setup--select-candidates models endpoints)))
         (if (zerop (length selected))
             (progn (message "No candidates selected; tier unchanged") nil)
           (let ((fallthrough (magic-setup--fallthrough-target effective)))
             (puthash name
                      `((candidates . ,selected)
                        ,@(when fallthrough `((fallthrough . ,fallthrough))))
                      overrides)
             t))))
      ("text"
       (let* ((default (unless (magic-setup--inherit-p effective)
                         (magic-setup--render-mapping effective)))
              (input (read-string
                      (format "Tier %s mapping (empty inherit; ! disable; @alias; model:endpoint, ...; -> tier): "
                              name)
                      default))
              (parsed (magic-setup--parse-mapping input endpoints)))
         (if (magic-setup--inherit-p parsed)
             (remhash name overrides)
           (puthash name parsed overrides))
         t))
      ("alias"
       (let* ((candidates (sort
                           (delete-dups
                            (append
                             (hash-table-keys overrides)
                             (hash-table-keys (magic-setup--declared-tiers))
                             (hash-table-keys (magic-setup--tier-table))))
                           #'string<))
              (candidates (delete name candidates))
              (target (completing-read
                       (format "Tier %s inherits candidates from: " name)
                       candidates nil nil)))
         (when (string-empty-p (string-trim target))
           (user-error "Alias target is required"))
         (puthash name `((alias . ,(string-trim target))) overrides)
         t))
      ("fallthrough"
       (let ((candidates-value (magic-setup--candidates-value effective)))
         (unless candidates-value
           (user-error "Choose candidates for %s before setting fall-through" name))
         (let* ((names (sort (delete-dups
                              (append (hash-table-keys overrides)
                                      (hash-table-keys (magic-setup--declared-tiers))
                                      (hash-table-keys (magic-setup--tier-table))))
                             #'string<))
                (target (completing-read
                         (format "Tier %s falls through to (empty clears): " name)
                         (delete name names) nil nil)))
           (puthash name
                    `((candidates . ,(vconcat candidates-value))
                      ,@(unless (string-empty-p (string-trim target))
                          `((fallthrough . ,(string-trim target)))))
                    overrides)
           t)))
      ("clear" (remhash name overrides) t)
      ("disable" (puthash name '((disabled . t)) overrides) t)
      (_ nil))))

;;;###autoload
(defun magic-configure-tiers ()
  "Create or edit tier mappings for this MagicELISP environment.
Only user overrides are saved.  Candidate bindings are stored as structured
model/endpoint pairs while displayed as model:endpoint.  Leave empty to
inherit, or use ! for disabled, @tier for alias, and -> tier for fall-through."
  (interactive)
  (magic-setup--start)
  (magic-setup--load-config)
  (let* ((models (ignore-errors (magic-setup--model-rows)))
         (endpoints (magic-setup--endpoint-ids models))
         (declared (magic-setup--declared-tiers))
         (overrides (magic-setup--override-table))
         (names (sort (delete-dups
                       (append
                        (mapcar #'car magic-setup--standard-tiers)
                        (hash-table-keys declared)
                        (hash-table-keys overrides)))
                      #'string<)))
    (when models
      (message "Available models: use completion in the tier editor; %d catalogued" (length models)))
    (dolist (name names)
      (magic-setup--edit-tier name models endpoints overrides declared))
    (let ((extra ""))
      (while (not (string-empty-p
                   (setq extra (string-trim
                                (read-string "New tier name (empty to finish): ")))))
        (unless (string-empty-p extra)
          (magic-setup--edit-tier extra models endpoints overrides declared))))
    (magic-setup--save-config overrides)
    (message "Saved tier overrides to %s" magic-setup-config-file)
    overrides))

;;;; Guided setup: provider, local, subscription, API key, custom, inspect

(defun magic-setup--first-run-p ()
  (or (null (magic-setup--load-raw-config))
      (zerop (hash-table-count (magic-setup--tier-table)))))

(defun magic-setup--provider-label (provider)
  (format "%s (%s)"
          (plist-get provider :display_name)
          (let ((auth (plist-get provider :auth)))
            (or (plist-get auth :state) (plist-get provider :kind)))))

(defun magic-setup--choose-from (prompt entries label-fn)
  (let* ((labels (mapcar label-fn entries))
         (choice (completing-read prompt labels nil t)))
    (cl-find choice entries :key label-fn :test #'equal)))

(defun magic-setup--preferred-binding-from-provider (provider models)
  "Choose a sensible binding from PROVIDER descriptor and model ROWS."
  (let* ((endpoint-ids (mapcar (lambda (ep) (plist-get ep :id))
                               (append (plist-get provider :endpoints) nil)))
         (candidates (cl-remove-if-not
                      (lambda (row)
                        (member (plist-get row :endpoint_id) endpoint-ids))
                      models))
         (usable (cl-remove-if-not
                  (lambda (row)
                    (member (magic-setup--model-availability row)
                            '("usable" "verified")))
                  candidates))
         (row (or (car usable) (car candidates))))
    (when row
      (magic-setup--make-binding (plist-get row :id)
                                 (plist-get row :endpoint_id)))))

(defun magic-setup--show-login-instructions (start)
  (let ((buf (get-buffer-create "*Magic login*")))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert "MagicELISP provider sign-in\n\n")
        (insert (format "Provider       %s\n" (or (plist-get start :provider) "unknown")))
        (insert (format "Method         %s\n" (or (plist-get start :method) "unknown")))
        (when-let ((code (plist-get start :user_code)))
          (insert (format "User code      %s\n" code)))
        (when-let ((uri (or (plist-get start :verification_uri_complete)
                            (plist-get start :verification_uri))))
          (insert (format "Verification   %s\n" uri)))
        (when-let ((url (plist-get start :auth_url)))
          (insert (format "Authorization  %s\n" url)))
        (when-let ((instructions (plist-get start :instructions)))
          (insert (format "\n%s\n" instructions)))
        (insert "\nNo credential is stored until sign-in completes.\n"))
      (special-mode))
    (display-buffer buf)
    buf))

(defun magic-setup--login-cancel (session-id)
  (when (and session-id magic-setup--login-session)
    (ignore-errors
      (magic-setup--request 'auth/login/cancel (list :session_id session-id) 15)))
  (setq magic-setup--login-session nil))

(defun magic-setup-login (provider &optional method)
  "Run an interactive llm-kit login flow for PROVIDER using METHOD.
Provider-specific OAuth is implemented in llm-kit; this function only renders
instructions and polls/submits.  It never prints credential values."
  (magic-setup--start)
  (let* ((method (or method "device_code"))
         (start (magic-setup--request
                 'auth/login/start
                 (list :provider provider :method method)
                 600))
         (session-id (plist-get start :session_id))
         (result start)
         (completed nil))
    (setq magic-setup--login-session session-id)
    (magic-setup--show-login-instructions start)
    (unwind-protect
        (pcase method
          ("device_code"
           (while (not completed)
             (let ((interval (max 1 (or (plist-get result :interval) 5))))
               (funcall magic-setup-login-poll-delay-function interval))
             (setq result (magic-setup--request
                           'auth/login/poll
                           (list :session_id session-id)
                           30))
             (pcase (plist-get result :status)
               ("complete" (setq completed t))
               ("pending" nil)
               ("slow_down" nil)
               (_ (user-error "Login failed: %s"
                              (or (plist-get result :error)
                                  (plist-get result :status)))))))
          ("browser"
           (when-let ((url (plist-get start :auth_url)))
             (when (y-or-n-p "Open the authorization URL in your browser? ")
               (browse-url url)))
           (let* ((input (read-string "Paste the redirect URL or authorization code: "))
                  (submitted (magic-setup--request
                              'auth/login/submit
                              (list :session_id session-id :input input)
                              180)))
             (unless (equal (plist-get submitted :status) "complete")
               (user-error "Login did not complete: %s"
                           (or (plist-get submitted :error)
                               (plist-get submitted :status))))
             (setq result submitted completed t)))
          (_ (user-error "Unsupported login method %s" method)))
      (unless completed
        (magic-setup--login-cancel session-id))
      (unless completed
        (setq magic-setup--login-session nil)))
    (setq magic-setup--login-session nil)
    (let ((auth (or (plist-get result :auth_status)
                    (magic-setup--auth-status))))
      (message "Signed in to %s (%s)" provider
               (or (and (listp auth) (plist-get auth :state)) "configured"))
      auth)))

(defun magic-setup--after-provider-configured (preferred-binding)
  "Finish onboarding with offered tier mappings and the setup buffer."
  (magic-setup--load-config)
  (magic-setup--guided-tiers preferred-binding)
  (magic-setup--buffer))

(defun magic-setup--row-usable-p (row)
  "Return non-nil when model ROW is usable or verified."
  (and row
       (member (magic-setup--model-availability row)
               '("usable" "verified"))
       t))

(defun magic-setup--binding-equal-p (left right)
  (and (magic-setup--binding-fields left)
       (magic-setup--binding-fields right)
       (equal (magic-setup--make-binding
               (car (magic-setup--binding-fields left))
               (cdr (magic-setup--binding-fields left)))
              (magic-setup--make-binding
               (car (magic-setup--binding-fields right))
               (cdr (magic-setup--binding-fields right))))))

(defun magic-setup--guided-tiers (&optional preferred-binding)
  "Offer individually selectable tier suggestions without overwriting decisions.
Existing mappings are preserved unless the user explicitly accepts a specific
proposal.  Only usable or verified models are suggested; unavailable models
never cause a tier to be disabled or replaced."
  (magic-setup--start)
  (magic-setup--load-config)
  (let* ((models (ignore-errors (magic-setup--model-rows)))
         (providers (ignore-errors (magic-setup--providers)))
         (preferred-row
          (when preferred-binding
            (cl-find-if
             (lambda (row)
               (and (magic-setup--row-usable-p row)
                    (magic-setup--binding-equal-p
                     preferred-binding
                     (magic-setup--make-binding
                      (plist-get row :id)
                      (plist-get row :endpoint_id)))))
             models)))
         (preferred (and preferred-row
                         (magic-setup--make-binding
                          (plist-get preferred-row :id)
                          (plist-get preferred-row :endpoint_id))))
         (decision-predicate
          (lambda (row)
            (or (string-match-p "decision" (format "%s" (plist-get row :endpoint_id)))
                (string-match-p "decision" (format "%s" (plist-get row :id)))
                (let ((caps (plist-get row :capabilities)))
                  (and (sequencep caps)
                       (cl-some (lambda (cap) (equal cap "decisions"))
                                (append caps nil)))))))
         (decision-row
          (cl-find-if #'magic-setup--row-usable-p
                      (cl-remove-if-not decision-predicate models)))
         (local-provider-ids
          (cl-loop for p in providers
                   when (equal (plist-get p :kind) "local")
                   append (mapcar (lambda (ep) (plist-get ep :id))
                                  (append (plist-get p :endpoints) nil))))
         (local-predicate
          (lambda (row)
            (let ((endpoint (format "%s" (plist-get row :endpoint_id))))
              (or (member endpoint local-provider-ids)
                  (string-prefix-p "local" endpoint)))))
         (local-row
          (cl-find-if #'magic-setup--row-usable-p
                      (cl-remove-if-not local-predicate models)))
         (overrides (magic-setup--override-table))
         (proposals nil))
    (cl-labels
        ((proposal-value (slot value)
           (let* ((current (magic-setup--effective-value slot overrides))
                  (current-rendered
                   (magic-setup--render-mapping
                    (magic-setup--normalize-tier-value current nil t)))
                  (proposed-rendered
                   (magic-setup--render-mapping
                    (magic-setup--normalize-tier-value value nil t))))
             (unless (equal current-rendered proposed-rendered)
               (push (list slot current-rendered proposed-rendered value)
                     proposals)))))
      (when preferred
        (proposal-value "generation" `((candidates . ,(vector preferred)))))
      (when decision-row
        (proposal-value
         "decision"
         `((candidates . ,(vector (magic-setup--make-binding
                                   (plist-get decision-row :id)
                                   (plist-get decision-row :endpoint_id)))))))
      (when preferred
        (proposal-value "summarize" '((alias . "generation"))))
      (when local-row
        (proposal-value
         "local"
         `((candidates . ,(vector (magic-setup--make-binding
                                   (plist-get local-row :id)
                                   (plist-get local-row :endpoint_id))))))))
    (setq proposals (nreverse proposals))
    (if (null proposals)
        (message "No tier changes suggested; existing mappings preserved")
      (let ((buf (get-buffer-create "*Magic tier suggestions*")))
        (with-current-buffer buf
          (let ((inhibit-read-only t))
            (erase-buffer)
            (insert "Suggested tier changes (existing mappings preserved by default)\n\n")
            (dolist (proposal proposals)
              (insert (format "  %-14s %-32s -> %s\n"
                              (nth 0 proposal)
                              (nth 1 proposal)
                              (nth 2 proposal))))
            (insert "\nEach change is offered separately; declining leaves the current mapping intact.\n"))
          (special-mode))
        (display-buffer buf))
      (let ((accepted 0))
        (dolist (proposal proposals)
          (when (y-or-n-p
                 (format "Change tier %s from %s to %s? "
                         (nth 0 proposal) (nth 1 proposal) (nth 2 proposal)))
            (puthash (nth 0 proposal) (copy-tree (nth 3 proposal)) overrides)
            (setq accepted (1+ accepted))))
        (if (> accepted 0)
            (progn
              (magic-setup--save-config overrides)
              (message "Saved %d accepted tier change%s to %s"
                       accepted (if (= accepted 1) "" "s")
                       magic-setup-config-file))
          (message "No tier changes accepted; existing mappings preserved"))))))

(defun magic-setup--config-save-edit (overrides)
  "Open tier editing pre-populated with OVERRIDES and save on exit."
  (let ((magic-setup--overrides overrides))
    (let* ((models (ignore-errors (magic-setup--model-rows)))
           (endpoints (magic-setup--endpoint-ids models))
           (declared (magic-setup--declared-tiers))
           (names (sort (delete-dups
                         (append
                          (mapcar #'car magic-setup--standard-tiers)
                          (hash-table-keys declared)
                          (hash-table-keys overrides)))
                        #'string<)))
      (dolist (name names)
        (magic-setup--edit-tier name models endpoints overrides declared))
      (let ((extra ""))
        (while (not (string-empty-p
                     (setq extra (string-trim
                                  (read-string "New tier name (empty to finish): ")))))
          (unless (string-empty-p extra)
            (magic-setup--edit-tier extra models endpoints overrides declared))))
      (magic-setup--save-config overrides))))

(defun magic-setup--wizard-existing ()
  (magic-setup--start)
  (let* ((providers (magic-setup--providers))
         (usable (cl-remove-if-not
                  (lambda (provider)
                    (or (magic-setup--bool (plist-get provider :available))
                        (magic-setup--bool
                         (plist-get (plist-get provider :auth) :configured))))
                  providers)))
    (if (null usable)
        (progn
          (message "No configured provider was detected; showing inspection")
          (magic-setup--buffer))
      (let* ((provider (magic-setup--choose-from
                        "Use existing provider: " usable
                        #'magic-setup--provider-label))
             (models (magic-setup--model-rows))
             (binding (magic-setup--preferred-binding-from-provider provider models)))
        (if binding
            (magic-setup--after-provider-configured binding)
          (user-error "Provider has no catalogued models; configure an endpoint first"))))))

(defun magic-setup--wizard-local ()
  (magic-setup--start)
  (let* ((local-kind (completing-read
                      "Local runtime: " '("ollama" "llamacpp" "lmstudio") nil t
                      nil nil "ollama"))
         (defaults (or (cdr (assoc local-kind
                                   '(("ollama" . "http://127.0.0.1:11434/v1")
                                     ("llamacpp" . "http://127.0.0.1:8080/v1")
                                     ("lmstudio" . "http://127.0.0.1:1234/v1"))))
                       "http://127.0.0.1:11434/v1"))
         (endpoint-id (read-string "Endpoint id: " (format "local-%s" local-kind)))
         (base-url (read-string "OpenAI-compatible base URL: " defaults))
         (model-id (read-string "Model id (colons allowed, e.g. qwen:32b:local): "))
         (display-name (read-string "Display name: " model-id))
         (context-text (read-string "Context window tokens (optional): "))
         (context (unless (string-empty-p (string-trim context-text))
                    (string-to-number context-text)))
         (payload (list :kind "local"
                        :local_kind local-kind
                        :endpoint_id endpoint-id
                        :display_name display-name
                        :base_url base-url
                        :model_id model-id
                        :context_window_tokens context)))
    (let* ((result (magic-setup--endpoint-configure payload))
           (endpoint (plist-get result :endpoint))
           (binding (magic-setup--make-binding
                     (or (plist-get endpoint :default_model) model-id)
                     (or (plist-get endpoint :id) endpoint-id))))
      (message "Configured local endpoint %s (%s)" (car (cdr binding)) model-id)
      (magic-setup--after-provider-configured binding))))

(defun magic-setup--wizard-subscription ()
  (magic-setup--start)
  (let* ((providers (magic-setup--providers))
         (oauth (cl-remove-if-not
                 (lambda (p) (append (plist-get p :login_methods) nil))
                 providers)))
    (unless oauth
      (user-error "No subscription login providers are available in this llm-kit build"))
    (let* ((provider (magic-setup--choose-from
                      "Subscription provider: " oauth #'magic-setup--provider-label))
           (provider-id (plist-get provider :id))
           (methods (or (append (plist-get provider :login_methods) nil)
                        '("device_code")))
           (method (if (= (length methods) 1)
                       (car methods)
                     (completing-read "Sign-in method: " methods nil t nil nil
                                      (car methods)))))
      (magic-setup-login provider-id method)
      (if-let ((binding (magic-setup--preferred-binding-from-provider
                         provider (magic-setup--model-rows))))
          (magic-setup--after-provider-configured binding)
        (message "%s sign-in is ready; no inference endpoint is registered yet" provider-id)))))

(defun magic-setup--wizard-api-key ()
  (magic-setup--start)
  (let* ((providers (magic-setup--providers))
         (key-providers
          (cl-remove-if-not
           (lambda (provider)
             (let ((auth (plist-get provider :auth)))
               (and (plist-get auth :manual_key_supported)
                    (equal (plist-get provider :kind) "api_key"))))
           providers)))
    (unless key-providers
      (user-error "No API-key providers are available"))
    (let* ((provider (magic-setup--choose-from
                      "API-key provider: " key-providers #'magic-setup--provider-label))
           (auth (plist-get provider :auth))
           (settings (append (plist-get auth :settings) nil)))
      (unless settings
        (user-error "Provider has no selectable credential setting"))
      (let* ((setting (if (= (length settings) 1)
                          (car settings)
                        (magic-setup--choose-from
                         "Credential setting / plan: " settings
                         (lambda (item)
                           (format "%s  [%s%s]"
                                   (or (plist-get item :label)
                                       (plist-get item :setting_id))
                                   (or (plist-get item :state) "missing")
                                   (if-let ((envs (plist-get item :env_candidates)))
                                       (format "; env %s"
                                               (mapconcat #'identity
                                                          (append envs nil) ", "))
                                     ""))))))
             (setting-id (plist-get setting :setting_id))
             (key nil))
        (unwind-protect
            (progn
              (setq key (read-passwd (format "API key for %s (%s): "
                                             (plist-get provider :display_name)
                                             setting-id)))
              (when (or (null key) (string-empty-p key))
                (user-error "API key entry cancelled"))
              (magic-setup--endpoint-configure
               (list :setting_id setting-id :api_key key)))
          (setq key nil)))
      (let ((models (magic-setup--model-rows)))
        (when-let ((binding (magic-setup--preferred-binding-from-provider
                             provider models)))
          (magic-setup--after-provider-configured binding))))))

(defun magic-setup--wizard-custom ()
  (magic-setup--start)
  (let* ((endpoint-id (read-string "Endpoint id: " "custom-local"))
         (display-name (read-string "Display name: " "Custom endpoint"))
         (protocol (completing-read "Protocol: " '("openai-chat" "anthropic-messages")
                                    nil t nil nil "openai-chat"))
         (base-url (read-string "Base URL: " "http://127.0.0.1:8000/v1"))
         (model-id (read-string "Model id: "))
         (model-display (read-string "Model display name: " model-id))
         (context-text (read-string "Context window tokens (optional): "))
         (context (unless (string-empty-p (string-trim context-text))
                    (string-to-number context-text)))
         (key nil)
         (payload (list :kind "custom"
                        :endpoint_id endpoint-id
                        :display_name display-name
                        :protocol protocol
                        :base_url base-url
                        :model_id model-id
                        :model_display_name model-display
                        :context_window_tokens context)))
    (when (y-or-n-p "Does this endpoint require an API key? ")
      (setq key (read-passwd "API key (stored in llm-kit, never MagicELISP config): ")))
    (unwind-protect
        (let* ((payload (if (and key (not (string-empty-p key)))
                            (append payload (list :api_key key))
                          payload))
               (result (magic-setup--endpoint-configure payload))
               (endpoint (plist-get result :endpoint))
               (binding (magic-setup--make-binding
                         (or (plist-get endpoint :default_model) model-id)
                         (or (plist-get endpoint :id) endpoint-id))))
          (magic-setup--after-provider-configured binding))
      (setq key nil))))

;;;###autoload
(defun magic-setup-wizard ()
  "Guided first-run setup for MagicELISP.
Offers an existing provider, a local model, a supported subscription, an
API-key provider, a custom endpoint, or passive inspection without inference."
  (interactive)
  (magic-setup--start)
  (magic-setup--load-config)
  (magic-setup--install-provider)
  (let* ((choice (completing-read
                  "MagicELISP setup: "
                  '("1. Use existing configured provider"
                    "2. Local model (llama.cpp, Ollama, LM Studio)"
                    "3. Supported subscription sign-in"
                    "4. API-key provider"
                    "5. Custom endpoint"
                    "6. Inspect without inference")
                  nil t nil nil "1. Use existing configured provider")))
    (pcase choice
      ((pred (string-prefix-p "1")) (magic-setup--wizard-existing))
      ((pred (string-prefix-p "2")) (magic-setup--wizard-local))
      ((pred (string-prefix-p "3")) (magic-setup--wizard-subscription))
      ((pred (string-prefix-p "4")) (magic-setup--wizard-api-key))
      ((pred (string-prefix-p "5")) (magic-setup--wizard-custom))
      ((pred (string-prefix-p "6")) (magic-setup--buffer))
      (_ (user-error "Unknown setup choice")))
    (let ((buf (magic-setup--buffer)))
      (pop-to-buffer-same-window buf)
      buf)))

;;; Local / API / custom commands for the setup buffer

;;;###autoload
(defun magic-setup-local ()
  "Configure a local llama.cpp, Ollama or LM Studio endpoint."
  (interactive)
  (magic-setup--wizard-local)
  (pop-to-buffer-same-window (magic-setup--buffer)))

;;;###autoload
(defun magic-setup-subscription ()
  "Sign in to a supported subscription provider through llm-kit."
  (interactive)
  (magic-setup--wizard-subscription)
  (pop-to-buffer-same-window (magic-setup--buffer)))

;;;###autoload
(defun magic-setup-api-key ()
  "Configure an API-key provider through llm-kit."
  (interactive)
  (magic-setup--wizard-api-key)
  (pop-to-buffer-same-window (magic-setup--buffer)))

;;;###autoload
(defun magic-setup-custom-endpoint ()
  "Configure a custom OpenAI-compatible or Anthropic-compatible endpoint."
  (interactive)
  (magic-setup--wizard-custom)
  (pop-to-buffer-same-window (magic-setup--buffer)))

;;;; Real test Atom flow

(defun magic-setup--test-atom-buffer (question text prepared)
  (let ((buf (get-buffer-create "*Magic test Atom*")))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert "MagicELISP real test Atom\n\n")
        (insert "Atom        magic-ask\n")
        (insert "Tier        generation\n")
        (insert (format "Question    %s\n" question))
        (insert (format "Source text %s\n\n" text))
        (insert "Prepared request (no inference has run yet)\n")
        (insert "------------------------------------------\n")
        (insert (magic-studio-prepared-json prepared))
        (insert "\n\nDigest: " (magic-studio-prepared-digest prepared) "\n")
        (goto-char (point-min))
        (when (fboundp 'json-pretty-print)
          (let ((start (save-excursion
                         (goto-char (point-min))
                         (search-forward "------------------------------------------\n" nil t)
                         (point)))
                (end (save-excursion
                       (goto-char (point-min))
                       (search-forward "\n\nDigest:" nil t)
                       (match-beginning 0))))
            (when (and start end (< start end))
              (json-pretty-print start end)))))
      (special-mode))
    (display-buffer buf)
    buf))

(defun magic-setup--append-test-result (text record error)
  (let ((buf (get-buffer-create "*Magic test Atom*")))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (goto-char (point-max))
        (insert "\n\nResult\n------\n")
        (if error
            (insert (format "Error: %s\n" (error-message-string error)))
          (insert (or text "") "\n"))
        (insert "\nReceipt / trace\n---------------\n")
        (if record
            (let ((receipt (alist-get 'receipt record)))
              (if receipt
                  (insert (magic--json-string receipt))
                (insert (magic--json-string record))))
          (insert "(no trace record recorded)"))
        (insert "\n")
        (goto-char (point-min))))
    (display-buffer buf)
    buf))

(defun magic-setup--prepare-test-atom (question text)
  (require 'magic-library)
  (magic-setup--load-config)
  (let* ((magic-env (cons :template-path
                          (cons (magic-library-root) magic-env)))
         (context (list (cons "question" question)
                        (cons "text" text)))
         (prepared (magic-library-prepare 'magic-ask context)))
    (list :context context :prepared prepared)))

(defun magic-setup--run-prepared-test-atom (prepared-data)
  (let* ((prepared (plist-get prepared-data :prepared))
         (magic-trace-capture nil)
         (result nil)
         (failure nil))
    (require 'magic-studio-prepared)
    (condition-case err
        (setq result (magic-studio-invoke-prepared prepared))
      (error (setq failure err)))
    (let ((record (and (listp magic-trace-capture) (car magic-trace-capture))))
      (magic-setup--append-test-result result record failure)
      (list :ok (and result (not failure) t)
            :text result
            :receipt (and record (alist-get 'receipt record))
            :trace record
            :error failure))))

;;;###autoload
(defun magic-setup-test-atom ()
  "Prepare and optionally run a real Magic Atom, showing request and receipt."
  (interactive)
  (magic-setup--start)
  (magic-setup--load-config)
  (magic-setup--install-provider)
  (let* ((question (read-string "Test Atom question: "
                                "Reply with the single word: magic"))
         (text (read-string "Source text: " "MagicELISP test Atom."))
         (prepared-data (magic-setup--prepare-test-atom question text))
         (prepared (plist-get prepared-data :prepared)))
    (magic-setup--test-atom-buffer question text prepared)
    (when (yes-or-no-p
           "Submit this real test Atom on tier generation via the current provider? ")
      (let ((result (magic-setup--run-prepared-test-atom prepared-data)))
        (if (plist-get result :ok)
            (message "Test Atom completed; receipt shown in *Magic test Atom*")
          (message "Test Atom failed; inspect prepared request and evidence in *Magic test Atom*"))
        result))))

;;;; Accounts, logout and quota inspection

;;;###autoload
(defun magic-setup-accounts ()
  "Display configured account and credential slots without secret values."
  (interactive)
  (magic-setup--start)
  (let* ((result (magic-setup--request 'auth/accounts '() 30))
         (accounts (append (plist-get result :accounts) nil)))
    (with-help-window "*Magic accounts*"
      (with-current-buffer standard-output
        (insert "Configured accounts and credential slots (passive)\n\n")
        (if (null accounts)
            (insert "  (none configured)\n")
          (dolist (account accounts)
            (insert (format "  %-22s %-8s %-10s %-14s %s\n"
                            (or (plist-get account :provider_id)
                                (plist-get account :setting_id)
                                "unknown")
                            (or (plist-get account :kind) "?")
                            (if (magic-setup--bool (plist-get account :active))
                                "active" "inactive")
                            (or (plist-get account :state) "?")
                            (or (plist-get account :source) "")))
            (when-let ((account-id (plist-get account :account_id)))
              (insert (format "    account id %s\n" account-id)))
            (when-let ((expires (plist-get account :expires_at)))
              (insert (format "    expires    %s\n" expires)))))))
    accounts))

;;;###autoload
(defun magic-setup-quota ()
  "Display local usage totals and configured quota windows without inference."
  (interactive)
  (magic-setup--start)
  (let* ((usage (magic-setup--request 'usage '() 30))
         (quota (magic-setup--request 'quota '() 30))
         (totals (plist-get usage :totals))
         (window (plist-get usage :current_window))
         (rows (append (plist-get quota :endpoints) nil)))
    (with-help-window "*Magic usage and quota*"
      (with-current-buffer standard-output
        (insert "Usage and quota (read from llm-kit state; no inference)\n\n")
        (when totals
          (insert (format "Requests              %s\n" (plist-get totals :requests)))
          (insert (format "Input / output tokens %s / %s\n"
                          (plist-get totals :input_tokens)
                          (plist-get totals :output_tokens)))
          (insert (format "Estimated cost USD    %s\n"
                          (plist-get totals :estimated_cost_usd))))
        (when window
          (insert (format "Current day / month   %s / %s USD\n"
                          (or (plist-get window :day_cost_usd) 0)
                          (or (plist-get window :month_cost_usd) 0))))
        (insert "\nQuota windows\n")
        (if (null rows)
            (insert "  (none configured or observed)\n")
          (dolist (row rows)
            (insert (format "  %s  pricing=%s\n"
                            (plist-get row :endpoint_id)
                            (or (plist-get row :pricing_mode_display)
                                (plist-get row :pricing_mode) "unknown")))
            (dolist (item (append (plist-get row :windows) nil))
              (insert (format "    %-6s req=%s rem=%s tokens=%s/%s rem=%s reset=%s\n"
                              (plist-get item :span)
                              (or (plist-get item :requests) 0)
                              (or (plist-get item :remaining_requests) "-")
                              (or (plist-get item :total_tokens) 0)
                              (or (plist-get item :limit_tokens) "-")
                              (or (plist-get item :remaining_tokens) "-")
                              (or (plist-get item :reset_at) "-"))))
            (dolist (cred (append (plist-get row :credentials) nil))
              (dolist (item (append (plist-get cred :windows) nil))
                (when (or (plist-get item :limit_requests)
                          (plist-get item :limit_tokens))
                  (insert (format "    %s/%s req=%s/%s tokens=%s/%s\n"
                                  (plist-get cred :auth_secret_id)
                                  (plist-get item :span)
                                  (or (plist-get item :requests) 0)
                                  (or (plist-get item :limit_requests) "-")
                                  (or (plist-get item :total_tokens) 0)
                                  (or (plist-get item :limit_tokens) "-"))))))))))
    quota))

;;;###autoload
(defun magic-setup-logout ()
  "Log out of a configured provider through llm-kit.
Only llm-kit-owned credentials are removed; external CLI/app stores are
preserved."
  (interactive)
  (magic-setup--start)
  (let* ((providers (magic-setup--providers))
         (choices (cl-remove-if-not
                   (lambda (provider)
                     (let ((auth (plist-get provider :auth)))
                       (and (not (member (plist-get provider :kind) '("local" "custom" "none")))
                            (or (magic-setup--bool (plist-get auth :configured))
                                (plist-get auth :source)
                                (magic-setup--bool (plist-get auth :expired))))))
                   providers)))
    (unless choices
      (user-error "No configured credential providers to log out"))
    (let* ((provider (magic-setup--choose-from
                      "Log out provider: " choices #'magic-setup--provider-label))
           (provider-id (plist-get provider :id))
           (result (magic-setup--request
                    'auth/logout (list :provider provider-id) 30)))
      (message "Logged out %s; external stores preserved (%s)"
               provider-id
               (if (magic-setup--bool (plist-get result :external_stores_preserved))
                   "yes" "check"))
      result)))

;;;; Setup/status buffer and diagnostics

(defun magic-setup--availability-counts (models)
  (let ((counts (make-hash-table :test 'equal)))
    (dolist (row models)
      (let ((a (magic-setup--model-availability row)))
        (puthash a (1+ (or (gethash a counts) 0)) counts)))
    counts))

(defun magic-setup--unresolved-tiers (declared tiers overrides)
  (let (unresolved)
    (maphash
     (lambda (name _)
       (let ((override (gethash name overrides))
             (effective (gethash name tiers)))
         (unless (or (and effective (not (magic-setup--disabled-p effective)))
                     (magic-setup--disabled-p override))
           (push name unresolved))))
     declared)
    (sort unresolved #'string<)))

(defun magic-setup--buffer ()
  "Render the revisitable MagicELISP setup/status buffer without inference."
  (let* ((buf (get-buffer-create "*Magic setup*"))
         (models (ignore-errors (magic-setup--model-rows)))
         (providers (ignore-errors (magic-setup--providers)))
         (counts (and models (magic-setup--availability-counts models)))
         (tiers (magic-setup--tier-table))
         (overrides (magic-setup--override-table))
         (declared (magic-setup--declared-tiers))
         (unresolved (magic-setup--unresolved-tiers declared tiers overrides))
         (server (plist-get magic-setup--server-info :serverInfo)))
    (with-current-buffer buf
      (magic-setup-mode)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert "MagicELISP setup\n\n")
        (insert (format "  MagicELISP             %s\n" magic-setup-client-version))
        (insert (format "  llm-kit                %s\n"
                        (cond ((and server (plist-get server :version))
                               (format "%s · connected" (plist-get server :version)))
                              ((magic-setup--process) "connected")
                              (t "not connected"))))
        (insert (format "  Helper command         %S\n"
                        (ignore-errors (magic-setup--command))))
        (insert (format "  Config file            %s\n" magic-setup-config-file))
        (insert (format "  Config schema          version %s (tier overrides only)\n"
                        magic-setup-config-version))
        (insert (format "  Tier overrides         %s\n"
                        (hash-table-count overrides)))
        (insert (format "  Base tier mappings     %s\n" (hash-table-count (magic-setup--base-table))))
        (insert (format "  Catalogued models      %s\n"
                        (if models (length models) "unknown")))
        (when counts
          (insert (format "  Usable / verified      %s / %s\n"
                          (or (gethash "usable" counts) 0)
                          (or (gethash "verified" counts) 0)))
          (insert (format "  Authentication needed  %s\n"
                          (or (gethash "authentication_required" counts) 0)))
          (insert (format "  Quota exhausted        %s\n"
                          (or (gethash "quota_exhausted" counts) 0)))
          (insert (format "  Unavailable / error    %s / %s\n"
                          (or (gethash "unavailable" counts) 0)
                          (or (gethash "error" counts) 0))))
        (insert "\nProviders\n")
        (if providers
            (dolist (provider providers)
              (let ((auth (plist-get provider :auth))
                    (totals (plist-get provider :available)))
                (insert (format "  %-38s %-10s auth=%s usable=%s/%s%s\n"
                                (plist-get provider :display_name)
                                (or (plist-get provider :kind) "?")
                                (or (plist-get auth :state) "?")
                                (or (plist-get provider :usable_models) 0)
                                (or (plist-get provider :catalogued_models) 0)
                                (if (magic-setup--bool totals) "" " (not currently usable)")))))
          (insert "  (provider inspection unavailable)\n"))
        (insert "\nStandard tier slots\n")
        (dolist (slot magic-setup--standard-tiers)
          (let* ((name (car slot))
                 (effective (gethash name tiers)))
            (insert (format "  %-22s %-36s [%s]%s\n"
                            name
                            (magic-setup--render-mapping effective)
                            (magic-setup--tier-source-label name)
                            (if (gethash name declared) "" "  [not declared]")))))
        (insert "\nAll tier mappings\n")
        (if (zerop (hash-table-count tiers))
            (insert "  (none configured)\n")
          (maphash (lambda (name value)
                     (insert (format "  %-22s -> %s [%s]%s\n"
                                     name
                                     (magic-setup--render-mapping value)
                                     (magic-setup--tier-source-label name)
                                     (if (gethash name declared) "" "  [not declared]"))))
                   tiers))
        (when unresolved
          (insert "\nDeclared tiers needing a mapping\n")
          (dolist (name unresolved)
            (insert (format "  %s\n" name))))
        (insert "\nActions\n")
        (insert "  s  Guided setup wizard\n")
        (insert "  t  Edit tier overrides\n")
        (insert "  m  Browse models with completion\n")
        (insert "  l  Configure local model\n")
        (insert "  u  Sign in to subscription\n")
        (insert "  a  Configure API-key provider\n")
        (insert "  e  Configure custom endpoint\n")
        (insert "  r  Run a real test Atom\n")
        (insert "  o  Accounts / credential slots\n")
        (insert "  Q  Usage and quota\n")
        (insert "  x  Log out of a provider (preserves external stores)\n")
        (insert "  c  Check configuration (no inference)\n")
        (insert "  d  Describe effective environment\n")
        (insert "  g  Refresh\n")
        (insert "  q  Quit\n")
        (goto-char (point-min)))
      buf)))

(defvar-keymap magic-setup-mode-map
  :parent special-mode-map
  "s" #'magic-setup-wizard
  "t" #'magic-configure-tiers
  "m" #'magic-browse-models
  "l" #'magic-setup-local
  "u" #'magic-setup-subscription
  "a" #'magic-setup-api-key
  "e" #'magic-setup-custom-endpoint
  "r" #'magic-setup-test-atom
  "o" #'magic-setup-accounts
  "Q" #'magic-setup-quota
  "x" #'magic-setup-logout
  "c" #'magic-check-configuration
  "d" #'magic-describe-environment
  "g" #'magic-setup
  "q" #'quit-window)

(define-derived-mode magic-setup-mode special-mode "Magic Setup"
  "Revisitable setup and status for MagicELISP.")

;;;###autoload
(defun magic-setup ()
  "Open the guided, revisitable MagicELISP setup and status interface.
On an unconfigured first run, offers the guided setup choices.  Opening setup
never runs inference, starts login, refreshes tokens, or modifies another
application's credential store."
  (interactive)
  (magic-setup--start)
  (magic-setup--load-config)
  (magic-setup--install-provider)
  (if (and (called-interactively-p 'interactive)
           (magic-setup--first-run-p))
      (magic-setup-wizard)
    (let ((buf (magic-setup--buffer)))
      (pop-to-buffer-same-window buf)
      (message "MagicELISP setup ready. s wizard, t tiers, m models, r test Atom, q quit.")
      buf)))

;;;###autoload
(defun magic-describe-environment ()
  "Display the effective MagicELISP and llm-kit configuration."
  (interactive)
  (magic-setup--start)
  (magic-setup--load-config)
  (let* ((models (ignore-errors (magic-setup--model-rows)))
         (providers (ignore-errors (magic-setup--providers)))
         (tiers (magic-setup--tier-table))
         (overrides (magic-setup--override-table))
         (declared (magic-setup--declared-tiers))
         (counts (and models (magic-setup--availability-counts models))))
    (with-help-window "*Magic environment*"
      (with-current-buffer standard-output
        (insert "MagicELISP environment\n\n")
        (insert (format "Config file       %s\n" magic-setup-config-file))
        (insert (format "llm-kit command   %S\n" (ignore-errors (magic-setup--command))))
        (insert (format "Helper process    %s\n"
                        (if (magic-setup--process) "running" "not running")))
        (insert (format "Provider          %s\n"
                        (if magic-provider "configured" "none")))
        (insert (format "Template path     %s\n"
                        (or (magic-env :template-path) "library default")))
        (insert (format "Config schema     version %s (overrides only)\n"
                        magic-setup-config-version))
        (insert (format "Tier overrides    %s\n" (hash-table-count overrides)))
        (insert (format "Base tiers        %s\n" (hash-table-count (magic-setup--base-table))))
        (insert (format "Models available  %s\n" (if models (length models) "unknown")))
        (when counts
          (insert (format "  usable %s · verified %s · auth required %s · quota exhausted %s · unavailable %s · error %s\n\n"
                          (or (gethash "usable" counts) 0)
                          (or (gethash "verified" counts) 0)
                          (or (gethash "authentication_required" counts) 0)
                          (or (gethash "quota_exhausted" counts) 0)
                          (or (gethash "unavailable" counts) 0)
                          (or (gethash "error" counts) 0))))
        (insert "Providers\n")
        (dolist (provider providers)
          (insert (format "  %-32s kind=%s auth=%s available=%s\n"
                          (plist-get provider :display_name)
                          (plist-get provider :kind)
                          (plist-get (plist-get provider :auth) :state)
                          (if (magic-setup--bool (plist-get provider :available)) "yes" "no"))))
        (insert "\nTier mappings\n")
        (if (zerop (hash-table-count tiers))
            (insert "  (none configured)\n")
          (maphash (lambda (name value)
                     (insert (format "  %-22s -> %s [%s]%s\n" name
                                     (magic-setup--render-mapping value)
                                     (magic-setup--tier-source-label name)
                                     (if (gethash name declared) "" "  [not declared]"))))
                   tiers))
        (insert "\nDeclared tiers without a mapping\n")
        (let ((missing nil))
          (maphash (lambda (name _symbols)
                     (unless (or (gethash name tiers)
                                 (magic-setup--disabled-p (gethash name overrides)))
                       (push name missing)))
                   declared)
          (if missing
              (dolist (name (sort missing #'string<))
                (insert (format "  %s\n" name)))
            (insert "  (none)\n")))))))

;;;###autoload
(defun magic-check-configuration ()
  "Check helper, credentials, models and tier mappings without inference."
  (interactive)
  (let ((problems nil) (warnings nil) (models nil) (providers nil))
    (unless (ignore-errors (magic-setup--command))
      (push "llm-kit command is not configured or discoverable" problems))
    (unless (magic-setup--process)
      (condition-case err
          (magic-setup--start)
        (error (push (format "Cannot start llm-kit helper: %s" (error-message-string err))
                     problems))))
    (when (magic-setup--process)
      (setq models (condition-case err
                       (magic-setup--model-rows)
                     (error (push (format "Cannot list models: %s" (error-message-string err))
                                  problems)
                            nil))
            providers (condition-case err
                          (magic-setup--providers)
                        (error (push (format "Cannot inspect providers: %s"
                                             (error-message-string err))
                                     problems)
                               nil))))
    (let* ((labels (mapcar #'magic-setup--model-label models))
           (rows-by-label (make-hash-table :test 'equal))
           (tiers (magic-setup--tier-table))
           (overrides (magic-setup--override-table))
           (declared (magic-setup--declared-tiers)))
      (dolist (row models)
        (puthash (magic-setup--model-label row) row rows-by-label))
      (maphash
       (lambda (name value)
         (unless (magic-setup--disabled-p value)
           (if-let ((alias (magic-setup--alias-target value)))
               (unless (or (gethash alias tiers)
                           (magic-setup--disabled-p (gethash alias overrides)))
                 (push (format "Tier %s aliases missing tier %S" name alias) problems))
             (dolist (entry (magic-setup--candidates-value value))
               (let* ((label (magic-setup--binding-label entry))
                      (row (gethash label rows-by-label)))
                 (unless (or (null models) (member label labels))
                   (push (format "Tier %s references unknown model %S" name label) problems))
                 (when row
                   (let ((availability (magic-setup--model-availability row)))
                     (unless (member availability '("usable" "verified"))
                       (push (format "Tier %s candidate %s is %s: %s"
                                     name label
                                     (magic-setup--availability-annotation availability)
                                     (or (plist-get row :availability_reason) ""))
                             warnings)))))))))
       tiers)
      (maphash (lambda (name _symbols)
                 (unless (or (gethash name tiers)
                             (magic-setup--disabled-p (gethash name overrides)))
                   (push (format "Declared tier %s has no mapping" name) problems)))
               declared)
      (unless (cl-some (lambda (p) (magic-setup--bool (plist-get p :available))) providers)
        (push "No currently usable or verified provider model is configured" warnings)))
    (with-help-window "*Magic configuration check*"
      (with-current-buffer standard-output
        (if (or problems warnings)
            (progn
              (when problems
                (insert "Configuration issues:\n")
                (dolist (problem (nreverse problems))
                  (insert (format "  - %s\n" problem))))
              (when warnings
                (insert "\nAvailability notes (no inference performed):\n")
                (dolist (warning (nreverse warnings))
                  (insert (format "  - %s\n" warning)))))
          (insert "Configuration OK.\n"))))
    (not problems)))

(provide 'magic-setup)
;;; magic-setup.el ends here
