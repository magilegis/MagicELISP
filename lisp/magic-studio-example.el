;;; magic-studio-example.el --- Read an archived Magic prompt example -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; One portable example from 21 October 2026.  This is a local data reader.
;; It never runs the exporter or follows paths in the manifest's sources.
;; The later prompt-inspection CLI produces a different directory layout.
;; Raw history contains only the original manifest.  The manifest can expose
;; private source paths.  Values, messages and output are private Text held in
;; memory for the lifetime of the reading, with no redaction or persistence.
;; Consistency checks do not authenticate the manifest or the output file.
;; Local stage timings go to magic-studio-text-events, including failed reads.
;;; Code:
(require 'magic-studio-text)
(require 'cl-lib)
(require 'json)

(defun magic-studio-example--text (dir name)
  "Read one UTF-8 file NAME in DIR without newline conversion."
  (magic-studio-text--time "example UTF-8"
    (magic-studio-text--utf8
     (plist-get (magic-studio-text--file (expand-file-name name dir)) :bytes))))

(defun magic-studio-example--manifest (dir)
  (magic-studio-text--time "example manifest"
    (let* ((text (magic-studio-example--text dir "manifest.json"))
           (data (json-parse-string text))
           (json-object-type 'alist) (json-key-type 'string) (json-array-type 'vector)
           (pairs (json-read-from-string text))
           (counts (and (hash-table-p data) (gethash "hole_utf8_bytes" data))))
      ;; Do not forward arbitrary envelope fields or silently resolve a
      ;; repeated name in the size ledger.  Never intern names as symbols.
      (unless (and (hash-table-p counts)
                   (vectorp (gethash "sources" data))
                   (cl-every #'stringp (gethash "sources" data))
                   (stringp (gethash "meaning" data))
                   (= (length pairs) (hash-table-count data))
                   (= (length (cdr (assoc "hole_utf8_bytes" pairs))) (hash-table-count counts))
                   (cl-every (lambda (k)
                               (member k '("atom" "actual_call_id" "template_source_commit"
                                           "sources" "meaning" "hole_utf8_bytes"
                                           "rendered_utf8_bytes" "rendered_sha256"
                                           "matches_recorded_provider_user_message"
                                           "provider_user_sha256")))
                             (hash-table-keys data))
                   (cl-every (lambda (key)
                               (let ((value (gethash key data)))
                                 (and (stringp value) (not (string-empty-p value)))))
                             '("atom" "actual_call_id" "template_source_commit" "rendered_sha256")))
        (user-error "Invalid October prompt example manifest"))
      data)))

(defun magic-studio-example--values (dir template counts)
  (magic-studio-text--time "example binding lengths"
    (let ((values (make-hash-table :test 'equal))
          (names (delete-dups (append (magic-template-holes template) nil)))
          (case-fold-search nil))
      (unless (= (length names) (hash-table-count counts))
        (user-error "Manifest and template have different Hole sets"))
      (dolist (name names)
        (unless (and (string-match-p "\\`[A-Za-z_][A-Za-z_0-9]*\\'" name)
                     (not (member name '("output" "template")))
                     (natnump (gethash name counts)))
          (user-error "Unrecognized Hole or missing manifest length"))
        (let ((value (magic-studio-example--text dir (concat name ".txt"))))
          (unless (= (gethash name counts) (string-bytes (encode-coding-string value 'utf-8-unix)))
            (user-error "Retained Hole byte count differs for %s" name))
          (puthash name value values)))
      values)))

(defun magic-studio-example--component (dir template values manifest)
  (let (bindings)
    (maphash (lambda (key value) (push (cons key value) bindings)) values)
    (let* ((rendered (magic-studio-text--time "example native render"
                       (magic-template-render template bindings)))
           (expanded (magic-studio-example--text dir "expanded-prompt.txt")))
      (magic-studio-text--time "example verify reconstruction"
        (let ((bytes (encode-coding-string rendered 'utf-8-unix)))
          (unless (and (equal bytes (encode-coding-string expanded 'utf-8-unix))
                       (equal (length bytes) (gethash "rendered_utf8_bytes" manifest))
                       (equal (secure-hash 'sha256 bytes) (gethash "rendered_sha256" manifest)))
            (user-error "Reconstruction, expanded prompt and manifest disagree"))))
      rendered)))

(defun magic-studio-example--provider (dir component manifest)
  "Return (TEXT . MATCH) for the retained single user message, if present."
  (let ((file (expand-file-name "provider-messages.json" dir)))
    (when (or (file-exists-p file) (file-symlink-p file))
      (magic-studio-text--time "example provider comparison"
        (let* ((messages (json-parse-string (magic-studio-example--text dir "provider-messages.json")))
               (message (and (vectorp messages) (= (length messages) 1) (aref messages 0)))
               (content (and (hash-table-p message) (gethash "content" message)))
               (match (if (equal component content) t :false)))
          (unless (and (stringp content) (equal (gethash "role" message) "user"))
            (user-error "Expected one retained provider user message"))
          (unless (and (eq match (gethash "matches_recorded_provider_user_message" manifest))
                       (equal (secure-hash 'sha256 (encode-coding-string content 'utf-8-unix))
                              (gethash "provider_user_sha256" manifest)))
            (user-error "Retained provider message disagrees with manifest"))
          (cons content match))))))

;;;###autoload
(defun magic-studio-example-read (dir)
  "Read one local October 2026 prompt example in DIR for Magic History.
Require manifest.json with actual_call_id, template/ and template.txt,
the named Hole .txt files, expanded-prompt.txt and output.txt.  A retained
provider-messages.json must contain one user message.  :provider-match is
t or :false from a fresh comparison, nil without that file.  :components
is reconstructed.  :messages and :text are retained.  No outcome, usage,
timing or model identity is inferred from the presence of output."
  (magic-studio-text--time "read October example"
    (let* ((root (magic-studio-text--local dir))
           (file-name-handler-alist nil)
           (manifest (magic-studio-example--manifest root))
           (store (expand-file-name "template" root))
           (template
            (magic-studio-text--time "example archived template"
              ;; Check local path identity and payloads before native loading.
              (magic-studio-text-read store)
              (let ((coding-system-for-read 'utf-8-unix)
                    (format-alist nil) (after-insert-file-functions nil))
                (magic-template-load store))))
           (values (magic-studio-example--values root template (gethash "hole_utf8_bytes" manifest)))
           (component (magic-studio-example--component root template values manifest))
           (provider (magic-studio-example--provider root component manifest)))
      (magic-studio-text--time "example verify template display"
        (let ((markers (mapcar (lambda (name) (cons name (concat "{{" name "}}")))
                               (hash-table-keys values))))
          (unless (equal (magic-template-render template markers)
                         (magic-studio-example--text root "template.txt"))
            (user-error "Archived template display differs from template store"))))
      (list :example t :file (expand-file-name "manifest.json" root) :line 1
            :id (gethash "actual_call_id" manifest) :atom (gethash "atom" manifest)
            :status "unknown" :raw manifest :values values
            :component-origin "Reconstructed from archived template and retained values"
            :components (list (list :role "user" :text component))
            :message-origin (and provider "Retained provider-messages.json")
            :messages (when provider (list (list :role "user" :text (car provider))))
            :provider-match (cdr provider)
            :text (magic-studio-example--text root "output.txt")))))

(provide 'magic-studio-example)
;;; magic-studio-example.el ends here
