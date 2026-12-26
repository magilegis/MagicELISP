;;; magic-template.el --- Magic 0.3 Part III templates -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later
;; Normative store decoder + normalization + rendering (magic.template/1).
;; Laws: T1 payload independence, T2 host invariance, T3 exact text.
;; Unknown ledger members are IGNORED (must-ignore ruling); Magic errors
;; only on what it cannot execute.
(require 'json)
(require 'cl-lib)

(define-error 'magic-error "Magic error")
(define-error 'magic-template-error "Magic template error" 'magic-error)
(define-error 'magic-unbound-hole "Unbound hole" 'magic-error)

(cl-defstruct (magic-template (:constructor magic--make-template))
  chunks holes)

(defun magic-template-normalize (nodes)
  "Fold NODES (alists with `text' string or `hole') into a template.
Segmentation, adjacency, empty texts, and node ids are nonsemantic."
  (let ((chunks '()) (holes '()) (cur ""))
    (dolist (n nodes)
      (let ((text (alist-get 'text n 'magic--absent))
            (hole (alist-get 'hole n)))
        (cond
         (hole
          (push cur chunks) (setq cur "")
          (push (if (stringp hole) hole (alist-get 'name hole)) holes))
         ((not (eq text 'magic--absent))
          (setq cur (concat cur text)))
         (t (signal 'magic-template-error (list "node is neither text nor hole" n))))))
    (push cur chunks)
    (magic--make-template :chunks (vconcat (nreverse chunks))
                          :holes (vconcat (nreverse holes)))))

(defun magic--ledger-record (line)
  "Decode LINE, checking duplicates only at recognized object paths."
  ;; Native decoding checks JSON syntax but can collapse duplicate keys.
  ;; The Lisp reader's alists retain all keys, including escaped spellings.
  (let* ((record (json-parse-string line :object-type 'alist :null-object nil))
         (json-object-type 'alist) (json-key-type 'string) (json-array-type 'vector)
         (members (json-read-from-string line))
         (hole (and (consp members) (cdr (assoc "hole" members)))))
    (unless (and (consp members)
                 (not (cl-some (lambda (key)
                                 (> (cl-count key members :key #'car :test #'equal) 1))
                               '("schema" "id" "text" "hole" "encoding")))
                 (not (and (assoc "text" members) (assoc "hole" members)))
                 (not (and (assoc "schema" members)
                           (cl-some (lambda (key) (assoc key members))
                                    '("id" "text" "hole" "encoding"))))
                 (or (not (assoc "hole" members))
                     (stringp hole)
                     (and (consp hole)
                          (= 1 (cl-count "name" hole :key #'car :test #'equal))
                          (stringp (cdr (assoc "name" hole))))))
      (signal 'magic-template-error (list "Invalid or ambiguous ledger record" line)))
    record))

(defun magic--read-payload (dir path encoding)
  (let ((bytes (with-temp-buffer
                 (set-buffer-multibyte nil)
                 (insert-file-contents-literally (expand-file-name path dir))
                 (buffer-string))))
    (pcase encoding
      ((or "utf8-raw" "raw") (decode-coding-string bytes 'utf-8-unix))
      ("utf8-b64" (decode-coding-string (base64-decode-string bytes) 'utf-8-unix))
      (enc (signal 'magic-template-error (list "unknown encoding" enc))))))

(defun magic-template-load (dir)
  "Decode the template stored in DIR: structure.jsonl + text/<id>.txt|.b64.
Ledger records: {\"schema\":\"magic.template/1\"} header;
{\"id\":..,\"text\":\"text/<id>.txt\",\"encoding\":\"utf8-raw\"} external;
{\"id\":..,\"text\":\"...\"} inline (no encoding member);
{\"id\":..,\"hole\":\"name\"} (or tool-projection {\"name\":..} form)."
  (let ((ledger (expand-file-name "structure.jsonl" dir)) (nodes '()))
    (unless (file-readable-p ledger)
      (signal 'magic-template-error (list "no structure.jsonl in" dir)))
    (with-temp-buffer
      (insert-file-contents ledger)
      (goto-char (point-min))
      (while (not (eobp))
        (let ((line (buffer-substring-no-properties (point) (line-end-position))))
          (when (> (length line) 0)
            (let* ((rec (magic--ledger-record line))
                   (schema (alist-get 'schema rec)))
              (cond
               (schema
                (unless (equal schema "magic.template/1")
                  (signal 'magic-template-error (list "unknown schema" schema))))
               ((alist-get 'hole rec)
                (push `((hole . ,(alist-get 'hole rec))) nodes))
               ((assq 'text rec)
                (let* ((text (alist-get 'text rec))
                       (encm (assq 'encoding rec)) (enc (cdr encm)))
                  (push `((text . ,(if encm  ; encoding MEMBER presence = external, sole rule
                                       (progn (unless (string-match-p "\\`[0-9a-f]\\{32\\}\\'" (or (alist-get 'id rec) ""))
                                           (signal 'magic-template-error (list "node id is not a path atom" (alist-get 'id rec))))
                                         (let ((expect (format "text/%s.%s"
                                                             (alist-get 'id rec)
                                                             (if (equal enc "utf8-b64") "b64" "txt"))))
                                         (unless (equal text expect)
                                           (signal 'magic-template-error
                                                   (list "payload path must equal" expect text)))
                                         (magic--read-payload dir text enc)))
                                     text)))
                        nodes)))
               (t (signal 'magic-template-error (list "bad ledger record" line)))))))
        (forward-line 1)))
    (magic-template-normalize (nreverse nodes))))

(defun magic-template-render (template bindings)
  "Render TEMPLATE with BINDINGS (alist name . text). Name-keyed."
  (let* ((chunks (magic-template-chunks template))
         (holes (magic-template-holes template))
         (out (list (aref chunks 0))))
    (dotimes (i (length holes))
      (let* ((name (aref holes i)) (cell (assoc name bindings)))
        (unless cell (signal 'magic-unbound-hole (list name)))
        (unless (stringp (cdr cell))
          (signal 'magic-error (list "hole value is not text; use magic-json"
                                     name (cdr cell))))
        (push (cdr cell) out)
        (push (aref chunks (1+ i)) out)))
    (apply #'concat (nreverse out))))

(provide 'magic-template)
