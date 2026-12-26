;;; magic-studio-load.el --- Load this checkout in an existing Emacs -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; M-x load-file this file in an Emacs 30.1+ session. This does not edit
;; your init files, contact a provider or load an application.
;;; Code:
(let* ((root (file-name-directory (or load-file-name buffer-file-name)))
       (library (expand-file-name "lisp" root))
       (active (and (featurep 'magic) (symbol-file 'magic--dispatch 'defun))))
  (when (version< emacs-version "30.1")
    (user-error "Studio's positioned Elisp reader needs Emacs 30.1 or later"))
  (when (and (featurep 'magic)
             (not (and active (file-in-directory-p active library))))
    (user-error "Another Magic runtime is loaded. Use a fresh Emacs for this checkout"))
  ;; The old Doom module can register a compiler before loading Magic.
  ;; Loading this runtime would run the legacy corpus against incompatible APIs.
  (when (and (not (featurep 'magic)) (assq 'magic after-load-alist)
             (or (autoloadp (symbol-function 'magic-compile-file))
                 (let ((print-circle t) (print-length nil) (print-level nil))
                   (string-match-p "magic-compile-file" (prin1-to-string (assq 'magic after-load-alist))))))
    (user-error "Legacy Magic compiler hooks pending. Select one runtime before initialization or use bin/magic-studio"))
  (add-to-list 'load-path library)
  (require 'magic-studio-start)
  (funcall 'magic-studio-start))

(provide 'magic-studio-load)
;;; magic-studio-load.el ends here
