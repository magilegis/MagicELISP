;;; magic-stdlib.el --- optional helpers; the core never loads this -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later
(require 'json)
(defun magic-json-out (text)
  "Strip a markdown fence if present, then parse TEXT as JSON."
  (let ((s (string-trim text)))
    (when (string-match "\\`\\(?:```[a-zA-Z0-9_-]*\n\\)\\(\\(?:.\\|\n\\)*?\\)\n?```\\'" s)
      (setq s (match-string 1 s)))
    (json-parse-string s :object-type 'alist :array-type 'list)))
(defun magic-line-out (text) (car (split-string (string-trim text) "\n")))
(defun magic-map-bounded (fn items &optional _max)
  "Sequential portable floor for bounded fan-out (async is per-host tooling)."
  (mapcar fn items))
(provide 'magic-stdlib)
