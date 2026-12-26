;;; magic-studio-keys.el --- Effective hints for the selected view -*- lexical-binding:t -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

(require 'seq)
(require 'subr-x)

(defun magic-studio-hints (items)
  "Show only the preferred keys in ITEMS that actually reach each command.
Keep redisplay local. Never query a provider or enumerate the global map."
  (let ((width (max 30 (- (window-body-width) 3))) (used 0) labels)
    (pcase-dolist (`(,label ,command . ,options) items)
      (when-let* ((key (seq-find (lambda (k) (eq (key-binding (kbd k) t) command)) options))
                  (text (concat key " " label))
                  ((<= (+ used (string-width text)) width)))
        (push text labels)
        (setq used (+ used 3 (string-width text)))))
    (string-join (nreverse labels) "   ")))

;; The views below insert their own faces. Font Lock owns the editable
;; prompt, but stripping faces from the generated prefix destroys the UI.
(defvar magic-repl--start)
(defun magic-studio--unfontify-editable (original begin end)
  (when (derived-mode-p 'magic-repl-mode)
    (when (and magic-repl--start (< magic-repl--start end))
      (funcall original (max begin magic-repl--start) end))))

(defun magic-studio--protect-view-faces ()
  (add-function :around (local 'font-lock-unfontify-region-function)
                #'magic-studio--unfontify-editable))

(dolist (hook '(magic-repl-mode-hook magic-shelf-mode-hook magic-studio-history-mode-hook
                magic-studio-composition-mode-hook magic-studio-execution-mode-hook
                magic-studio-inputs-mode-hook magic-studio-observations-mode-hook magic-filing-mode-hook
                magic-studio-prepared-mode-hook magic-studio-pause-mode-hook))
  (add-hook hook #'magic-studio--protect-view-faces))


(defvar wdired-mode-map)
(autoload 'magic-filing-teach-row "magic-filing" nil t)
(autoload 'magic-filing-continue "magic-filing" nil t)
(with-eval-after-load 'wdired
  (unless (lookup-key wdired-mode-map (kbd "C-c t"))
    (keymap-set wdired-mode-map "C-c t" #'magic-filing-teach-row))
  (unless (lookup-key wdired-mode-map (kbd "C-c m"))
    (keymap-set wdired-mode-map "C-c m" #'magic-filing-continue)))

(provide 'magic-studio-keys)
;;; magic-studio-keys.el ends here
