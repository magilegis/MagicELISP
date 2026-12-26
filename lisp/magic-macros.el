;;; magic-macros.el --- Ask once, rehearse and repeat locally -*- lexical-binding:t -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; Names, macro recordings, native objects and writers stay in Emacs.
;; A Decision determines where to run or which action to use. The resulting
;; assignment is ordinary data, suitable for inspection and local overrides.
;;; Code:
(require 'magic-edits)
(require 'magic-editor)
(require 'magic-live)
(require 'magic-tools)
(require 'magic-occur)

(defvar-local magic-macro-actions nil
  "Action menu for this buffer. Each entry is (DESCRIPTION . ACTION).")
(defvar-local magic-macro-last-result nil "Latest result for reuse by a local command.")

(defun magic-macro--menu (actions)
  (unless (and actions (proper-list-p actions)) (user-error "Register one or more commands first"))
  (cl-loop for entry in actions for i from 1
           unless (and (consp entry) (stringp (car entry)) (not (string-blank-p (car entry)))
                       (or (commandp (cdr entry)) (functionp (cdr entry))))
           do (user-error "Each route needs a description and a local action")
           collect (list (format "a%d" i) (substring-no-properties (car entry)) (cdr entry))))

(cl-defun magic-macro-group (criterion objects actions &key describe text)
  "Prepare routes from CRITERION, OBJECTS and local ACTIONS, without inference.
The criteria name operations. No key sequence or function is sent.
A menu with one action is also valid. Every choice allows abstention."
  (let* ((routes (magic-macro--menu actions))
         (labels (cons '("none" . "No available action is appropriate. Keep this object unchanged.")
                       (mapcar (lambda (m) (cons (car m) (cadr m))) routes))))
    (append (magic-classification-group criterion objects labels :describe describe :text text)
            (list :routes routes))))

(cl-defun magic-macro-assign (result &key action (minimum 0.5) overrides)
  "Resolve RESULT locally. Each assignment retains its source row.
Accept a predicate assessment with one ACTION or a classification from
`magic-macro-group'. OVERRIDES maps IDs to t or nil for a predicate,
or to action labels, including \"none\", for a route. Never ask again."
  (magic-library--policy minimum nil)
  (let* ((rows (plist-get result :rows)) (routes (plist-get result :routes))
         (ids (mapcar (lambda (r) (plist-get r :id)) rows)))
    (unless (and rows (plist-get result :decision)
                 (or (and (eq (plist-get result :kind) 'assess) action)
                     (and (eq (plist-get result :kind) 'classify) routes)))
      (user-error "Choose an assessment and action, or a completed route group"))
    (dolist (o overrides)
      (unless (and (member (car o) ids) (if routes (or (assoc (cdr o) routes) (equal (cdr o) "none"))
                                        (memq (cdr o) '(t nil))))
        (user-error "Unrecognized override for %s" (car o))))
    (magic-edits--time 'assign
      (cl-loop for row in rows
               for id = (plist-get row :id) for override = (assoc id overrides)
               for win = (plist-get row :winner)
               for p = (if routes (cdr (assoc win (plist-get row :distribution)))
                         (plist-get row :probability))
               for label = (cond (override (cdr override)) ((< p minimum) nil) (routes win) (t t))
               for route = (and routes (assoc label routes))
               for fn = (if routes (nth 2 route) (and label action))
               when fn collect (list :id id :row row :object (plist-get row :object)
                                     :action fn :probability p :route (car route)
                                     :manual (and override t))))))

(defun magic-macro-plan (assignments)
  "Rehearse ASSIGNMENTS on copies without rewriting any originals."
  (let ((by-object (make-hash-table :test 'eq)))
    (dolist (a assignments) (puthash (plist-get a :object) (plist-get a :action) by-object))
    (append (magic-edit-plan
             (mapcar (lambda (a) (plist-get a :object)) assignments)
             (lambda (obj) (magic-replay-on-copy obj (gethash obj by-object))))
            (list :assignments assignments))))

(cl-defun magic-macro-apply (result &key action (minimum 0.5) overrides plan-only)
  "Perform only the chosen macros from RESULT. No routing is repeated.
A user-supplied action may itself invoke Magic. For a live command that
uses the original environment instead, call `magic-macro-at'."
  (let ((actions (magic-macro-assign result :action action :minimum minimum :overrides overrides)))
    (if (not actions) (list :status :abstained :count 0 :assessment result)
      (let ((plan (magic-macro-plan actions)))
        (if plan-only plan
          (append (magic-apply-edits plan) (list :assessment result)))))))

(cl-defun magic-play-macro (criterion objects &key (action last-kbd-macro) (minimum 0.5) preview)
  "Choose original spans once, rehearse ACTION, and commit all edits together."
  (unless (or preview action) (user-error "Record a macro first"))
  (magic-edits--validate objects)
  (let ((a (magic-matches criterion objects :preview preview)))
    (if preview a (magic-macro-apply a :action action :minimum minimum))))

(cl-defun magic-dispatch-macros (criterion objects &key actions (minimum 0.5) preview)
  "Choose among registered commands for each span in one Decision and edit.
ACTIONS defaults to `magic-macro-actions' in the original source buffer."
  (let* ((source (magic-edits--validate objects))
         (menu (or actions (buffer-local-value 'magic-macro-actions source)))
         (group (magic-macro-group criterion objects menu)))
    (if preview (magic-group-prepare group)
      (magic-macro-apply (magic-group-run group) :minimum minimum))))

(defun magic-macro-command (object result &optional id)
  "At original OBJECT invoke its chosen command from RESULT or abstain.
Pass ID to override the selected route. The choice can itself be Lisp,
a named keyboard macro or a command invoking a Molecule."
  (let* ((r (seq-find (lambda (row) (eq object (plist-get row :object))) (plist-get result :rows)))
         (label (or id (plist-get r :winner)))
         (action (assoc label (plist-get result :routes))))
    (unless r (user-error "Object is outside this assessment"))
    (cond (action (list :status :ok :route label :result result
                        :value (magic-macro-at object (nth 2 action))))
          ((equal label "none") (list :status :abstained :result result))
          (t (user-error "Unknown local command")))))

(defun magic-macro-register (description command)
  "Offer COMMAND under DESCRIPTION in this buffer's local route menu."
  (interactive (list (read-string "When should this run? " nil 'no-history)
                     (read-command "Named keyboard macro or command: ")))
  (magic-macro--menu (list (cons description command)))
  (setf (alist-get description magic-macro-actions nil nil #'equal) command)
  (message "%s · %d local routes" command (length magic-macro-actions)))

(defun magic-macro-rehearse-selected (action)
  "Rehearse ACTION over the current Occur selection without fresh inference."
  (interactive (list (or last-kbd-macro (user-error "Record a keyboard macro first"))))
  (let ((plan (magic-apply-to-objects (magic-occur-selected) action t)))
    (magic-macro-show-plan plan)))

(defvar-local magic-macro--plan nil)
(defvar-keymap magic-macro-plan-mode-map
  :parent special-mode-map
  "C-c C-c" #'magic-macro-commit
  "RET" (lambda () (interactive)
          (magic-object-visit (or (get-text-property (point) 'magic-edit-source)
                                  (user-error "Choose a change")))))

(define-derived-mode magic-macro-plan-mode special-mode "Magic Changes"
  "Each minus line is the original. Each plus line is the proposed replacement."
  (setq-local header-line-format "  RET source   C-c C-c apply once   q leave unchanged")
  (visual-line-mode 1))

(defun magic-macro-show-plan (plan)
  "Inspect PLAN and keep the original snapshot available until application."
  (let ((buf (generate-new-buffer "*Magic changes*")))
    (with-current-buffer buf
      (magic-macro-plan-mode)
      (setq magic-macro--plan plan)
      (let ((inhibit-read-only t))
        (insert (propertize (format "%d changes in %s" (plist-get plan :count)
                                    (buffer-name (plist-get plan :buffer))) 'face 'bold)
                "    ·    unsaved\n\n")
        (dolist (item (plist-get plan :edits))
          (let ((a (point)) (obj (plist-get item :object)))
            (insert (propertize (magic-object-label obj) 'face 'link) "\n")
            (if (plist-get item :changed)
                (insert (propertize (concat "− " (plist-get item :before)) 'face 'error) "\n"
                        (propertize (concat "+ " (plist-get item :after)) 'face 'success) "\n")
              (insert "  Unchanged\n"))
            (put-text-property a (point) 'magic-edit-source obj)
            (insert "\n")))
        (goto-char 1) (forward-line 2) (set-buffer-modified-p nil)))
    (pop-to-buffer buf)
    buf))

(defun magic-macro-commit ()
  "Apply this previously inspected plan without re-running any command."
  (interactive)
  (unless magic-macro--plan (user-error "No pending changes"))
  (let ((result (magic-apply-edits magic-macro--plan)))
    (setq magic-macro--plan nil
          header-line-format (concat "  Applied · " (plist-get result :summary) "    q close"))
    (with-current-buffer (magic-object-buffer (car (plist-get result :objects)))
      (setq magic-macro-last-result result))
    result))

(magic-library-register
 'macros nil
 '((magic-play-macro "Apply one recorded edit to matching spans from a grouped predicate."
                     "criterion objects &key action minimum preview" ("decision_questions" "decision_evidence")
                     "criterion" action)
   (magic-dispatch-macros "Choose a different named macro or command per span and apply the edits together."
                          "criterion objects &key actions minimum preview" ("decision_questions" "decision_evidence")
                          "criterion" action)))

(provide 'magic-macros)
;;; magic-macros.el ends here
