;;; magic-tools.el --- Ordinary Lisp capabilities in an open-ended investigation -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; One generative Atom proposes a batch of tool calls or a final answer.
;; The host owns the tools, target objects, loop, budget and stopping policy.
;; Program generation has a separate, explicit consumer.
;;; Code:
(require 'magic-sources)
(require 'magic-library)

(magic-defatom magic-tool-turn
  :tier "generation" :system "tool_turn_system" :template "tool_turn")
(magic-defatom magic-generate-lisp
  :tier "generation" :system "function_system" :template "function")

(cl-defstruct (magic-tool (:constructor magic-tool (name description arguments invoke)))
  "Local callable. ARGUMENTS is an alist of (string name . description).
INVOKE receives the argument hash table and returns Text. Only the name,
description and schema leave Emacs. Do not give a tool unbounded ambient
authority when a more specific closure is sufficient."
  name description arguments invoke)

(defun magic-tools--schema (tools)
  (let (names)
    (magic-json
     (vconcat
      (cl-loop for tool in tools for name = (magic-tool-name tool)
               for args = (magic-tool-arguments tool)
               do (unless (and (stringp name) (not (member name names))
                               (functionp (magic-tool-invoke tool))
                               (stringp (magic-tool-description tool))
                               (cl-every (lambda (k) (and (stringp (car k)) (stringp (cdr k)))) args)
                               (= (length args) (length (delete-dups (mapcar #'car args)))))
                    (user-error "Invalid or duplicate tool %s" name))
               (push name names)
               collect `((tool . ,name) (description . ,(magic-tool-description tool))
                         (arguments . ,(or args (make-hash-table :test 'equal)))))))))

(defun magic-tools--check-call (call tools)
  (let* ((name (and (hash-table-p call) (gethash "tool" call)))
         (args (and name (gethash "arguments" call)))
         (tool (cl-find name tools :key #'magic-tool-name :test #'equal)))
    (unless (and tool (= 2 (hash-table-count call)) (hash-table-p args)
                 (= (hash-table-count args) (length (magic-tool-arguments tool)))
                 (cl-every (lambda (k) (stringp (gethash (car k) args)))
                           (magic-tool-arguments tool)))
      (user-error "Unknown tool or invalid argument set"))
    (cons tool args)))

(defun magic-tools--call-key (call)
  (let ((tool (car call)) (args (cdr call)))
    (cons (magic-tool-name tool)
          (mapcar (lambda (arg) (gethash (car arg) args)) (magic-tool-arguments tool)))))

(cl-defun magic-investigate (goal tools initial &key (max-turns 6) (max-calls 12) preview)
  "Use GOAL, a list of TOOLS and INITIAL Text to conduct a bounded inquiry.
Return :status, :answer, :observations and raw :turns, even at a limit.
Distinct calls in one batch run in order. Only the model requests the
next batch. A tool error stops the loop. Never retry a possible effect."
  (unless (and tools (stringp goal) (stringp initial) (natnump max-calls)
               (natnump max-turns) (> max-turns 0))
    (user-error "Supply a goal, tools, initial Text and nonnegative budgets"))
  (let ((menu (magic-tools--schema tools)) (n 0) seen turns
        (history (list `((id . "start") (text . ,initial))))
        (rows (list (list :id "start" :text initial))))
    (cl-labels
        ((finish (result)
           (throw 'magic-tools-done
                  (append result (list :turns (reverse turns) :observations (reverse history)
                                       :tool-calls n))))
         (stop (status detail) (finish (list :status status :problem detail))))
      (catch 'magic-tools-done
        (dotimes (turn max-turns)
          (let* ((remaining (if (= turn (1- max-turns)) 0 (- max-calls n)))
                 (context (list (cons "goal" goal) (cons "tools" menu)
                                (cons "observations"
                                      (concat (format "Tool calls remaining: %d. Model turns after this one: %d. %s\n"
                                                      remaining (- max-turns turn 1)
                                                      (if (zerop remaining)
                                                          "Finish now with only the evidence acquired."
                                                        "Do not request more calls than remain."))
                                              (magic-json (vconcat (reverse history)))))))
                 (name 'magic-tool-turn))
            (when preview (throw 'magic-tools-done (magic-library-prepare name context)))
            (let* ((raw (magic-library-call name context))
                   (_ (push raw turns))
                   (reply (condition-case nil (magic-decision--parse raw)
                            ((magic-error json-error) (stop :invalid "Invalid tool response JSON"))))
                   (calls (and (hash-table-p reply) (gethash "calls" reply))))
              (if (not calls)
                  (let ((result (magic-library--checked raw #'magic-library--read rows)))
                    (when (and (hash-table-p reply) (stringp (gethash "answer" reply))
                               (equal (gethash "references" reply) []) (= (hash-table-count reply) 2))
                      (setq result (list :status :unsupported :answer (gethash "answer" reply))))
                    (finish result))
                (unless (and (vectorp calls) (> (length calls) 0) (= (hash-table-count reply) 1))
                  (stop :invalid "Expected one nonempty call array"))
                (when (> (length calls) remaining) (stop :limit "Tool call budget reached"))
                (let* ((checked (condition-case err
                                    (mapcar (lambda (c) (magic-tools--check-call c tools)) calls)
                                  (user-error (stop :invalid (error-message-string err)))))
                       (keys (mapcar #'magic-tools--call-key checked)))
                  (when (or (cl-intersection keys seen :test #'equal)
                            (/= (length keys) (length (delete-dups (copy-sequence keys)))))
                    (stop :repeated "Repeated tool request"))
                  (setq seen (append keys seen))
                  (dolist (call checked)
                    (let* ((tool (car call)) (args (cdr call)) (id (format "o%d" (cl-incf n)))
                           (output
                            (condition-case err
                                (magic-library--stage "invoke local tool"
                                  (funcall (magic-tool-invoke tool) args))
                              (magic-dispatch-aborted (signal (car err) (cdr err)))
                              (error (stop :tool-error (error-message-string err))))))
                      (unless (stringp output) (stop :tool-error "Expected Text from a tool"))
                      (push `((id . ,id) (tool . ,(magic-tool-name tool)) (arguments . ,args)
                              (text . ,(substring-no-properties output))) history)
                      (push (list :id id :text output :tool (magic-tool-name tool)
                                  :object (gethash "id" args)) rows))))))))
        (stop :limit "Inference turn budget reached")))))

(cl-defun magic-investigate-code (goal objects &key preview (max-turns 6) (max-calls 12))
  "Let the model navigate scoped Elisp definitions by opaque IDs.
The first request contains labels only. The model can ask for bodies and
direct callers. Never interpret a response as a path or Lisp expression."
  (let ((table (make-hash-table :test 'equal))
        (index (make-hash-table :test 'equal))
        (n 0))
    (cl-labels
        ((add (obj)
           (magic-object-check obj)
           (let* ((key (list (magic-object-buffer obj) (magic-object-start obj) (magic-object-end obj)))
                  (id (or (gethash key index) (format "f%d" (cl-incf n)))))
             (puthash key id index)
             (puthash id obj table)
             `((id . ,id) (label . ,(magic-object-label obj)))))
         (resolve (args)
           (magic-object-check (or (gethash (gethash "id" args) table)
                                   (user-error "No such local object")))))
      (unless (and objects (cl-every (lambda (o) (eq (magic-object-kind o) 'defun)) objects))
        (user-error "Capture Elisp definitions first"))
      (let* ((schema '(("id" . "An offered definition ID, such as f1")))
             (initial (magic-json (vconcat (mapcar #'add objects))))
             (tools
              (list
               (magic-tool "read" "Read the actual definition body." schema
                           (lambda (args) (magic-object-text (resolve args))))
               (magic-tool "callers" "List direct caller IDs and names via Xref. Use read for bodies." schema
                           (lambda (args)
                             (let* ((obj (resolve args)) (id (magic-sources--declared-name obj)))
                               (unless id (user-error "Expected an Elisp definition"))
                               (magic-json (vconcat
                                            (mapcar #'add
                                                    (magic-xref-callers id (magic-object-buffer obj))))))))))
             (result (magic-investigate goal tools initial :preview preview
                                        :max-calls max-calls :max-turns max-turns)))
        (if preview result (append result (list :objects table)))))))

(defun magic-program (goal contract examples &optional consumer)
  "Generate ordinary Lisp. Return its source or hand it to CONSUMER now.
CONSUMER is trusted caller code accepting one untrusted source string.
The program chooses whether to inspect, check, execute or save that Text.
No model-provided string is automatically read or evaluated by this helper."
  (let ((source (magic-library-call 'magic-generate-lisp
                                    (list (cons "goal" goal) (cons "contract" contract)
                                          (cons "examples" examples)))))
    (if consumer (funcall consumer source) source)))

(magic-library-register
 'tools
 '((magic-tool-turn . "Choose a batch of named Lisp tools or finish with cited findings.")
   (magic-generate-lisp . "Generate a lambda against an explicit interface. Returns source Text."))
 '((magic-investigate-code "Explore the actual call tree by asking Xref for callers and reading selected definitions."
                           "goal objects &key max-turns max-calls preview"
                           ("tool_turn_system" "tool_turn") "goal")))

(provide 'magic-tools)
;;; magic-tools.el ends here
