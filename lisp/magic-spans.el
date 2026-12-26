;;; magic-spans.el --- Read projections, cite original characters -*- lexical-binding:t -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

(require 'magic-objects)
(require 'subr-x)

(cl-defstruct (magic-source-index (:constructor magic-spans--index)) original body projection)

(defun magic-spans--body (source)
  (cond ((magic-source-index-p source) (magic-source-index-body source))
        ((magic-object-p source) (magic-object-text source))
        (t source)))

(defun magic-spans--original (source)
  (if (magic-source-index-p source) (magic-source-index-original source) source))

(defun magic-index-source (source)
  "Prepare a reusable snapshot with original coordinates for many lookups."
  (let ((text (copy-sequence (magic-spans--body source))))
    (magic-spans--index :original (magic-spans--original source) :body text
                        :projection (magic-normalized-projection text))))

(defun magic-normalized-projection (source)
  "Collapse runs of ordinary whitespace in SOURCE, keeping a boundary map.
Positions are zero-based in the captured Text. For a normalized slice
[a,b), offsets[a] and offsets[b] recover the exact original characters."
  (magic-objects--stage 'projection
    (let* ((body (magic-spans--body source))
           (map (make-vector (1+ (length body)) 0)) (i 0) (j 0) parts)
      (save-match-data
        (while (< i (length body))
          (let ((next (or (string-match "[ \t\r\n]+" body i) (length body))))
            (when (> next i)
              (push (substring body i next) parts)
              (while (< i next) (aset map (cl-incf j) (cl-incf i))))
            (when (< i (length body))
              (push " " parts)
              (setq i (match-end 0))
              (aset map (cl-incf j) i)))))
      (list :source source :text (mapconcat #'identity (nreverse parts) "")
            :offsets (seq-take map (1+ j))))))

(defun magic-find-occurrences (source quote &optional whitespace)
  "Locate every occurrence of QUOTE in SOURCE, including overlaps.
With WHITESPACE accept differences in wrapping. Never change case,
punctuation or spelling. The :quote in each result is original Text."
  (unless (and (stringp quote) (not (string-blank-p quote))) (user-error "Empty quotation"))
  (let* ((body (magic-spans--body source))
         (projected (and whitespace
                         (if (magic-source-index-p source) (magic-source-index-projection source)
                           (magic-normalized-projection source))))
         (text (if projected (plist-get projected :text) body))
         (map (plist-get projected :offsets))
         (needle (if whitespace (plist-get (magic-normalized-projection quote) :text) quote))
         (pos 0) hit found)
    (while (setq hit (string-search needle text pos))
      (let* ((stop (+ hit (length needle)))
             (a (if map (aref map hit) hit)) (b (if map (aref map stop) stop))
             (literal (substring body a b)))
        (push (list :object (magic-spans--original source) :start a :end b :quote literal
                    :match (if (equal quote literal) 'exact 'whitespace)) found))
      (setq pos (1+ hit)))
    (nreverse found)))

(cl-defun magic-resolve-span (source quote &key (whitespace t))
  "Resolve one or more excerpts. Never silently choose between locations.
SOURCE is Text, a captured object or a prepared index.
A fragment list must resolve
uniquely in order. Intervening characters remain in the returned span.
Use :whitespace nil for strict occurrence lookup. This is a reader only."
  (let* ((original (magic-spans--original source))
         (changed (and (magic-object-p original)
                       (condition-case nil (progn (magic-object-check original) nil) (user-error t)))))
    (cond (changed (list :status :changed :object original))
          ((consp quote)
           (let* ((parts (mapcar (lambda (q) (magic-resolve-span source q :whitespace whitespace)) quote))
                  (failure (seq-find (lambda (p) (not (memq (plist-get p :status) '(:exact :whitespace)))) parts)))
             (cond (failure (list :status (plist-get failure :status) :parts parts))
                   ((cl-loop for (x y) on parts thereis (and y (> (plist-get x :end) (plist-get y :start))))
                    (list :status :missing :parts parts))
                   (t (let ((a (plist-get (car parts) :start)) (b (plist-get (car (last parts)) :end)))
                        (list :status :fragmented :object original :parts parts :start a :end b
                              :quote (substring (magic-spans--body source) a b)))))))
          (t (let ((all (magic-find-occurrences source quote whitespace)))
               (cond ((null all) (list :status :missing))
                     ((cdr all) (list :status :ambiguous :occurrences all))
                     (t (append (list :status (if (eq (plist-get (car all) :match) 'exact) :exact :whitespace))
                                (car all)))))))))

(defun magic-assertion-context (span &optional scope)
  "Frame a resolved SPAN inside its captured source only.
SCOPE is quote, sentence, paragraph, surrounding (default) or document.
Offsets are zero-based in the original capture. The marked statement and
its supporting context remain separate. No live widening or acquisition."
  (let* ((origin (plist-get span :object))
         (text (magic-spans--body origin))
         (a (plist-get span :start)) (b (plist-get span :end))
         (level (or scope 'surrounding)))
    (unless (and (memq (plist-get span :status) '(:exact :whitespace :fragmented))
                 (natnump a) (natnump b) (< a b) (<= b (length text))
                 (equal (substring text a b) (plist-get span :quote)))
      (user-error "Need a resolved assertion with original coordinates"))
    (when (magic-object-p origin) (magic-object-check origin))
    (magic-objects--stage 'assertion-context
      (let ((lo a) (hi b))
        (pcase level
          ('quote nil)
          ('document (setq lo 0 hi (length text)))
          ((or 'paragraph 'surrounding 'sentence)
           (with-temp-buffer
             (insert text)
             (setq-local sentence-end-double-space nil)
             (goto-char (1+ a))
             (if (eq level 'sentence)
                 (progn (forward-char 1) (backward-sentence))
               (dotimes (_ (if (eq level 'paragraph) 1 2))
                 (if (re-search-backward "\n[ \t]*\n" nil t)
                     (goto-char (match-beginning 0))
                   (goto-char (point-min)))))
             (setq lo (min a (1- (point))))
             (goto-char b)
             (if (eq level 'sentence) (forward-sentence)
               (dotimes (_ (if (eq level 'paragraph) 1 2))
                 (unless (re-search-forward "\n[ \t]*\n" nil t) (goto-char (point-max)))))
             (setq hi (max b (1- (point))))))
          (_ (user-error "Unknown assertion scope")))
        (list :object origin :scope level :start lo :end hi :span span
              :before (substring text lo a) :claim (substring text a b)
              :after (substring text b hi))))))

(defun magic-assertion-text (span &optional scope)
  "Render the marked claim in SPAN with its exact surrounding language."
  (let ((ctx (magic-assertion-context span scope)))
    (magic-json `((before . ,(plist-get ctx :before))
                  (claim . ,(plist-get ctx :claim))
                  (after . ,(plist-get ctx :after))))))


(defun magic-assertion-passage (span &optional scope)
  "Present SPAN in original reading order, with the focus named separately.
Use when the model should read intact sentences across the span boundaries."
  (let ((ctx (magic-assertion-context span scope)))
    (concat "Focus\n" (plist-get ctx :claim) "\n\nPassage\n"
            (plist-get ctx :before) (plist-get ctx :claim) (plist-get ctx :after))))

(provide 'magic-spans)
;;; magic-spans.el ends here
