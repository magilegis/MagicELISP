# Programming with MagicELISP

[Get started](../README.md#try-it) · [Browse the library](operations.md) · [How it works](../PHILOSOPHY.md)

The text and comparison examples use a model you assign to `generation`.
The log example and integration commands below use the `decision` tier with
a model that supports grouped decisions. Configure these in `M-x magic-setup`.

## Turn a REPL session into a reusable operation

In `M-x magic-repl`, press `C-c C-o` and choose `magic-compare`. Use `TAB` to
fill in two revisions of a public API and ask which callers could break.
Submit with `C-c C-c`. On the answer, press `C-c >` and choose `magic-ask`
to pass the answer along. Ask for the smallest example of a caller that
would expose the change. Submit again.

If you try the second step three times, you probably want to keep only one
of those attempts. Press `C-c M` on the result you like. The editor follows
explicit answer bindings and leaves out unrelated attempts. Choose which
inputs become arguments and which stay fixed. Press `p` to inspect the Lisp
or `s` to save a reusable operation.

![The composition editor keeps steps 1 and 3, omits an abandoned attempt and exposes one argument](../docs/images/composition.png)

This is a **Molecule**, a procedure that combines semantic operations.
You can also write one directly in Lisp, with ordinary loops, conditionals
and function calls.

## Write an Atom

An **Atom** names one model operation and makes it callable as a Lisp
function. Here is the library's comparison Atom.

```elisp
(magic-defatom magic-compare
  :tier "generation" :system "compare_system" :template "compare")
```

Here's a complete call using the bundled templates. Evaluate it with a
provider configured, or change `magic-library-call` to `magic-library-prepare`
to prepare the request locally without inference.

```elisp
(require 'magic-library)

(magic-library-call
 'magic-compare
 '(("focus"  . "Which callers need to change? Give a concrete example.")
   ("before" . "(defun lookup (key) (or (gethash key table) :missing))")
   ("after"  . "(defun lookup (key) (gethash key table))")))
```

Check the answer against two cases. Both a missing key and one explicitly
mapped to `nil` used to return `:missing`. Both now return `nil`.

To write your own Atom, open a blank worksheet with
`C-u M-x magic-studio-worksheet`. Type *Explain the result of (car nil).*
Select just `(car nil)`, press `C-c h` and name it `expression`.
That creates a **Hole**. Typing `⟨expression⟩` yourself
inserts literal text. You can paste Lisp, JSON or another template without
escaping any of it for MagicELISP.

Press `C-c p` to preview. Use `C-c t` to name the Atom and set its tier,
then `C-c C-w` to export the declaration and templates to a new directory.
The export omits the sample values bound to Holes. Literal text is saved.
When calling your exported Atom, set `:template-path` in `magic-env` to the
export directory containing `templates/`.

## Select an objection and its reply as a text object

Put point inside a discussion and run `M-x magic-semantic-focus`. Choose
`objection` or supply your own definition, such as *the objection, the reply
and any concession made in the reply*. Review and submit the request.

- **Emacs** — `M-x magic-semantic-mark` activates the inner region.
  With `C-u`, it includes the surrounding context. Use `M-w` to copy it.
- **Evil** — With the default bindings available, `viM` selects the inner
  text object and `yaM` yanks the outer one.
- **Lisp** — `(magic-semantic-bounds)` returns `(START . END)` at point.

Use `M-x magic-semantic-scan` to find units throughout the accessible buffer.
Once the results are in place, `M-x magic-semantic-next` moves among them.

## Find failures in the success log

Suppose a service returns HTTP 200 even when it silently drops part of a job.
Define this command, then run `M-x my-suspicious-successes` on a small log
sample. It submits the lines beginning with `HTTP 200 ` in one group.

```text
HTTP 200  export complete, 214 rows written
HTTP 503  retry in 30 seconds
HTTP 200  export complete, first 100 of 214 rows written
```

```elisp
(require 'magic-occur)
(require 'magic-edits)

(defun my-suspicious-successes ()
  "Rank apparently successful log entries by signs of lost work."
  (interactive)
  (let ((rows (seq-filter
               (lambda (row)
                 (string-prefix-p "HTTP 200 " (magic-object-text row)))
               (magic-buffer-lines))))
    (if rows
        (magic-occur "Did the job skip, drop or truncate any requested work?"
                     rows)
      (message "No HTTP 200 entries here"))))
```

Lisp skips the 503. Of the two remaining lines, the last one deserves a
closer look. Press `RET` to visit an original line or `t` to change the
cutoff locally. Narrow a real log first. The model sees each candidate
line, including any sensitive values in it.

## Put existing commands to work

| In | Run | Try this |
| --- | --- | --- |
| Dired | `M-x magic-dired-mark-matching` | “Mark travel receipts. Skip itineraries and boarding passes.” It uses basenames by default. Check the marks, then use Dired's `C` or `R`. |
| Magit | `M-x magic-magit-focus` | “Show changes that could make a retry send the same message twice.” It folds unrelated hunks already loaded in the diff. Nothing is staged. |
| Org | `M-x magic-org-tag` | Supply `waiting`, then “We need someone else to reply before we can proceed.” Matching headings get the tag in one undo group. |
| A source buffer | `M-x magic-yank` | “The version that closes the file on error.” Choose which kill-ring entries to consider. The command uses those entries and the current line to select an original fragment or abstain. |

## Two identical key sequences. Change one.

Suppose you're updating a manual. The binding for submitting a request has
changed. The binding for saving a local edit hasn't.

> Press `C-c C-c` to keep your changes in the draft. Once you've reviewed the
> request, press `C-c C-c` to send it.

With `query-replace`, you answer a question at every match. With MagicELISP,
you can write down the criterion once.

```elisp
(require 'magic-semantic-edit)

(magic-semantic-select
 "C-c C-c"
 "Select the key that sends a request. Leave local edits alone.")
```

Run this in a buffer containing the passage. Emacs finds the literal matches
locally and opens a preview of the matching paragraphs. If you send the
request, the model identifies occurrences in context. Lisp checks each
proposed quotation against the source and recovers its buffer position.

The screenshot shows two occurrences on the same line.
Here a named capture labels both roles with overlays.

![Consult previews two occurrences of C-c C-c on line 19, labelled save and send](../docs/images/semantic-units.png)

In a run over 36 guides, the literal search found 12 occurrences in seven
files. The semantic search picked the second occurrence on this line. A
Lisp function replaced it with the command name. One undo restored the guide.

## Replace only the matches you meant

After submitting the preview, return to the source buffer. Suppose the new submit binding is `C-c C-s`. After the search above, inspect
the highlighted occurrences. Use `M-x magic-semantic-toggle` at a match to
exclude or restore it. Evaluate these forms in `*scratch*`, then run
`M-x my-update-submit-key` back in the example buffer.

```elisp
(require 'magic-edits)

(defun my-update-submit-key ()
  "Replace the reviewed matches in this buffer."
  (interactive)
  (let ((matches (magic-semantic-objects)))
    (unless (and matches
                 (cl-every (lambda (m) (equal (magic-object-text m) "C-c C-c"))
                           matches))
      (user-error "Select the old key sequence first"))
    (when (yes-or-no-p (format "Replace %d matches? " (length matches)))
      (magic-apply-edits
       (magic-edit-plan matches (lambda (_) "C-c C-s"))))))
```

With only the submit occurrence selected, the result is a one-character diff.

```diff
-Press C-c C-c to keep your changes in the draft. Once you've reviewed the request, press C-c C-c to send it.
+Press C-c C-c to keep your changes in the draft. Once you've reviewed the request, press C-c C-s to send it.
```

Emacs checks that the ranges are current and disjoint, applies the
replacements as one undo group, and leaves the buffer unsaved.
No second inference is involved.

A check can establish that the quoted characters occur at a particular
position. You still decide whether the model picked the right occurrence.
