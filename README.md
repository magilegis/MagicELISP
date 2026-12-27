# MagicELISP

**The next great leap in programming happens at runtime.**

MagicELISP extends Emacs Lisp with **semantic operations** as an ordinary
computational primitive. Write the parts of a program you understand precisely
in Lisp; describe the judgments that depend on circumstances in natural
language; compose both into ordinary executable programs.

[Try it](#try-it) · [Examples](#examples) · [Write an Atom](#write-an-atom) · [Manifesto](MANIFESTO.md) · [Philosophy](PHILOSOPHY.md) · [Essay](ESSAY.md)

## Why MagicELISP?

MagicELISP is for writing **partially specified programs**. Ordinary Lisp fixes
the structure, data, control flow and invariants you know precisely. Explicit
semantic operations handle the part that depends on meaning when the program
actually runs. A regular expression can replace a recurring recognition rule; a
conditional can choose the next step; a semantic operation can handle the case
whose circumstances were not known when the code was written.

C gave programmers a way to write for machines that did not exist yet. MagicELISP
lets a program interpret a world its author did not anticipate. An **Atom** names
one inference, a **Molecule** composes semantic operations with ordinary Lisp,
and a **Spell** delegates a whole undertaking under programmer-supplied goals,
constraints and tools. You decide where intelligence belongs in your software.

The language model is opaque; the program does not have to be. Templates are
structured source, inputs can be inspected before inference, calls can be traced,
and model bindings belong to your environment rather than to the source code.

Read [the Manifesto](MANIFESTO.md) for the case for runtime intelligence,
[The Missing Predicate](PHILOSOPHY.md) for semantic computation, and [Putting the
Programmer Back in the Driver’s Seat](ESSAY.md) for the changing role of the
programmer.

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

In MagicELISP's own manual the two key sequences appear on **the same line**.
Here a named capture labels both roles with overlays.

![Consult previews two occurrences of C-c C-c on line 19, labelled save and send](docs/images/semantic-units.png)

In a run over 36 guides, the literal search found 12 occurrences in seven
files. The semantic search picked the second occurrence on this line. A
Lisp function replaced it with the command name. One undo restored the guide.

## Try it

With **Emacs 29.1+ and Git**, press `M-:`, paste this form and press
`RET` to install from the current development branch.

```elisp
(package-vc-install
 '(magic :url "https://github.com/magilegis/MagicELISP" :lisp-dir "lisp"))
```

Run **`M-x magic-try`**. Two sentences contain the word *send*.

> I can send the patch if you need it.
>
> I will send the patch by Friday.

Which one makes a commitment? The example runs this Lisp on a fresh buffer.

```elisp
(magic-semantic-select "send" "Select a commitment, not an offer.")
```

Emacs finds both occurrences and opens the actual request for inspection.
**Nothing has been sent.** Press `q` to return to the sample. Change a sentence
and run `M-x magic-semantic-select` with a different criterion. To get a
model's judgment, [connect a model](#connect-a-model), run `M-x magic-try`
again and confirm with `C-c C-c`.

<details>
<summary>Install with use-package, a release archive or a checkout</summary>

On **Emacs 30.1+**, the built-in `use-package` supports this init file form.
On Emacs 29, use the `package-vc-install` form above.

```elisp
(use-package magic
  :vc (:url "https://github.com/magilegis/MagicELISP" :lisp-dir "lisp" :rev :newest)
  :defer t)
```

For the packaged release, install
[`magic-0.3.10.1.tar`](https://github.com/magilegis/MagicELISP/releases/download/v0.3.10.1/magic-0.3.10.1.tar)
with `M-x package-install-file`. This release includes `magic-try` and supports
Emacs 29.1+. Evaluate `(require 'magic-semantic-edit)` if you want the manual
example below.

For a checkout, start a clean session from its root with the interactive
tools loaded:

```sh
emacs -Q -L lisp -l magic-studio-start -l magic-semantic-edit
```

In an existing Emacs, evaluate the following with the path to your checkout.
Keep the checkout’s `lisp/` and `library/` directories together.

```elisp
(add-to-list 'load-path (expand-file-name "~/src/MagicELISP/lisp"))
(require 'magic-studio-start)
(require 'magic-semantic-edit)
```

</details>

The core runtime, `magic-try`, preparation, setup and llm-kit integration work
on Emacs 29.1+. Source-position indexing in Magic Studio (`magic-studio-load.el`
and `M-x magic-studio` source indexing) still requires Emacs 30.1 because
Emacs 29 lacks `read-positioning-symbols`.

### Try the manual example above

1. Copy the two sentences about `C-c C-c` above into an empty text buffer.
2. Run `M-x magic-semantic-select`. Enter `C-c C-c` as the literal text and
   `Select the key that sends a request.` as the condition.
3. Inspect the prepared request. Press `q` to leave it unsent.

Try `M-x magic-shelf` to browse the library. Press `TAB` on an Atom to read
its instructions and inputs, `s` to visit its Lisp definition, or `RET` to
try it in the prompt REPL.

### Connect a model

For live inference, [install llm-kit](https://github.com/magilegis/llm-kit#install).
llm-kit 0.3.3.1 and current source support Python 3.11+. Start Emacs from the
shell with the virtual environment active.
In Emacs, use `M-: (executable-find "llmkit") RET` to check which executable
Emacs will run. If it returns `nil`, check your Emacs `exec-path`.

Run `M-x magic-setup`, choose a model for `generation` and return to the
example. The model can run locally or through a remote provider.

<details>
<summary>Provider options, configuration and diagnostics</summary>

On a fresh configuration it offers a guided first-run
choice: an existing provider, a local llama.cpp/Ollama/LM Studio endpoint, a
supported subscription/sign-in provider (OpenAI Codex, xAI Grok, Google
Antigravity CLI, Anthropic Claude Pro/Max, OpenRouter, Google AI Ultra, GitHub
Copilot, Z.ai GLM Coding Plan, Kimi Code Global/China, or Cursor/Devin/Kiro
onboarding), an API-key provider (DeepSeek, Gemini, OpenRouter, Z.ai/GLM,
Baidu Qianfan, SiliconFlow, StepFun, Xiaomi MiMo, MiniMax Token Plan, Alibaba
Coding/Token Plans, Qwen Portal, Tencent Hunyuan, ByteDance Volcengine Ark
(Doubao), ZenMux, and others), a custom endpoint, or inspection without
inference. Cursor, Devin and Kiro currently expose sign-in/credential
onboarding; their native inference protocols are not yet implemented in
llm-kit. Opening setup is passive: it does not infer,
start login, refresh tokens, consume credits, or modify another application's
credential store.

The local `llmkit stdio` helper runs as a private Emacs child process; no
listening port or separately managed llm-kit server is required. Credentials
and login flows belong to llm-kit (environment variables or its private
`~/.llmkit/credentials.json`). The MagicELISP configuration stores only tier
overrides.

Model browsing uses ordinary Emacs completion (including Vertico and Consult)
and distinguishes catalogued models from usable, verified, authentication
required, quota exhausted, unavailable and failed models. The tier editor
presents `generation`, `decision`, `summarize` (inheritance/alias), `local`
(private/local) and `expensive` (disabled fallback) slots while allowing
arbitrary tier names, ordered candidates, aliases, fall-through inheritance and
explicit disable overrides. Local model ids such as `qwen:32b:local` are stored
as structured endpoint/model bindings, so colons are never split ambiguously.

After the first setup, `M-x magic-connect` reloads saved configuration;
`M-x magic-list-models` and `M-x magic-browse-models` inspect availability;
`M-x magic-configure-tiers` edits overrides; `M-x magic-check-configuration`
diagnoses mappings without inference. In the setup buffer, `r` prepares a real
`magic-ask` Atom, shows the prepared request, and after confirmation sends it
once and shows the response and receipt. `o` shows account/credential slots,
`Q` shows usage/quota windows, and `x` logs out of llm-kit-owned credentials
while preserving external CLI/app stores.

</details>

Repeat the search. In the preview, press `C-c C-c` and confirm. Back in the
source buffer, run `M-x magic-semantic-jump` to visit a match. Consult adds
live previews if installed. Motion and selection use the retained results
locally. Editing the source clears the active ranges.

The search, text objects and comparison examples use `generation`. For the
log example and commands in the table, configure a **`decision`** tier with a
model that supports grouped decisions.

**What leaves Emacs?** The preview shows the prepared text. A local llm-kit
service may forward it to a remote provider. Narrow the buffer or select a
region to limit a search. Direct Lisp calls can send requests immediately.

## Examples

### Replace only the matches you meant

Suppose the new submit binding is `C-c C-s`. After the search above, inspect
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

### Select an objection and its reply as a text object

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

### Find failures in the success log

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

### Put existing commands to work

| In | Run | Try this |
| --- | --- | --- |
| Dired | `M-x magic-dired-mark-matching` | “Mark travel receipts. Skip itineraries and boarding passes.” It uses basenames by default. Check the marks, then use Dired's `C` or `R`. |
| Magit | `M-x magic-magit-focus` | “Show changes that could make a retry send the same message twice.” It folds unrelated hunks already loaded in the diff. Nothing is staged. |
| Org | `M-x magic-org-tag` | Supply `waiting`, then “We need someone else to reply before we can proceed.” Matching headings get the tag in one undo group. |
| A source buffer | `M-x magic-yank` | “The version that closes the file on error.” Choose which kill-ring entries to consider. The command uses those entries and the current line to select an original fragment or abstain. |

### Turn a REPL session into a reusable operation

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

![The composition editor keeps steps 1 and 3, omits an abandoned attempt and exposes one argument](docs/images/composition.png)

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
to construct the request offline.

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

## Read the implementation

- [The runtime](lisp/magic.el) defines `magic-defatom` and dispatches calls.
- [The template reader](lisp/magic-template.el) shows how Text and Holes fit together.
- [Semantic operations](lisp/magic-semantic.el) recover original passages and align revisions.
- [The editor commands](lisp/magic-semantic-edit.el) turn those results into motions, selections and text objects.

[The Manifesto](MANIFESTO.md) states the broader case for runtime intelligence; [The Missing Predicate](PHILOSOPHY.md) explains the language design; [Putting the Programmer Back in the Driver’s Seat](ESSAY.md) develops the argument for semantic computation as a new programming primitive.

Project home: [magilegis/MagicELISP](https://github.com/magilegis/MagicELISP).
AGPL-3.0-or-later. See [LICENSE](LICENSE).
