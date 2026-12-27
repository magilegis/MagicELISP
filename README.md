# MagicELISP

<p align="center">
  <picture>
    <source media="(prefers-color-scheme: dark)" srcset="docs/logo/dark/MagicELISP-horizontal.svg">
    <img alt="MagicELISP" width="480" src="docs/logo/light/MagicELISP-horizontal.svg">
  </picture>
</p>

**Emacs has `forward-word` and `forward-sentence`. How would you write `forward-promise`?**

[Try it](#try-it) · [Explore online](https://magilegis.com/MagicELISP/) · [Connect a model](#connect-a-model) · [Browse 212 operations](docs/operations.md) · [Write an Atom](docs/examples.md#write-an-atom) · [The Missing Predicate](PHILOSOPHY.md)

![The word send occurs twice. One sentence offers help. The other commits to a deadline.](docs/images/send.svg)

```elisp
(require 'magic-semantic-edit)
(magic-semantic-select "send" "Select a commitment, not an offer.")
```

Emacs finds both occurrences of `send`. Which one would you put on a
follow-up list? **MagicELISP lets you use that question as part of a Lisp program.**

If you submit the request, a model proposes matches in context. Lisp checks
the quoted text against the source and recovers its positions. A match can
be in the right place and still be a bad judgment. You can review or exclude
it. Moving between retained matches, marking them and passing them to
another function are ordinary local operations.

## Try it

In **Emacs 29.1 or later** with Git installed, press `M-:`, paste this form
and press `RET`. It installs the current branch.

```elisp
(package-vc-install
 '(magic :url "https://github.com/magilegis/MagicELISP" :lisp-dir "lisp"))
```

Run **`M-x magic-try`**. You get the two sentences above and the exact
request prepared for them. Press `q` to return to the sample. No Python
or account is needed to inspect it. Getting an answer requires inference.

**Change one thing.** Run `M-x magic-semantic-select`, enter `send`, then
enter *Select an offer that depends on the reader's wishes.* Inspect what
changed in the request. You just changed the program's selection rule.

<details>
<summary>Try a clean session without installing a package</summary>

This leaves a checkout in the current directory and starts a separate Emacs
without loading your init file.

```sh
git clone --depth 1 --branch v0.3.10.1 https://github.com/magilegis/MagicELISP.git
cd MagicELISP
emacs -Q -L lisp -l magic-setup -l magic-semantic-edit -f magic-try
```

</details>

<details>
<summary>Install a release without Git, or use your init file</summary>

Download [magic-0.3.10.1.tar](https://github.com/magilegis/MagicELISP/releases/download/v0.3.10.1/magic-0.3.10.1.tar).
Run `M-x package-install-file` on the tar file, then `M-x magic-try`.

For the built-in `use-package` on Emacs 30.1+, this form installs from Git.

```elisp
(use-package magic
  :vc (:url "https://github.com/magilegis/MagicELISP" :lisp-dir "lisp" :rev :newest)
  :defer t)
```

</details>

## Connect a model

If you already have `llmkit` on Emacs's executable path, skip to step 2.

1. With Python 3.11+ and `uv`, run the command below in a terminal.
   Alternatively, use [a virtual environment](https://github.com/magilegis/llm-kit#install).

   ```sh
   uv tool install https://github.com/magilegis/llm-kit/releases/download/v0.3.3.1/llmkit-0.3.3.1-py3-none-any.whl
   ```

2. Run `M-x magic-setup`. Choose a local or hosted model and assign it to
   `generation`. [Help if Emacs cannot find llmkit](docs/setup.md#emacs-cannot-find-llmkit).
3. Run `M-x magic-try` again. Review the text and press `C-c C-c` to confirm
   one real request. In the sample buffer, use `M-x magic-semantic-jump` to
   visit a match.

The helper runs locally. Your chosen provider can receive the text in the
preview. Direct Lisp calls can send text immediately. [Setup and privacy](docs/setup.md)

## From a word to a promise

A promise can be as short as *Friday.* There may be no `send` to search for.
Give the unit a name and a definition.

```elisp
(require 'magic-semantic-edit)
(magic-define-text-object 'promise
  "A reply committing the speaker to an action.
Include the question as outer context. Exclude predictions.")
```

Try this in a text buffer.

> Jo: When do you think upstream will ship the fix?<br>
> Sam: Friday.
>
> Jo: When will you send me your patch?<br>
> Sam: Friday.

Run `M-x magic-semantic-scan RET promise RET`, review and submit. The intended
match is the second reply. In the source buffer, use `M-x magic-semantic-next`
to move to a retained match. Evaluate either expression with `M-:`.

```elisp
(mapcar #'magic-object-text (magic-semantic-objects))
(mapcar #'magic-object-text (magic-semantic-objects t))
```

The first reads the selected passages. The second includes their outer
context. Neither asks the model again. Edit the source and the old ranges
are cleared.

## Why make this a language primitive?

A programmer can specify exactly how to traverse a mailbox, which people
to include, how to deduplicate messages and where to put the results.
What counts as a promise in a particular exchange is harder to specify.
MagicELISP gives that judgment a place in the program, a name and inputs
you can inspect. The programmer decides when to invoke it and what to do
with the answer.

An **Atom** names a single inference. A **Molecule** combines semantic
operations with ordinary Lisp. Your environment determines which models
execute them. You can change that mapping without editing the program.

[The Missing Predicate](PHILOSOPHY.md) · [Manifesto](MANIFESTO.md) · [Putting the Programmer Back in the Driver’s Seat](ESSAY.md)

## What would you like to build?

| Task | Start here |
| --- | --- |
| Turn a successful REPL session into a function | [Compose selected steps](docs/examples.md#turn-a-repl-session-into-a-reusable-operation) |
| Look for silent failures in HTTP 200 responses | [Rank log lines](docs/examples.md#find-failures-in-the-success-log) |
| Select an objection together with its reply | [Define a text object](docs/examples.md#select-an-objection-and-its-reply-as-a-text-object) |
| Use Dired, Magit, Org or the kill ring | [Editor commands](docs/examples.md#put-existing-commands-to-work) |
| Change one occurrence and undo the edit | [Checked replacements](docs/examples.md#replace-only-the-matches-you-meant) |

In Emacs, open `M-x magic-shelf` and press `TAB` on an Atom to read its
instructions, or run `M-x magic-studio` on a Lisp source file to inspect its
declarations without evaluating it. On GitHub, [browse the library](docs/operations.md)
or [follow the selection code](lisp/magic-semantic-edit.el).

[Manual source](doc/magicelisp.texi) · [Language specification](spec/MAGIC-SPEC-0.3.md) · [AGPL-3.0-or-later](LICENSE)
