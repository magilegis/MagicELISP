<p align="center">
  <a href="https://magilegis.com/MagicELISP/">
    <picture>
      <source media="(prefers-color-scheme: dark)" srcset="docs/images/runtime-dark.png">
      <img alt="MagicELISP — Semantic computation in Emacs Lisp" src="docs/images/runtime.png" width="100%">
    </picture>
  </a>
</p>

<p align="center">
  <a href="#try-it">Install</a> ·
  <a href="https://magilegis.com/MagicELISP/">Interactive example</a> ·
  <a href="docs/examples.md">Examples</a> ·
  <a href="docs/operations.md">Standard library</a> ·
  <a href="MANIFESTO.md">Manifesto</a>
</p>

**MagicELISP extends Emacs Lisp with semantic computation.** Give an inference
a name, pass it arguments at runtime and use its result in ordinary Lisp.
Build a whole application from these operations or add one to a program
you already have.

## One branch of a file sorter

Where does ASCII art belong? A book designer wants it with the illustrations.
An archivist studying text terminals wants it with the text files.
The bytes are identical. The program learns the purpose at runtime.

```elisp
(magic-defatom suggest-folder
  :template "where-it-belongs"
  :tier "filing")

(or (known-format-folder file)
    (suggest-folder :rule rule :sample (file-sample file)))
```

This [design sketch](MANIFESTO.md#the-new-primitive-is-an-atom) assumes your
file helpers and a custom template. When the first function returns a folder,
`or` skips the inference entirely. Otherwise, the **Atom** named
`suggest-folder` gets the rule and a sample. Your code checks the proposal
and decides what to do with the file.

## A research application

Suppose you’re building a service that prepares incident briefs for shift
changes. It already has access to tickets, deployment notes and service logs.
What happened, and which original records support each claim?

Here is a **Molecule** from the standard library. Try it after installation.

```elisp
(require 'magic-research)
(magic-research-brief
 "Why did exports fail?"
 '("09:14 Export jobs timed out."
   "09:21 Workers ran out of disk space."
   "09:38 Exports resumed after cleanup.")
 :preview t)
```

This previews the first request locally. Once you [connect a model](#connect-a-model),
remove `:preview t` to send the example to your provider.

[Read the implementation](lisp/magic-research.el#L295). One Atom extracts claims.
Lisp checks the supporting quotations. If there are no claims, it stops.
Otherwise a second Atom writes the brief and Lisp checks the citation IDs.
Even a perfectly quoted sequence of events can leave the cause uncertain.

Your application decides when to collect more evidence or ask for review.
On a successful result, `(magic-research-sources result)` recovers the cited
objects in input order without another inference. You can pass your own
records using `:describe` and `:text` functions.

[Write an Atom](docs/examples.md#write-an-atom) · [Compose a Molecule](docs/examples.md#turn-a-repl-session-into-a-reusable-operation) · [Browse 212 operations](https://magilegis.com/MagicELISP/#library)

## Try it

In **Emacs 29.1 or later** with Git installed, press `M-:`, paste this form
and press `RET`. It installs the current branch.

```elisp
(package-vc-install
 '(magic :url "https://github.com/magilegis/MagicELISP" :lisp-dir "lisp"))
```

Use the research example above to inspect a local request. The built-in
`M-x magic-try` command also opens a small, self-contained setup example.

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
3. Run `M-x magic-try` to check the connection. Review the text and press
   `C-c C-c` to confirm one real request. Then try the research example.

The helper runs locally. Your chosen provider can receive the text in the
preview. Direct Lisp calls can send text immediately. [Setup and privacy](docs/setup.md)

## Why make this a language primitive?

A release tool can enumerate every change since a tag. Which of those changes
will force a user to edit an existing configuration? Give that judgment a name
and you can call it from the release tool, a migration assistant or a test
that checks draft upgrade notes. Each caller chooses the evidence and decides
what to do with the answer.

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
or [read the research Molecules](lisp/magic-research.el).

[Manual source](doc/magicelisp.texi) · [Language specification](spec/MAGIC-SPEC-0.3.md) · [AGPL-3.0-or-later](LICENSE)
