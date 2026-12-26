# Using Magic under Git (Companion to Part III)

**Status:** Non-normative companion. Nothing here changes what a template *is* (Part III Core defines that); everything here protects templates from a hostile environment — end-of-line conversion, filters, partial staging, untracked noise — and preserves the collaboration properties (line diffs, clean merges, durable blame) the store was chosen for. Recommendations were validated experimentally in the Git collaboration lab (Git 2.43/2.47).

---

## 1. Repository attributes

Git can transform bytes at check-in and checkout (`core.autocrlf`, clean/smudge filters, ident substitution, working-tree encodings). A repository containing templates should commit attributes that make exactness independent of contributor configuration. From the repository root:

    /templates/**/structure.jsonl   text eol=lf -filter -ident !working-tree-encoding
    /templates/**/text/*            -text -filter -ident !working-tree-encoding

Notes: patterns containing slashes are path-relative, so the naive `*.magic/text/*` form does **not** match nested paths — use the `/templates/**` forms above (verified with `git check-attr`). `magic init` should write these; CI should verify their effect on a fresh clone.

## 2. Payload emission (the `hybrid-1` predicate)

Both payload encodings decode losslessly, so which one an emitter chooses is a hygiene choice, made for Git and forge behavior:

- store a value **raw** unless it contains any Unicode scalar below U+0020 other than U+0009 (TAB) and U+000A (LF), or U+007F;
- otherwise store it **`utf8-b64`**.

Rationale: carriage returns invite EOL mangling; NUL and other C0 controls trip binary-classification in diffs and forge views (confirmed: a NUL passed raw through a local diff stream that a forge would refuse to render). Ordinary prose stays raw and fully reviewable. Treat this predicate as version `hybrid-1`; test forge rendering for C1 controls, NEL, U+2028/29, U+FEFF, and bidi controls before widening any "review-safe" claim.

## 3. Canonical emission bytes

For stable diffs and snapshots, emitters should write one byte form even though decoders accept more:

- **Ledger:** UTF-8 without BOM; no blank lines; no CR; no insignificant whitespace; fixed member order (`schema`; `id` then `text`/`hole` then `encoding`); exactly one LF after every record including the last.
- **`utf8-b64` payloads:** required padding, zero pad bits, no wrapping or internal whitespace, exactly one trailing LF.
- **JSON projection (for `textconv`/fixtures):** no BOM, fixed member order, no insignificant whitespace, literal UTF-8 for non-control scalars, one escape spelling for quote/backslash/controls, one final LF, duplicate members rejected.

## 4. Filesystem object types

Template entries should be ordinary regular files, Git mode `100644`. Validation should reject symlinks (a `text/<id>.txt` symlink can point outside the template tree), submodules, executable modes, and other object types.

## 5. Tracked versus untracked

Part III's rejection rules apply to the template's own entries. A live working directory also contains untracked noise — `.DS_Store`, editor swap files, transaction temporaries — which must not brick loading. Loaders and validators should operate on the tracked/index tree (or exactly the ledger-referenced entries), ignoring untracked files; committed-tree validation should reject unknown *tracked* entries inside a template directory.

## 6. Staging discipline

A structural change spans the ledger and payload files, and `git add -p` can stage them inconsistently (verified: a staged ledger hunk referencing an uncommitted payload file). Therefore:

- prose edits to existing text nodes are ordinary Git work — stage freely;
- structural operations (add/delete/split/merge/reorder nodes, hole changes) go through Magic-aware commands;
- `magic stage <template-dir>` stages a template as one unit under the index lock;
- `magic verify-index` materializes the staged tree and decodes every template, rejecting missing, orphaned, duplicate, or undecodable entries;
- run `verify-index` in a pre-commit hook and, mandatorily, in CI.

## 7. Expected merge behavior (fixture corpus)

A supported Git baseline should reproduce this matrix; ship it as fixtures and run it in CI against the Git versions you support:

| Concurrent change | Expected outcome |
|---|---|
| different Text nodes edited | clean merge |
| different lines in one Text node | clean merge |
| same line edited differently | ordinary text conflict in the payload file |
| insertions at different structural gaps | clean merge |
| insertions at the same structural gap | conflict in the ledger, one line per side, payloads intact |
| reorder vs. prose edit | clean merge; blame keeps prose provenance with the prose authors |
| delete vs. prose edit | modify/delete conflict |

The critical property: concurrent insertions into the same gap must never be silently assigned an unreviewed order.

## 8. Optional local tooling

- **`textconv`** rendering (via the JSON projection or a literal-block view) improves local `git diff`/`git show` for any binary or noisy content. It is display-only: hosts don't run it, and its output is not patchable.
- **Structural merge driver** (stable-node three-way merge) can auto-resolve reorder-vs-edit and cross-node cases locally. It lives in Git *config*, not in the repository: fresh clones and forges fall back to standard behavior, so never depend on it for correctness.

## 9. Reproducible packing

For byte-stable package artifacts: sorted entry paths (UTF-8 byte order), forward slashes, fixed timestamps (1980-01-01), stored (uncompressed) entries, no comments or extra fields, pinned creator/version fields. This is an artifact-hygiene recipe; nothing in the language consumes archive bytes.

## 10. Blame and review properties *(why this store)*

Measured on the lab corpus: prose edits render as literal line diffs reviewable on any forge; hosted line comments and suggestions attach to prompt lines; after a structural reorder, `git blame` attributes every prose line to its actual authors with no move-detection needed, and the reorganizer appears only in the ledger's history. These properties — not information theory — are why one template explodes into one-file-per-text-node in a checkout.
