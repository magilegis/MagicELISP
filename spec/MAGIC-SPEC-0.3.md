# MagicELISP 0.3 — Language Specification

**Status:** ratified core per the 2026-08 minimality rulings. Part III
(Templates, Core) is normative and included verbatim; its conformance
fixtures are the executable half of this spec.

**Governing principle:** *Magic errors only on what it cannot execute.*
A call naming a hole the template lacks, a template that does not decode,
a tier the environment cannot resolve at call time. Everything else —
call counts, structure, naming, style — is at most tooling advice.

## 1. The core model (the index card)

```text
A template is stored content with named holes. No escaping exists.
An atom is a declared callable binding a template to a tier
  (optionally: a system template, variants).
Calling the atom fills holes BY NAME with text values, sends one
  request via llm-kit, and returns the reply. The call is ordinary
  Emacs Lisp: guard it, loop it, compose it — your program is the plan.
The environment maps tier names to ranked endpoints; llm-kit picks
  the first feasible and reports what it did (the receipt).
Every call appends one line to the trace: what ran, where, what it
  cost, what came back.
```

If MagicELISP's core model stops fitting on this card, the addition is
rejected or moved to tooling.

## 2. Templates

Part III (bundled: `magic-0.3-part-iii-core.md`) is normative: node
sequence of Text and Hole, payload independence (Law T1), Emacs Lisp
invariance (Law T2), exact text (Law T3), 128-bit nonsemantic node IDs,
name-keyed holes — *every occurrence of a name receives the value bound
to that name; occurrences needing different values need different
names; no types, projections, renderers, or defaults at the template
layer.* Normalization folds any node sequence to chunks+holes
(`len(chunks) == len(holes)+1`). Rendering is concatenation; rendered
text is inert and never rescanned. The store is the ledger-plus-payload
directory form (`structure.jsonl` + `text/<id>`, `raw` or `utf8-b64`
per the `hybrid-1` predicate); the Git companion is non-normative
tooling guidance. Identity digests are tooling, not core.

## 3. Atoms and calls

An atom is created by one declaration naming at minimum a template and
a tier. Declarations use the `magic-defatom` macro carrying the vocabulary: `template`, `tier`, `system`,
`variants` (each variant: template + optional `for:` binding-fact
selector and/or `arm:` label), `on_unsupported`
(`fold` | `reject`, default `fold`). Module-level declaration is the
convention tooling sees; the language does not police placement.

Calling the atom supplies hole values as named arguments. Values are
text; a non-text value is converted only through an explicit call-site
projection — `magic-json(x)` (canonical JSON: sorted keys, compact,
UTF-8) or ordinary Emacs Lisp. There is no implicit stringification. Values are
captured once, at the call.

Cardinality needs no law: the atom *is* the call. A function that
guards, retries, or fans out atoms is ordinary Emacs Lisp (call it a
molecule if the word helps; nothing enforces it).

## 4. Dispatch (the llm-kit seam)

One choke point: every provider-backed call becomes one dispatch
bundle — atom identity, tier *name*, rendered-or-referenced components,
variant family with selectors/arms, flat name→text values — answered by
one receipt recording candidates considered, typed skips, chosen
binding and variant, placement decision, attempts, and status-tagged
usage (`exact | estimate | unknown`; unavailable is never zero).
llm-kit owns selection (rank-first-feasible over the env's ranked
chain), placement lowering (native system channel when the binding has
one; otherwise fold to user-prefix, or skip the pair when the atom
says `reject`), materialization, transport, and admission. Magic never
selects, tokenizes, retries across the boundary, or re-derives from
receipts. Once a request is sent it is committed: no cancellation
exists anywhere in the system.

Topology is deployment, not semantics: llm-kit may be embedded
in-process where Emacs makes that free, or run as a local helper
process that Emacs manages; both speak the identical contract.
When multiple programs share endpoints, the daemon is the topology
under which rate limits are true. Executing an Atom requires a
configured inference provider; inspection, template rendering and
local preparation require no provider and never fabricate a reply.

## 5. Environment, budget, trace

The environment is data owned by deployment, never by definitions:
tier name → ranked candidate list, plus binding facts consumed by
selectors, plus (reserved) a `budget` table — max calls / tokens /
spend enforced best-effort at the choke point with a typed
`budget_exceeded` refusal. Serialization is MagicELISP tooling.

The trace is one appended line per call: id, atom, tier, chosen
binding/variant/arm when dispatched, duration, status-tagged usage,
ok-or-error, receipt attached verbatim. Nothing richer is core;
anything richer is derived by tooling from these lines and receipts.

## 6. Runtime floor

MagicELISP requires only: the Part III decoder (a JSONL reader plus
base64), one registration form, one call function, and either an
embedded llm-kit or a local stdio helper. Blocking calls are the
supported floor; async is an Emacs convenience. Linux and macOS are
primary; Windows support follows from the socket topology.

## 7. What does not exist in 0.3

Fences, delimiters, escaping, hole projections/types/defaults in
templates, call-object indirection, atom bodies, cardinality
contracts and their vocabulary (exact/guarded/optional, transitive
counts, laundering), placement rules on call sites, region laws,
identity digests in core, definition version conflicts and
generations, envelopes and run manifests, program summaries and link
reports as runtime obligations, caches, replay, streaming, hedging,
cost optimization, C-axis selectors, factories (a function may
parameterize a call; only an author writes a declaration), and any
compatibility machinery for prior versions.
