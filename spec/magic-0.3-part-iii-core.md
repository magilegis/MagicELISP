# MagicELISP 0.3 Specification — Part III: Templates (Core)

**Status:** Draft for ratification, simplified per the minimality ruling. This Part defines everything MagicELISP must agree on about templates: the model, the meaning, the store, and the Emacs Lisp boundary. Everything that protects templates from hostile environments (version control, editors, filesystems) lives in the non-normative companion *Using Magic under Git* and in tooling.

**Conformance language:** MUST, MUST NOT, SHOULD, and MAY as in BCP 14 (RFC 2119, RFC 8174). Text marked *(informative)* is non-normative.

MagicELISP 0.3 implements the constructs defined here. *(informative:* Appendix A lists constructs that do not exist in this language.*)*

---

## 1. Laws

**Law T1 — Payload independence.** Template structure is represented by information whose interpretation is independent of every possible template-text value. No conforming component may infer structure by scanning template text, and no profile, projection, or extension may assign structural meaning to any character or byte sequence within the decoded template text. There are no reserved characters, no delimiters, and no escape rules in template text.

**Law T2 — Emacs Lisp invariance.** A template's complete structure MUST be recoverable by the template decoder alone, without parsing or executing Emacs Lisp. Template objects contain no Lisp-language material and no Lisp-owned metadata.

**Law T3 — Exact text.** Template text is a sequence of Unicode scalar values; its canonical octet representation is the shortest-form UTF-8 encoding of those values. A storage encoding MAY frame or reversibly encode those octets, but decoding MUST recover exactly the same octet sequence. No MagicELISP component may normalize Unicode, insert or remove newlines, canonicalize whitespace, or otherwise transform the decoded text value, at any layer.

---

## 2. The Template Model

A template is an ordered sequence of nodes:

    Template {
        nodes: [ Text(id, value) | Hole(id, name) ]
    }

**Nodes.** The sequence is unconstrained: adjacent `Text` nodes, adjacent `Hole` nodes, leading or trailing holes, empty `Text` values, and an empty sequence are all legal. Segmentation of text across nodes is an authoring convenience with no semantic effect (§3).

**Node IDs.** Each node carries an opaque 128-bit identity, rendered as 32 lowercase hexadecimal characters, unique within the template. IDs are nonsemantic: they exist so editors, tools, and the store can address nodes stably across edits and reorders. Tools MUST NOT derive IDs from content.

**Hole names.** A hole carries exactly one field, its name, matching `[A-Za-z_][A-Za-z0-9_]*`. Holes are the template's signature: the invariant interface that Emacs Lisp code binds and that variants of a template preserve. Repeated names are legal; every occurrence of a name receives the value bound to that name. Occurrences needing different values need different names. There is no other hole metadata — no types, projections, renderers, or defaults at the template layer (§5).

**Text values.** Arbitrary Unicode scalar text under Law T3. A text value may contain anything — `{{ }}`, this grammar, a serialized template — with no effect (Law T1).

---

## 3. Meaning

**Normalization.** The meaning of a node sequence is its normalized form — chunks strictly interleaved with holes, `len(chunks) == len(holes) + 1`:

    chunks = [""]; holes = []
    for node in nodes:
        Text(_, v)  →  chunks[-1] += v
        Hole(_, n)  →  holes.append(n); chunks.append("")

Adjacent text concatenates; adjacent, leading, or trailing holes induce empty chunks; the empty template normalizes to `chunks=[""], holes=[]`. Normalization performs no text transformation (Law T3). Re-segmenting text or regenerating node IDs never changes a template's meaning.

**Materialization.** Given a value for each distinct hole name, the rendered text is `chunk[0] · value(hole[0]) · chunk[1] · … · value(hole[n−1]) · chunk[n]`. Materializing with any hole name unbound MUST fail with an error naming that hole. MagicELISP MAY diagnose bound names that no hole uses. *(informative:* tools may surface the unbound-hole error earlier — at load, in CI, in an editor — by dry-checking a template against its declaration; that is error timing, not an additional semantic rule.*)*

---

## 4. The Store

### 4.1 Layout

One template is one directory:

    templates/t_<name>/
        structure.jsonl
        text/<node-id>.txt      # raw payload
        text/<node-id>.b64      # base64 payload

`<name>` is the logical template name, matching `[a-z_][a-z0-9_-]*`, at most 64 characters, unique within a program. The fixed `t_` prefix is storage syntax, not part of the name; it keeps every storage path portable (including past reserved Windows device basenames) without an exclusion list. The `text/` directory MAY be absent when the template has no `Text` nodes.

### 4.2 The ledger

`structure.jsonl` is UTF-8, one JSON object (RFC 8259) per line:

    {"schema":"magic.template/1"}
    {"id":"<32hex>","text":"text/<32hex>.txt","encoding":"utf8-raw"}
    {"id":"<32hex>","hole":"<hole-name>"}
    {"id":"<32hex>","text":"text/<32hex>.b64","encoding":"utf8-b64"}

The first line is the header. Each following line is one node, in template order. A text line's referenced filename MUST equal the node's `id` with the extension matching its `encoding`. The ledger holds the node sequence and nothing else: no selectors, arms, policy, or any Lisp-owned fact (Law T2).

Decoders MUST reject: a missing or malformed header; records missing required members or carrying unknown members; IDs violating the grammar or duplicated; hole names violating the grammar; text records referencing missing files; payload files not referenced by the ledger; and undecodable payloads. *(informative:* rejection scope is the template's own entries; how a checkout distinguishes these from untracked environment noise such as `.DS_Store` is a tooling matter — see the companion.*)*

### 4.3 Payloads

**`utf8-raw`:** the file's bytes are exactly the value's UTF-8. No byte is added or removed; an empty value is an empty file.

**`utf8-b64`:** the file contains RFC 4648 base64 (standard alphabet, padding required, zero pad bits) of the value's UTF-8; a single trailing LF is permitted and ignored.

Both encodings are legal for any value; the ledger states which is in use, and decoding recovers the identical value either way (Law T3). *(informative:* emitters should store ordinary prose raw and use `utf8-b64` for values containing control characters — the exact predicate, chosen for version-control and forge safety, is in the companion.*)*

### 4.4 The package

A MagicELISP package is the program tree — Emacs Lisp source plus `templates/` — zipped verbatim: identical relative paths, identical bytes. Unpacking a package yields the tree; there is no other representation, no conversion, and no second truth. *(informative:* reproducible packing — sorted entries, fixed timestamps, stored compression — is a tooling recommendation for anyone who wants byte-stable artifacts; nothing in this Part consumes archive bytes.*)*

---

## 5. The Emacs Lisp Boundary

**Ownership.** The template owns its ordered structure, exact text, and hole names — the signature. Emacs Lisp code owns everything about *using* a template: the reference to it by name, the values and projections bound to each hole name, selectors (`for:`), arms, labels, tiers, placement, `on_unsupported`, contracts. There is no template-side metadata file of any kind.

**Discoverability.** Every MagicELISP Atom declaration MUST have one canonical, statically extractable shape, adjacent to the template reference, such that a reader can locate its selectors, arms, labels, and policy by searching for the Atom's name and read them without understanding the surrounding Lisp semantics. The metadata vocabulary is the declaration surface; its punctuation is Emacs Lisp syntax.

**Static recoverability.** MagicELISP declaration metadata MUST be recoverable without executing arbitrary Emacs Lisp. The `magic-defatom` declaration lowers its macro plist to the common declaration model.

**Runtime requirements.** *(informative:* the store demands of MagicELISP only ordinary file reading, parsing one JSON object per line, decoding base64 and UTF-8, and one statically readable `magic-defatom` declaration form. Emacs Lisp satisfies all five with its standard library.*)*

---

## 6. Tooling Scope *(informative)*

This Part owes tooling a scope, not an implementation.

**Projected editing.** Tools may present Emacs Lisp source and templates as one virtual document, rendering holes as atomic inline objects. Writeback addresses nodes by ID; displayed text is never re-parsed to recover structure, and pasted text is always literal content — no glyph sequence creates a hole.

**The JSON projection.** Tools exchange templates as a direct JSON rendering of the node list (`{"id":…,"text":…}` / `{"id":…,"hole":{"name":…}}`). It is a tool protocol — for LLM authoring interfaces, diffs, and diagnostics — not a second stored form.

**Version control.** The store is deliberately Git-native: prose edits are line diffs in payload files; structural edits touch the ledger. The hardening that makes this safe in practice — attributes preventing byte transformation, whole-template staging, checkout validation, merge-behavior fixtures — is specified in the companion document *Using Magic under Git*.

---

## Appendix A — Not in this language *(informative)*

Template fences and the island scanner; width escalation and F−1 delimiters; textual hole syntax and escaping rules of any kind; template-side projection syntax (`| json`, `| default`); template-side metadata files; the filename-grammar chunk store; the framed-text store; the canonical binary template object and its codec; source-value, semantic, and shape digests over stored bytes; conversion-witness and authority machinery; persisted `TemplateIR`/`BindingIR` artifacts; registration records and source maps; migration tooling of any kind.

## Appendix B — Reserved *(informative)*

`Fragment` nodes (a node referencing another template by name, for shared parts) — a schema version event; widening of hole-name or template-name grammars — grammars may widen, never narrow; a settled file suffix for packages — deliberately unassigned pending collision review.
