# Standard library

[Start here](../README.md) · [Examples](examples.md) · [Write an Atom](examples.md#write-an-atom)

Browse 212 operations from the 0.3.10.1 library. Each name opens its declaration
in the released source. In Emacs, run `M-x magic-shelf` to explore the installed
version. Press `TAB` on an Atom to see its inputs and instructions.

**Where to start**

- [Locate a passage](#semantic) and keep its location in the original document.
- [Compare revisions](#general) or [review a change](#development).
- [Resume an investigation](#work) with links to the evidence.

## Families

[Agenda (1)](#agenda) · [Algebra (5)](#algebra) · [Collections (2)](#collections) · [Control (2)](#control) · [Conventions (3)](#conventions) · [Demonstration (6)](#demonstration) · [Derivation (3)](#derivation) · [Destinations (3)](#destinations) · [Development (16)](#development) · [Discovery (5)](#discovery) · [Distinctions (5)](#distinctions) · [Editor (4)](#editor) · [Editor Actions (12)](#editor-actions) · [Editorial (4)](#editorial) · [Emacs (6)](#emacs) · [Evidence (24)](#evidence) · [Exploration (7)](#exploration) · [General (13)](#general) · [Induction (1)](#induction) · [Intervention (3)](#intervention) · [Investigation (2)](#investigation) · [Learning (1)](#learning) · [Macros (2)](#macros) · [Omissions (4)](#omissions) · [Passages (2)](#passages) · [Patterns (3)](#patterns) · [Procedures (4)](#procedures) · [Reading (2)](#reading) · [Research (16)](#research) · [Revision (2)](#revision) · [Routing (2)](#routing) · [Semantic (10)](#semantic) · [Source (1)](#source) · [Strategy (4)](#strategy) · [Structure (14)](#structure) · [Tools (3)](#tools) · [Work (15)](#work)

## Agenda

| Operation | Purpose | Inputs |
| --- | --- | --- |
| [`magic-agenda-reading`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-agenda.el#L58) | Brief a day from original headings and visible agenda evidence, with citations. | `purpose objects &key directory scope preview` |

[All families](#families)

## Algebra

| Operation | Purpose | Inputs |
| --- | --- | --- |
| [`magic-residual-claims`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-algebra.el#L8) | Extract incremental claims anchored in incoming text. | `:purpose :known :incoming` |
| [`magic-boundaries`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-algebra.el#L171) | Detect topic changes and returns in source order. | `purpose items` |
| [`magic-representatives`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-algebra.el#L232) | Select complementary examples by marginal coverage. | `purpose objects` |
| [`magic-read-contributions`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-algebra.el#L385) | Assess contributions, extract claims and audit them against their own sources. | `purpose objects` |
| [`magic-discover-and-measure`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-algebra.el#L126) | Discover distinctions and measure a collection. | `purpose examples` |

[All families](#families)

## Collections

| Operation | Purpose | Inputs |
| --- | --- | --- |
| [`magic-matches`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-collections.el#L595) | Test whether objects actually satisfy a condition, independently of relevance. | `criterion objects &key describe text preview` |
| [`magic-read-cover`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-collections.el#L457) | Cover requirements with complementary sources, then check every quotation. | `question objects &key split limit budget cost preview describe text` |

[All families](#families)

## Control

| Operation | Purpose | Inputs |
| --- | --- | --- |
| [`magic-route-multi`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-control.el#L21) | Test a set of independently selectable callbacks. | `request actions` |
| [`magic-route-tree`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-control.el#L53) | Choose one family, then one action from it. | `request families` |

[All families](#families)

## Conventions

| Operation | Purpose | Inputs |
| --- | --- | --- |
| [`magic-request-evidence`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-conventions.el#L37) | Identify the observations most likely to settle an uncertainty. | `question observations` |
| [`magic-find-counterexamples`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-conventions.el#L64) | Look for violations without treating missing evidence as contrary. | `rule cases` |
| [`magic-select-examples`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-conventions.el#L6) | Choose analogues and a contrast for the case at hand. | `target examples` |

[All families](#families)

## Demonstration

| Operation | Purpose | Inputs |
| --- | --- | --- |
| [`magic-infer-transformation`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-learning.el#L8) | Infer a transformation independently from changed pairs. | `:purpose :examples` |
| [`magic-infer-invariants`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-learning.el#L9) | Infer protections from changed, corrected and unchanged examples. | `:purpose :examples` |
| [`magic-extract-entities`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-learning.el#L10) | Discover explicit full names and short forms in a document. | `:entity_types :known_entities :document` |
| [`magic-assess-applicability`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-learning.el#L51) | Should this passage change in context, including exceptions? | `criterion objects &key context preview` |
| [`magic-check-preservation`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-learning.el#L69) | Compare each candidate with the original under explicit protections. | `protections objects &key preview` |
| [`magic-resolve-aliases`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-learning.el#L112) | Discover names and resolve ambiguous occurrences against the resulting vocabulary. | `purpose objects &key glossary preview` |

[All families](#families)

## Derivation

| Operation | Purpose | Inputs |
| --- | --- | --- |
| [`magic-field-sources`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-derivation.el#L6) | Infer extraction roles for unresolved demonstrated fields. | `:purpose :fields :examples` |
| [`magic-preservation-tests`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-derivation.el#L7) | Propose independent checks for properties retained across edits. | `:purpose :examples` |
| [`magic-check-next-revision`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-derivation.el#L191) | Infer preservation tests, then check the final change. | `purpose objects` |

[All families](#families)

## Destinations

| Operation | Purpose | Inputs |
| --- | --- | --- |
| [`magic-brief-into`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-emacs.el#L329) | Replace the final selected span with a brief of the preceding sources. | `focus objects &key preview` |
| [`magic-update-commitments`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-emacs.el#L400) | Reconcile earlier sources and insert unresolved items in the final Org subtree. | `instruction objects &key preview` |
| [`magic-review-in-place`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-emacs.el#L416) | Connect a document passage to a Magit hunk with reciprocal overlays. | `question objects &key split minimum preview` |

[All families](#families)

## Development

| Operation | Purpose | Inputs |
| --- | --- | --- |
| [`magic-dev-trace`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-development.el#L11) | Follow one execution path and cite exact expressions by source ID. | `:question :evidence` |
| [`magic-dev-contract`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-development.el#L13) | Extract caller obligations, outcomes, errors and persistent effects. | `:question :text` |
| [`magic-dev-fault`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-development.el#L15) | Connect a diagnostic to the first failing assumption and a falsifiable check. | `:question :diagnostic :text` |
| [`magic-dev-delta`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-development.el#L17) | Find a class of inputs whose behavior differs between revisions. | `:question :before :after` |
| [`magic-dev-test-plan`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-development.el#L19) | Design a discriminating regression check with quoted evidence. | `:question :evidence` |
| [`magic-dev-doc-drift`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-development.el#L21) | Assess a selected passage against a change and propose minimal wording. | `:question :evidence` |
| [`magic-dev-commit-subject`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-development.el#L23) | Draft one imperative Git subject from selected changes. | `:question :evidence` |
| [`magic-dev-commit-body`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-development.el#L25) | Explain a change in an editable commit body with separate source citations. | `:question :subject :evidence` |
| [`magic-dev-checks`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-development.el#L27) | Extract verifiable, source-anchored claims from a note or implementation. | `:question :text` |
| [`magic-dev-migration`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-development.el#L29) | Map interface changes to concrete caller adaptations and compatibility risks. | `:question :before :after` |
| [`magic-dev-risk`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-development.el#L31) | Review a diff for a specific correctness regression and counterevidence. | `:question :text` |
| [`magic-dev-compass`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-development.el#L153) | Find an entry point, then trace the behavior in the strongest sources. | `question objects &key describe text preview minimum` |
| [`magic-dev-change-lens`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-development.el#L306) | Extract claims from a note, then compare support in two revisions. | `question objects &key describe text preview` |
| [`magic-dev-watch`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-development.el#L238) | Connect passages to changed hunks in both directions and inspect one pair. | `question objects &key describe text preview split triage minimum objective` |
| [`magic-dev-test-gaps`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-development.el#L364) | Match anchored claims to tests and design a check for the weakest claim. | `question objects &key describe text preview minimum` |
| [`magic-dev-commit`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-development.el#L125) | Draft a Git subject and separately substantiate the body. Never commit. | `question objects &key describe text preview` |

[All families](#families)

## Discovery

| Operation | Purpose | Inputs |
| --- | --- | --- |
| [`magic-induce-criterion`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-discovery.el#L10) | Explain a distinction using exact positive and negative examples. | `:question :positive :negative` |
| [`magic-category-proposals`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-discovery.el#L12) | Propose overlapping, anchored categories before classifying. | `:question :evidence` |
| [`magic-by-example`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-discovery.el#L88) | Infer a rule from leading examples, then assess original objects and controls. | `question objects &key positive negative describe text preview` |
| [`magic-partition`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-discovery.el#L139) | Discover categories and assess their overlapping membership. | `question objects &key describe text preview minimum` |
| [`magic-shortlist-choose`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-discovery.el#L176) | Assess independently, then ask for one choice among the remaining objects. | `query objects &key minimum limit preview describe text` |

[All families](#families)

## Distinctions

| Operation | Purpose | Inputs |
| --- | --- | --- |
| [`magic-dimension-list`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-distinctions.el#L6) | Propose distinctions with supporting example IDs. | `:purpose :examples` |
| [`magic-case-proposal`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-distinctions.el#L7) | Construct a hypothetical case separating two rules. | `:first :second :context :form` |
| [`magic-pair-proposal`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-distinctions.el#L8) | Vary one property by a single anchored change. | `:dimension :example` |
| [`magic-observation-list`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-distinctions.el#L9) | Propose informative properties and possible readers. | `:objective :hypotheses :failures :operations` |
| [`magic-discover-dimensions`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-distinctions.el#L18) | Discover independently measurable differences in a collection. | `purpose examples` |

[All families](#families)

## Editor

| Operation | Purpose | Inputs |
| --- | --- | --- |
| [`magic-fit-fragment`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-editor.el#L12) | Fit one selected passage to surrounding Text at point. | `:intent :context :fragment` |
| [`magic-learn-edit`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-editor.el#L14) | Learn a test, transformation and invariants from observed buffer changes. | `:purpose :examples` |
| [`magic-transplant`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-editor.el#L107) | Pick an original fragment and replace the final span exactly. | `intent objects &key preview` |
| [`magic-transplant-adapted`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-editor.el#L111) | Pick a fragment and rewrite it to fit the final span. | `intent objects &key preview` |

[All families](#families)

## Editor Actions

| Operation | Purpose | Inputs |
| --- | --- | --- |
| [`magic-excerpt-choice`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-editor-actions.el#L10) | Locate one exact excerpt. | `:task :context :sources` |
| [`magic-indirect-choice`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-editor-actions.el#L11) | Choose one complete source to read in isolation. | `:task :context :sources` |
| [`magic-register-choice`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-editor-actions.el#L12) | Choose original values for a text register. | `:task :context :sources` |
| [`magic-xref-choice`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-editor-actions.el#L13) | Select sources for Xref navigation. | `:task :context :sources` |
| [`magic-annotation-choice`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-editor-actions.el#L14) | Propose a short note with a supporting passage. | `:task :context :sources` |
| [`magic-mark-excerpt`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-editor-actions.el#L277) | Mark an exact quotation in its original buffer. | `task objects` |
| [`magic-open-indirect`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-editor-actions.el#L282) | Read one source in an indirect buffer. | `task objects` |
| [`magic-store-selection`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-editor-actions.el#L287) | Store selected source text in a free register. | `task objects` |
| [`magic-show-xrefs`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-editor-actions.el#L292) | Offer matching original locations through Xref. | `task objects` |
| [`magic-annotate-source`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-editor-actions.el#L297) | Attach a reading note to one original passage. | `task objects` |
| [`magic-editor-checked`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-editor-actions.el#L401) | Route, propose and verify before applying an editor action. | `task objects` |
| [`magic-editor-act`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-editor-actions.el#L345) | Let a Decision choose one of five acting Atoms or abstain. | `task objects` |

[All families](#families)

## Editorial

| Operation | Purpose | Inputs |
| --- | --- | --- |
| [`magic-style-review`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-proof.el#L13) | Locate exact spans that may violate supplied editorial rules and propose revisions. | `:rules :text` |
| [`magic-argument-links`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-proof.el#L14) | Propose explicit prerequisites between existing paragraphs, with reasons. | `:purpose :paragraphs` |
| [`magic-editorial-scan`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-proof.el#L268) | Assign roles and test editorial distinctions across a shared document. | `purpose objects &key tests preview` |
| [`magic-order-argument`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-proof.el#L596) | Read roles and generate dependencies for a local paragraph ordering. | `purpose objects &key preview` |

[All families](#families)

## Emacs

| Operation | Purpose | Inputs |
| --- | --- | --- |
| [`magic-mark-files`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-emacs.el#L65) | Mark matching Dired entries. Other marks and files are left alone. | `instruction objects &key contents preview` |
| [`magic-jump`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-emacs.el#L78) | Move point to the chosen original object, or abstain. | `instruction objects &key text preview` |
| [`magic-tag-headings`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-emacs.el#L122) | Add the review tag to matching Org headings in one undo group. | `instruction objects &key tag preview` |
| [`magic-focus-hunks`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-emacs.el#L108) | Expand relevant Magit hunks and fold others. Never stage or discard. | `instruction objects &key preview` |
| [`magic-highlight`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-emacs.el#L164) | Highlight relevant captures in their original buffers. | `instruction objects &key minimum preview` |
| [`magic-edit-in-place`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-emacs.el#L197) | Replace one exact passage in an editable span. The buffer remains unsaved. | `instruction objects &key preview` |

[All families](#families)

## Evidence

| Operation | Purpose | Inputs |
| --- | --- | --- |
| [`magic-contextual-comparison`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-evidence.el#L436) | Compare two subjects while keeping interpretive context separate. | `:focus :first :second :context` |
| [`magic-extract-conditions`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-evidence.el#L14) | Identify testable rules and qualifying exceptions with exact source anchors. | `:purpose :sources` |
| [`magic-separate-voices`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-evidence.el#L15) | Separate an author's own interventions from embedded quotations and reports. | `:purpose :passages` |
| [`magic-reconstruct-intent`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-evidence.el#L16) | Recover scoped decisions using attribution notes and the original sources. | `:purpose :attribution :history` |
| [`magic-missing-alternative`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-evidence.el#L17) | Discover a missing option and show which evidence motivates it. | `:purpose :alternatives :evidence` |
| [`magic-discriminate`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-evidence.el#L18) | Formulate one question and distinguish the consequences of yes and no. | `:hypotheses :observations :available` |
| [`magic-compress-preserving`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-evidence.el#L19) | Shorten a reading under explicit protections and preserve attribution. | `:purpose :protections :material` |
| [`magic-unresolved-request`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-evidence.el#L20) | Extract candidate requests and commitments separately from later completion. | `:purpose :messages` |
| [`magic-propose-workspace`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-evidence.el#L21) | Assign coherent display roles to existing IDs for a working arrangement. | `:purpose :inventory :constraints` |
| [`magic-semantic-diff`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-evidence.el#L442) | Assess differences in scope, certainty, attribution and requirements. | `focus objects &key tests preview` |
| [`magic-explain-shift`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-evidence.el#L473) | Explain the strongest material shift for a chosen axis. | `focus objects &key axis minimum context preview` |
| [`magic-supersedes`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-evidence.el#L188) | Does each candidate supersede the first statement within scope? | `purpose objects &key preview` |
| [`magic-fulfils`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-evidence.el#L191) | Which candidates actually fulfil the first requirement? | `purpose objects &key preview` |
| [`magic-independent`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-evidence.el#L194) | Which sources offer independent evidence beyond the first one? | `purpose objects &key preview` |
| [`magic-exception-applies`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-evidence.el#L197) | Where does the first qualification matter? | `purpose objects &key preview` |
| [`magic-needs-clarification`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-evidence.el#L200) | Which alternatives need a consequential human choice? | `purpose objects &key preview` |
| [`magic-ready-to-act`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-evidence.el#L203) | Assess whether the prerequisites stated first are met. | `purpose objects &key preview` |
| [`magic-check-implementation`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-evidence.el#L226) | Extract obligations, then assess compliance and exceptions per source. | `purpose objects &key preview` |
| [`magic-trace-obligations`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-evidence.el#L230) | Extract requests, then assess fulfilment, independence and readiness. | `purpose objects &key preview` |
| [`magic-recover-decisions`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-evidence.el#L234) | Separate voices, reconstruct intentions and inspect later sources for supersession. | `purpose objects &key preview` |
| [`magic-clarifying-question`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-evidence.el#L276) | Find a missing alternative and ask a discriminating question when needed. | `purpose objects &key minimum preview` |
| [`magic-compress-audit`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-evidence.el#L252) | Find and preserve conditions, then test the resulting summary against each. | `purpose objects &key preview` |
| [`magic-recover-workspace`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-evidence.el#L321) | Rank working materials and propose a restorable arrangement of original views. | `purpose objects &key minimum limit windows preview` |
| [`magic-group-changes`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-evidence.el#L368) | Discover several intentions per hunk and design a test for a small group. | `purpose objects &key minimum preview` |

[All families](#families)

## Exploration

| Operation | Purpose | Inputs |
| --- | --- | --- |
| [`magic-schema-fields`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-exploration.el#L6) | Infer reusable semantic fields from examples. | `:purpose :examples` |
| [`magic-variation-list`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-exploration.el#L7) | Generate alternatives with explicit changes, risks and sources. | `:operation :purpose :preserve :count :materials` |
| [`magic-capability-ideas`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-exploration.el#L8) | Discover possible uses for available capabilities. | `:object :methods :context` |
| [`magic-factor`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-exploration.el#L10) | Find semantic fields shared by the supplied examples. | `purpose examples` |
| [`magic-simplify`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-exploration.el#L128) | Reduce complexity subject to a purpose. | `purpose objects` |
| [`magic-reframe`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-exploration.el#L133) | Represent a problem in a different vocabulary. | `purpose objects` |
| [`magic-discover-representation`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-exploration.el#L29) | Discover a schema and resolve its fields to source spans. | `purpose examples` |

[All families](#families)

## General

| Operation | Purpose | Inputs |
| --- | --- | --- |
| [`magic-ask`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-library.el#L44) | Answer a question with a quotation and flag missing facts. | `:question :text` |
| [`magic-summarize`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-library.el#L46) | Brief a reader on decisions, constraints and open questions. | `:focus :text` |
| [`magic-revise`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-library.el#L48) | Return the complete revised passage for comparison. | `:instruction :text` |
| [`magic-explain-source`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-library.el#L50) | Trace a behavior through calls, values and failure paths. | `:question :text` |
| [`magic-compare`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-library.el#L52) | Explain consequential differences between two versions. | `:focus :before :after` |
| [`magic-draft-reply`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-library.el#L54) | Draft a reply without inventing commitments or sending it. | `:instruction :text` |
| [`magic-read-evidence`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-library.el#L56) | Answer from ID-keyed sources with verbatim references as JSON. | `:question :evidence` |
| [`magic-propose-edit`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-library.el#L58) | Propose one exact old/new substitution as JSON or abstain. | `:instruction :text` |
| [`magic-decision-atom`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-decisions.el#L7) | Ask a native Decision group about one shared evidence Text. | `:questions :evidence` |
| [`magic-assess`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-library.el#L252) | Ask one predicate per object together and keep every probability. | `query objects &key describe text` |
| [`magic-choose`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-library.el#L258) | Choose an original object or explicitly abstain. | `query objects &key describe text` |
| [`magic-rank-and-read`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-library.el#L362) | Rank once, then answer with locally verified source quotations. | `query objects &key describe text minimum limit` |
| [`magic-locate-then-revise`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-library.el#L382) | Choose a target, then verify one proposed edit without applying it. | `instruction objects &key describe text` |

[All families](#families)

## Induction

| Operation | Purpose | Inputs |
| --- | --- | --- |
| [`magic-feature-proposals`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-induction.el#L6) | Select observable exceptions with measured supporting cases. | `:purpose :cases :features` |

[All families](#families)

## Intervention

| Operation | Purpose | Inputs |
| --- | --- | --- |
| [`magic-suspect-choice`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-intervention.el#L8) | Propose one available intervention. | `:goal :candidates :measurements` |
| [`magic-select-intervention`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-intervention.el#L56) | Resolve one untried intervention ID. | `goal candidates measurements` |
| [`magic-bisect-environment`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-intervention.el#L77) | Measure temporary substitutions until a match or bound. | `goal reference target variables measure` |

[All families](#families)

## Investigation

| Operation | Purpose | Inputs |
| --- | --- | --- |
| [`magic-audit-callers`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-inquiry.el#L253) | Check all direct callers, acquire evidence selected for each, then reconsider. | `question objects &key checks defer preview` |
| [`magic-derive-audit`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-inquiry.el#L269) | Infer anchored obligations, inspect every caller and follow its selected evidence. | `question objects &key defer preview` |

[All families](#families)

## Learning

| Operation | Purpose | Inputs |
| --- | --- | --- |
| [`magic-edit-successor`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-corrections.el#L11) | Propose an editable successor using observed corrections and a prior rule. | `:purpose :current :observations` |

[All families](#families)

## Macros

| Operation | Purpose | Inputs |
| --- | --- | --- |
| [`magic-play-macro`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-macros.el#L85) | Apply one recorded edit to matching spans from a grouped predicate. | `criterion objects &key action minimum preview` |
| [`magic-dispatch-macros`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-macros.el#L92) | Choose a different named macro or command per span and apply the edits together. | `criterion objects &key actions minimum preview` |

[All families](#families)

## Omissions

| Operation | Purpose | Inputs |
| --- | --- | --- |
| [`magic-omission-choice`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-omissions.el#L7) | Propose one omitted quotation or abstain. | `:purpose :source :draft :previous` |
| [`magic-find-omission`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-omissions.el#L15) | Ground a candidate omission in the original. | `purpose source draft` |
| [`magic-check-omissions`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-omissions.el#L35) | Check selected original passages against the full draft. | `purpose source draft quotes` |
| [`magic-repair-loop`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-omissions.el#L81) | Append independently verified omissions up to a bound. | `purpose source draft` |

[All families](#families)

## Passages

| Operation | Purpose | Inputs |
| --- | --- | --- |
| [`magic-fill-from-passages`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-passages.el#L109) | Select exact passages, ask on ambiguity, then replace the last span. | `criterion objects &key focus minimum strong always-ask review preview` |
| [`magic-synthesize-passages`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-passages.el#L129) | Select, optionally ask the programmer and synthesize into the last span. | `criterion objects &key always-ask review preview` |

[All families](#families)

## Patterns

| Operation | Purpose | Inputs |
| --- | --- | --- |
| [`magic-pattern-parts`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-patterns.el#L6) | Factor examples into fixed text, named fields and their example bindings. | `:purpose :examples` |
| [`magic-pattern-tail`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-patterns.el#L7) | Suggest only the missing suffix of an incomplete item. | `:objective :examples :context :partial` |
| [`magic-learn-template`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-patterns.el#L58) | Recover a common template and check every original example. | `purpose objects` |

[All families](#families)

## Procedures

| Operation | Purpose | Inputs |
| --- | --- | --- |
| [`magic-action-rules`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-demonstrations.el#L9) | Infer competing explanations of explicit action choices. | `:purpose :examples` |
| [`magic-procedure-steps`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-demonstrations.el#L10) | Extract a conditional procedure with evidence for each step. | `:purpose :prior :sources` |
| [`magic-generalize-procedure`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-demonstrations.el#L184) | Propose steps from observed work. | `purpose sources` |
| [`magic-explain-exception`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-demonstrations.el#L176) | Inspect evidence for an exception to a rule. | `rule cases` |

[All families](#families)

## Reading

| Operation | Purpose | Inputs |
| --- | --- | --- |
| [`magic-missing-context`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-reading.el#L12) | Identify a misleading omission with its original qualifying passage. | `:purpose :included :omitted` |
| [`magic-qualified-context`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-reading.el#L136) | Select sources and test which missing qualifications change the reading. | `question objects &key minimum restore preview` |

[All families](#families)

## Research

| Operation | Purpose | Inputs |
| --- | --- | --- |
| [`magic-research-requirements`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-research.el#L10) | Decompose a question into independently checkable requirements. | `:question` |
| [`magic-research-followup`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-research.el#L12) | Specify a decisive additional observation for each open requirement. | `:question :gaps` |
| [`magic-research-expand`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-research.el#L14) | Expand a question into literal search phrases and identifier fragments. | `:question` |
| [`magic-research-passages`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-research.el#L16) | Answer from incomplete search excerpts with exact quotations. | `:question :passages` |
| [`magic-research-claims`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-research.el#L18) | Extract attributed claims and the passages that support them. | `:question :evidence` |
| [`magic-research-synthesis`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-research.el#L20) | Write a brief with explicit claim citations for each paragraph. | `:question :claims` |
| [`magic-research-conflicts`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-research.el#L22) | Locate apparent disagreements across pairs of original sources. | `:question :evidence` |
| [`magic-research-resolve`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-research.el#L24) | Distinguish contradictions from changes, scope differences and uncertainty. | `:question :conflicts` |
| [`magic-research-assertions`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-research.el#L26) | Split a draft into verbatim assertions to check. | `:draft` |
| [`magic-research-citations`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-research.el#L28) | Review each assertion against primary evidence and cite the source. | `:assertions :evidence` |
| [`magic-research-coverage`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-research.el#L153) | Which parts of this question do the supplied sources answer? | `question objects &key describe text preview` |
| [`magic-research-next-reads`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-research.el#L204) | Identify gaps, then plan the next readings without fetching them. | `question objects &key describe text preview` |
| [`magic-research-find`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-research.el#L252) | Expand terms, locate literal hits in Lisp, then read the excerpts. | `question objects &key describe text preview radius` |
| [`magic-research-brief`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-research.el#L295) | Write a cited brief from claims anchored in unique source passages. | `question objects &key describe text preview` |
| [`magic-research-reconcile`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-research.el#L391) | Check paired quotations and explain how their claims differ. | `question objects &key describe text preview` |
| [`magic-research-audit`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-research.el#L424) | Check draft assertions against the originals and return evidence by claim. | `draft objects &key describe text preview` |

[All families](#families)

## Revision

| Operation | Purpose | Inputs |
| --- | --- | --- |
| [`magic-revise-witness`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-evolution.el#L243) | Turn a contradiction in prior results into a new Decision question and a Lisp measurement. | `:purpose :observations :features :evidence` |
| [`magic-revise-ranker`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-evolution.el#L11) | Propose a Lisp score and optionally a new semantic observation from actual trials. | `:objective :features :observations :evidence` |

[All families](#families)

## Routing

| Operation | Purpose | Inputs |
| --- | --- | --- |
| [`magic-propose-inputs`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-routing.el#L53) | Discover distinct evidence requirements from an objective alone. | `:objective` |
| [`magic-discover-routes`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-routing.el#L98) | Design a reading, assign original passages to each proposed Hole and keep the scores. | `purpose objects &key stage maximum describe text preview` |

[All families](#families)

## Semantic

| Operation | Purpose | Inputs |
| --- | --- | --- |
| [`magic-distinction-notes`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-semantic.el#L422) | Explain the relevant differences among candidate IDs. | `:objective :candidates` |
| [`magic-role-spans`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-semantic.el#L7) | Propose exact quotations and unique anchors for named roles. | `:roles :sources` |
| [`magic-extent-spans`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-semantic.el#L8) | Find nested text units and related passages in numbered lines. | `:criterion :focus :lines` |
| [`magic-align-collections`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-semantic.el#L9) | Align two complete ID-keyed collections, including splits and gaps. | `:criterion :left :right` |
| [`magic-distinguish-candidates`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-semantic.el#L425) | Annotate choices for a stated purpose, retaining the originals. | `objective candidates` |
| [`magic-resolve-reference`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-semantic.el#L476) | Resolve an expression to a candidate or abstain. | `expression candidates &key context` |
| [`magic-scope`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-semantic.el#L509) | Assess which passages a qualification governs. | `qualification candidates &key context` |
| [`magic-consequences`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-semantic.el#L297) | Check analogy, dependencies, interference and omission risk in one Decision. | `objective objects &key tests context` |
| [`magic-find-passages`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-semantic.el#L137) | Find original text matching a description across the selected sources. | `criterion objects` |
| [`magic-extent`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-semantic.el#L220) | Find inner, surrounding and related ranges in the original documents. | `criterion objects &key focus` |

[All families](#families)

## Source

| Operation | Purpose | Inputs |
| --- | --- | --- |
| [`magic-trace-callers`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-sources.el#L139) | Follow an Elisp definition through Xref, assess callers and quote selected code. | `question objects &key minimum limit follow preview` |

[All families](#families)

## Strategy

| Operation | Purpose | Inputs |
| --- | --- | --- |
| [`magic-select-executor`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-strategy.el#L23) | Select a trusted execution profile for the frozen request. | `item profiles` |
| [`magic-adaptive-call`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-strategy.el#L346) | Select an executor and run the prepared generation once. | `item profiles` |
| [`magic-sufficient`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-strategy.el#L71) | Decide whether an answer already meets the criterion. | `item criterion candidate` |
| [`magic-prefer`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-strategy.el#L76) | Compare anonymous answers in the original task context. | `item criterion candidates` |

[All families](#families)

## Structure

| Operation | Purpose | Inputs |
| --- | --- | --- |
| [`magic-principle`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-structure.el#L7) | Infer a scoped rule with a supporting passage from each example. | `:purpose :examples` |
| [`magic-unified-text`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-structure.el#L8) | Reconcile compatible claims without eliminating exceptions. | `:purpose :statements` |
| [`magic-abstraction`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-structure.el#L9) | Generalize a description while retaining qualifications. | `:purpose :passages` |
| [`magic-proposition-parts`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-structure.el#L10) | Separate assertions, conditions and attribution. | `:purpose :passages` |
| [`magic-implicit-premises`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-structure.el#L11) | Make unstated assumptions and unresolved dependencies explicit. | `:purpose :passages` |
| [`magic-claim-repair`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-structure.el#L6) | Propose one evidence-backed correction inside a selected claim. | `:draft :claim :evidence` |
| [`magic-category-revision`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-structure.el#L12) | Propose new category descriptions from corrected assignments. | `:purpose :criteria :corrections` |
| [`magic-generalize`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-structure.el#L42) | Derive a reusable principle and verify supporting quotations. | `purpose examples` |
| [`magic-specialize`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-structure.el#L70) | Assess applicability, exceptions and uncertainty in new cases. | `rule cases` |
| [`magic-decompose`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-structure.el#L54) | Recover independently addressable assertions and qualifications. | `purpose passages` |
| [`magic-explicate`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-structure.el#L59) | Recover implicit assumptions with verified source anchors. | `purpose passages` |
| [`magic-unify`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-structure.el#L46) | Combine compatible statements and check every reference. | `purpose statements` |
| [`magic-abstract`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-structure.el#L50) | Produce a grounded higher-level description. | `purpose passages` |
| [`magic-check-synthesis`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-structure.el#L193) | Synthesize and independently check each contribution. | `purpose passages` |

[All families](#families)

## Tools

| Operation | Purpose | Inputs |
| --- | --- | --- |
| [`magic-tool-turn`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-tools.el#L12) | Choose a batch of named Lisp tools or finish with cited findings. | `:goal :tools :observations` |
| [`magic-generate-lisp`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-tools.el#L14) | Generate a lambda against an explicit interface. Returns source Text. | `:goal :contract :examples` |
| [`magic-investigate-code`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-tools.el#L123) | Explore the actual call tree by asking Xref for callers and reading selected definitions. | `goal objects &key max-turns max-calls preview` |

[All families](#families)

## Work

| Operation | Purpose | Inputs |
| --- | --- | --- |
| [`magic-work-tasks`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-work.el#L6) | Find concrete work and distinguish completed or externally blocked steps. | `:instruction :evidence` |
| [`magic-work-dependencies`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-work.el#L8) | Identify necessary direct dependencies among extracted tasks. | `:instruction :evidence` |
| [`magic-work-commitments`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-work.el#L10) | Separate actual promises, explicit requests and unresolved requirements. | `:instruction :evidence` |
| [`magic-work-followups`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-work.el#L12) | Find later evidence of fulfillment, withdrawal, change or partial progress. | `:instruction :evidence` |
| [`magic-work-edit-sites`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-work.el#L14) | Locate exact passages needing a specific change to a note. | `:instruction :evidence` |
| [`magic-work-replacements`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-work.el#L16) | Draft targeted replacements against verified source anchors. | `:instruction :evidence` |
| [`magic-work-prose`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-work.el#L18) | Identify translatable fragments around code, names and protected literals. | `:instruction :evidence` |
| [`magic-work-translations`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-work.el#L20) | Translate individually anchored passages in context. | `:instruction :evidence` |
| [`magic-work-checkpoints`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-work.el#L22) | Identify completed work, unresolved risks and the current direction. | `:instruction :evidence` |
| [`magic-work-briefing`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-work.el#L24) | Write a re-entry brief tied to specific checkpoints. | `:instruction :evidence` |
| [`magic-work-frontier`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-work.el#L201) | Compute ready work, cycle members and the immediate effect of one completion. | `query objects &key describe text preview` |
| [`magic-work-reconcile`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-work.el#L255) | Match obligations to later evidence, retaining unresolved items. | `query objects &key describe text preview` |
| [`magic-work-revise`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-work.el#L329) | Propose disjoint edits to notes and assemble complete source-preserving drafts. | `query objects &key describe text preview keep` |
| [`magic-work-translate`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-work.el#L335) | Translate selected prose while protecting literals and line endings. | `query objects &key describe text preview keep` |
| [`magic-work-resume`](https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/lisp/magic-work.el#L271) | Build a dated re-entry brief with the original supporting passages. | `query objects &key describe text preview` |

[All families](#families)
