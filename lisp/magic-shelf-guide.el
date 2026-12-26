;;; magic-shelf-guide.el --- Authored paths and return types for the shelf -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:
;; This is presentation metadata, never a dispatch plan.  G describes a
;; generation request even if Lisp subsequently requires parseable JSON.
;; D describes a native Decision group, independent of question count.
;;; Code:
(require 'subr-x)

(defconst magic-shelf-guide--atoms
  '((magic-ask prose "Answer with a supporting quotation" "Identify the gap if evidence is missing.")
    (magic-summarize prose "Focused brief")
    (magic-revise prose "Complete replacement Text" "Return the original if a safe revision is impossible.")
    (magic-explain-source prose "Behavior and source trace")
    (magic-distinction-notes json "One distinction per candidate ID")
    (magic-omission-choice json "One candidate source quotation or null")
    (magic-suspect-choice json "One intervention ID or null")
    (magic-excerpt-choice json "Source ID and unique quote")
    (magic-indirect-choice json "One source ID")
    (magic-register-choice json "IDs of originals to copy")
    (magic-xref-choice json "IDs for navigation")
    (magic-annotation-choice json "One anchored note")
    (magic-feature-proposals json "Measured predicates with supporting cases")
    (magic-field-sources json "Field extraction instructions with located examples")
    (magic-preservation-tests json "Independent preservation tests with evidence IDs")
    (magic-schema-fields json "Shared roles with example references")
    (magic-variation-list json "Proposals with differences, sources and risks")
    (magic-capability-ideas json "Proposed goals with method IDs and preconditions")
    (magic-dimension-list json "Distinct tests and their source IDs")
    (magic-case-proposal json "A hypothetical witness and predicted outcomes")
    (magic-pair-proposal json "A proposed change to one dimension")
    (magic-observation-list json "Candidate measurements and operation IDs")
    (magic-residual-claims json "Incremental claims with exact quotations")
    (magic-action-rules json "Alternative explanations with supporting demonstration IDs")
    (magic-procedure-steps json "Conditional steps with cited evidence")
    (magic-principle json "Proposed principle and original evidence IDs")
    (magic-unified-text json "One coherent formulation with supporting excerpts")
    (magic-abstraction json "Higher-level description and evidence")
    (magic-proposition-parts json "Distinct propositions and their contexts")
    (magic-implicit-premises json "Inferred assumptions, dependencies and unresolved references")
    (magic-claim-repair json "One anchored correction with a reason and a supporting quotation")
    (magic-category-revision json "Candidate descriptions with correction IDs")
    (magic-pattern-parts json "Shared literals, named Holes and example bindings")
    (magic-pattern-tail json "One proposed suffix or abstention")
    (magic-role-spans json "Named quotes with occurrence anchors")
    (magic-extent-spans json "Inner, outer and related line ranges")
    (magic-align-collections json "Corresponding groups and explicit gaps")
    (magic-contextual-comparison prose "Two marked subjects compared under separate context")
    (magic-compare prose "Comparison of two versions")
    (magic-draft-reply prose "Unsent reply body")
    (magic-read-evidence json "Answer and source quotations" "No support gives a null answer and no references.")
    (magic-propose-edit json "One old/new substitution" "Return null when no precise change is warranted.")
    (magic-decision-atom native "Typed answers and probabilities" "One group. No host threshold or selection here.")
    (magic-category-proposals json "Anchored category array" "An empty array declines to propose categories.")
    (magic-induce-criterion json "Rule, boundaries and example anchors" "Return null if no defensible rule emerges.")
    (magic-dev-trace json "Trace and source quotations")
    (magic-dev-contract prose "Caller contract and open questions")
    (magic-dev-fault prose "Diagnosis and a falsifying observation")
    (magic-dev-delta prose "Caller-visible differences")
    (magic-dev-test-plan json "Proposed test and source quotations")
    (magic-dev-doc-drift json "Documentation review and references")
    (magic-dev-commit-subject prose "One Git subject line" "Empty Text if no material change is discernible.")
    (magic-dev-commit-body json "Commit body and supporting diff excerpts")
    (magic-dev-checks json "Up to four anchored requirements" "An empty array means no supported check.")
    (magic-dev-migration prose "Migration advice for callers")
    (magic-dev-risk prose "Risk review with evidence status")
    (magic-research-requirements json "Independent questions" "An empty array means no checkable requirement.")
    (magic-research-followup json "Proposed readings keyed by gap")
    (magic-research-expand json "Literal search terms" "An empty array means no search intent.")
    (magic-research-passages json "Answer and excerpt references" "A null answer declines unsupported synthesis.")
    (magic-research-claims json "Claims with verbatim anchors" "An empty array means no supported claim.")
    (magic-research-synthesis json "Paragraphs with claim IDs" "An empty array means no supported answer.")
    (magic-research-conflicts json "Pairs of quoted observations" "An empty array means no apparent conflict.")
    (magic-research-resolve json "Verdict and explanation per pair")
    (magic-research-assertions json "Verbatim assertions in draft order" "An empty array means nothing to check.")
    (magic-research-citations json "Verdict and citations per assertion")
    (magic-work-tasks json "Anchored task records")
    (magic-work-dependencies json "Directed dependency edges" "An empty array denotes independent tasks.")
    (magic-work-commitments json "Obligations with direct quotations")
    (magic-work-followups json "Later evidence for obligations" "No supported updates gives an empty array.")
    (magic-work-edit-sites json "Candidate spans for edits")
    (magic-work-replacements json "Replacements keyed by passage")
    (magic-work-prose json "Translatable spans with anchors")
    (magic-work-translations json "Translations keyed by passage")
    (magic-work-checkpoints json "Checkpoints with source quotations")
    (magic-work-briefing json "Brief with supporting passage IDs")
    (magic-propose-inputs json "Distinct evidence requirements for a reading")
    (magic-infer-transformation prose "Transferable edit or NONE")
    (magic-infer-invariants prose "Demonstrated protections or NONE")
    (magic-extract-entities json "Names and abbreviations linked to source IDs")
    (magic-extract-conditions json "Conditions, limits and exceptions with original anchors")
    (magic-separate-voices json "Original statements, reported claims and quotations")
    (magic-reconstruct-intent json "Intentions with status and scope")
    (magic-missing-alternative json "Candidate omissions tied to a source")
    (magic-discriminate json "A discriminating question with two continuations" "Abstain when neither answer would matter.")
    (magic-compress-preserving prose "Shorter prose with enumerated protections")
    (magic-unresolved-request json "Requests, promises and outstanding dependencies")
    (magic-propose-workspace json "Prioritized views, each referring to a real candidate ID")
    (magic-edit-successor json "Revised applicability, change, invariants and reason" "Decline unsupported corrections.")
    (magic-style-review json "Source spans, house rules and optional replacements" "No violations returns an empty list.")
    (magic-argument-links json "Proposed dependencies between paragraph IDs" "Unconnected paragraphs need no edge.")
    (magic-missing-context json "Omitted evidence and misleading implications" "Require one exact quotation per objection.")
    (magic-fit-fragment prose "Insertion fitted to both sides of point")
    (magic-learn-edit json "Applicability test, transformation and invariants" "An inconsistent demonstration can yield null.")
    (magic-revise-witness json "New question, measurement and aggregation" "Only an explicit follow-up collects evidence and changes the judgment.")
    (magic-revise-ranker json "Hypothesis, Lisp score and optional Decision criterion" "The generating Atom never runs the candidate.")
    (magic-generate-lisp lisp "Lambda source Text" "Return nil if the contract cannot be met. No evaluation.")
    (magic-tool-turn json "Tool batch or final answer" "Request a batch of calls or finish the investigation."))
  "Entries are (NAME FORMAT EXPECTED-CONTENT OPTIONAL-STOP).")

(defconst magic-shelf-guide--programs
  '((magic-assess "D" "Probabilities per object"
     "One predicate per object in a single group." "Returns all rows without a cutoff.")
    (magic-distinguish-candidates "G" "Original candidates with short comparative notes"
     "Consider the whole set together." "Check complete ID coverage before display.")
    (magic-resolve-reference "D" "Original referent and competing choices"
     "Choose among the supplied objects." "Abstain on insufficient evidence.")
    (magic-scope "D" "Independent judgments on candidate passages"
     "Check each passage against the same qualification." "Keep ambiguous and unknown separate.")
    (magic-consequences "D" "Independent scores and the original objects"
     "Compare the first item to the rest and test every omission." "Keep all scores without applying effects.")
    (magic-check-next-revision "GD" "A fixed set of tests applied to the last change"
     "Learn from at least two earlier changes." "Stop when no grounded test is proposed.")
    (magic-factor "G" "Shared semantic roles and evidence"
     "Infer recurring fields across examples." "Fewer than two examples cannot support a schema.")
    (magic-simplify "G" "Simplified proposal and a risk to check"
     "Reduce complexity under the supplied goal." "Returns no proposal on abstention.")
    (magic-reframe "G" "An alternative representation"
     "Change the vocabulary used to describe the problem." "Check the proposed mapping before relying on it.")
    (magic-discover-representation "GG" "Named cells with original spans"
     "Infer roles and then capture occurrences." "Keep empty cells and rejected anchors visible.")
    (magic-discover-dimensions "G" "Questions grounded in example IDs"
     "Propose distinct tests for individual objects." "Abstain when no distinction is supported.")
    (magic-boundaries "D" "One retained choice for each adjacent gap"
     "Assess changes and returns in source order." "A single object requires no call.")
    (magic-representatives "D" "Selected originals and coverage gains"
     "Assess representation then choose by marginal coverage." "Stop at the budget or zero gain.")
    (magic-read-contributions "DGD" "Candidate contributions, incremental claims and source checks"
     "Check each new claim only against its source." "Stop when nothing qualifies or no claims remain.")
    (magic-discover-and-measure "GD" "Proposed dimensions and a grouped questionnaire"
     "Measure each example on the discovered axes." "Stop if no dimensions were proposed.")
    (magic-select-examples "D" "Original demonstrations with a contrast when available"
     "Assess examples relative to the target." "Keep only instructive comparisons.")
    (magic-request-evidence "D" "Possible discriminating observations"
     "Judge what evidence could settle the question." "No acquisition or effects.")
    (magic-find-counterexamples "D" "Potential rule violations and the complete distribution"
     "Check observed outcomes." "Separate unknown from outside.")
    (magic-generalize-procedure "G" "Ordered steps, conditions and exact source references"
     "Review a procedure recovered from actual work." "No generated steps are executed.")
    (magic-explain-exception "G" "Possible reasons for an exceptional case"
     "Identify assumptions behind a departure." "Skip unresolved evidence.")
    (magic-generalize "G" "Rule, sources and verified spans"
     "Induce a testable rule from cases." "Abstain or require one unique reference per source.")
    (magic-specialize "D" "Case outcomes with full distributions"
     "Apply one rule independently to each original." "Separate exceptions, exclusions and uncertainty.")
    (magic-decompose "G" "Atomic assertions, conditions and attribution"
     "Check each proposed quotation locally." "Unresolved anchors remain separate.")
    (magic-explicate "G" "Possible implicit premises"
     "Keep the original passage for each inference." "A checked quotation does not prove a conjecture.")
    (magic-unify "G" "One formulation with original passages"
     "Merge compatible commitments." "Can abstain on conflict.")
    (magic-abstract "G" "General description and sources"
     "Reduce detail while retaining scope." "Require support from each source.")
    (magic-check-synthesis "GD" "Synthesis and per-source preservation judgments"
     "Unify sources then compare each to the synthesis." "No Decision on abstention.")
    (magic-learn-template "G" "Template with example bindings"
     "Factor common structure and reconstruct every example." "Reject any mismatch.")
    (magic-find-passages "G" "Verified source spans and unresolved anchors"
     "Resolve each quotation within its unique anchor." "Unresolved matches remain separate.")
    (magic-extent "G" "Checked inner and outer ranges with related passages"
     "Map line IDs back to the original text." "No match returns an empty collection.")
    (magic-semantic-diff "D" "Independent difference scores on every pair"
     "Compare a baseline with the other objects on four axes." "Use magic-diff-select to change the lens locally.")
    (magic-explain-shift "DG" "Selected pair and explanation"
     "Score independent changes → explain the strongest passing pair." "Skip generation when no pair passes.")
    (magic-discover-routes "GD" "A template and retained source-to-Hole scores"
     "Propose evidence needs from the objective → assess each source for each proposed use."
     "An empty or invalid plan skips assessment. Empty Holes stay unbound.")
    (magic-choose "D" "Selection and distribution"
     "One exclusive choice over the originals and none." "None leaves the selected row empty.")
    (magic-rank-and-read "DG" "Ranked sources and cited answer"
     "Assess → filter and rank → read evidence as JSON." "No qualifying source skips reading. The reader can abstain.")
    (magic-locate-then-revise "DG" "Verified edit proposal"
     "Choose target → propose an old/new pair as JSON." "No target skips generation. A null edit leaves the text unchanged.")
    (magic-read-cover "DG" "Coverage plan and cited answer"
     "Judge source relationships → select complementary sources → read as JSON."
     "No selected source skips reading. The reader can abstain.")
    (magic-brief-into "G" "Changed destination span"
     "Generate a prose summary → replace the final selected span."
     "An empty brief or a changed source or target prevents insertion.")
    (magic-update-commitments "GG" "Ledger and inserted Org markers"
     "Extract obligations as JSON → match later evidence as JSON → insert open items."
     "No verified obligations skips matching. Existing fingerprints suppress duplicates.")
    (magic-review-in-place "DG" "Checked review and linked overlays"
     "Judge passages and hunks together → generate a cited JSON review → annotate both."
     "No eligible pair skips review. Failed verification prevents annotation.")
    (magic-dev-compass "DG" "Selected code and cited trace"
     "Choose an entry and assess relevance in one group → trace selected code as JSON."
     "No entry and no qualifying source skips tracing.")
    (magic-dev-change-lens "GDD" "Two distributions per claim"
     "Extract claims as JSON → independently assess old and new implementations → compare support."
     "No verified claim skips both judgments. Neither revision consumes the other’s answer.")
    (magic-dev-watch "DG" "Passage, change and cited review"
     "Judge drift and reverse support together → review the selected pair as JSON."
     "No eligible passage with positive reverse support skips the review.")
    (magic-dev-test-gaps "GDG" "Coverage and cited test plan"
     "Extract claims as JSON → judge claim/test pairs → draft a test for the weakest gap as JSON."
     "No claims skips assessment. No gap below the minimum skips the test plan.")
    (magic-dev-commit "GG" "Commit draft with references"
     "Draft a prose subject → generate a cited JSON body."
     "An unusable subject skips the body. Nothing is staged or committed.")
    (magic-by-example "GD" "Induced rule and probabilities"
     "Generate an anchored rule as JSON → assess all objects, including the examples."
     "Abstention or a missing example anchor skips assessment.")
    (magic-partition "GD" "Overlapping membership groups"
     "Propose categories as JSON → judge each object/category pair in one group."
     "Empty or invalid categories skip membership checks.")
    (magic-shortlist-choose "DD" "Shortlist and final selection"
     "Assess independently → filter and rank → choose among survivors."
     "An empty shortlist skips the choice. The second Decision can abstain.")
    (magic-matches "D" "Probabilities of membership per original"
     "Ask one predicate for each actual instance in a shared group." "No threshold is applied here.")
    (magic-qualified-context "DGD" "Selected context and verified omissions"
     "Assess candidates → generate objections with omitted Text → reconsider only anchored risks."
     "No split skips review. No objection skips the last Decision.")
    (magic-assess-applicability "D" "Contextual eligibility" "Ask when to intervene under the supplied context." "Scores only. No edit.")
    (magic-check-preservation "D" "Preservation of specified properties" "Test each transformed candidate against the original." "Does not authorize a change.")
    (magic-resolve-aliases "GD" "Candidate names, exact occurrences and distributions" "Learn names → locate occurrences → decide their referents." "Absent or unverified pairs stop resolution.")
    (magic-supersedes "D" "Later originals and replacement probabilities" "Test each later candidate against the first statement." "Dates alone do not prove a change of position.")
    (magic-fulfils "D" "Fulfilment assessments" "Test actual performance against the first requirement." "A promise alone cannot establish completion.")
    (magic-independent "D" "Independence assessments" "Distinguish a separate observation from another occurrence." "Do not count unsigned or uncertain duplicates as corroboration.")
    (magic-exception-applies "D" "Applicability assessments" "Check the specific qualification against each candidate." "Topic overlap alone is insufficient.")
    (magic-needs-clarification "D" "Consequential questions" "Assess whether a distinction calls for human input." "No question is asked automatically.")
    (magic-ready-to-act "D" "Prerequisite assessments" "Compare the available evidence with the first source." "A score grants no permission.")
    (magic-check-implementation "GD" "Conditions, source pairs and findings" "Extract anchored conditions → check fulfilment and exceptions for all candidates." "No conditions skips the Decision.")
    (magic-trace-obligations "GD" "Requests and evidence relationships" "Extract commitments → check fulfilment, independence and readiness." "No verified request skips checking.")
    (magic-recover-decisions "GGD" "Voices, intentions and later observations" "Separate voices → use notes and originals to reconstruct intent → assess later evidence." "No later source means no comparison.")
    (magic-clarifying-question "GDG" "Question and two alternative continuations" "Propose missing options → assess need for human input → formulate a question." "Skip the question if no consequential distinction survives.")
    (magic-compress-audit "GGD" "Prose and per-condition checks" "Extract constraints → compress with them → reassess each on the draft." "No verified constraints stops generation.")
    (magic-recover-workspace "DG" "Original objects and proposed window roles" "Rank sources → propose a coherent layout." "Only an explicit writer changes windows.")
    (magic-group-changes "GDG" "Overlapping groups and a cited test proposal" "Propose categories → assess all memberships → design a test for a small group." "No selected group stops the test proposal.")
    (magic-fill-from-passages "D" "Exact original passages in the last span" "Assess each passage → act on a clear result or await human selection." "No plausible source leaves the target alone.")
    (magic-synthesize-passages "DG" "A new brief in the last span" "Assess → resolve ambiguity → synthesize and write." "No match skips generation and editing.")
    (magic-play-macro "D" "Original assessment, checked plan and committed spans"
     "Assess all spans → rehearse a trusted recorded edit on copies → commit once."
     "No selected spans skips the edit. The chosen command can make additional calls.")
    (magic-dispatch-macros "D" "Routes, exact before and after text and new objects"
     "Choose among the source buffer's named commands for each span → rehearse → commit."
     "Abstentions stay unchanged. Actions can have their own effects or inferences.")
    (magic-editorial-scan "D" "One role distribution and multiple predicates per passage"
     "Send one ordered document → retain independent lenses." "Changing lenses is local.")
    (magic-order-argument "DG" "Roles, original objects and suggested prerequisite edges"
     "Assess roles → generate logical dependencies → order locally." "A cycle stops reordering. No automatic edits.")
    (magic-agenda-reading "G" "Reading with checked citations or abstention"
     "Project selected entries → read evidence → resolve quotations."
     "Matching private reports can be reused when called with a directory.")
    (magic-transplant "D" "Original fragment, changed span and probabilities"
     "Choose among the sources → insert the captured Text at the final span." "Abstention skips the edit. The request includes up to 200 characters on each side.")
    (magic-transplant-adapted "DG" "Selected fragment, fitted Text and changed span"
     "Choose → supply one passage and both sides of the target → replace the final span." "A changed target stops the writer.")
    (magic-mark-files "D" "Dired marks"
     "Classify files together → mark matches." "No matches leaves the marks alone.")
    (magic-select-executor "D" "Executor ID and native choice"
     "Review a prepared invocation against trusted profiles." "Stop on none or uncertainty.")
    (magic-adaptive-call "DG" "Selected executor, generation and record"
     "Select an executor, then invoke the frozen request." "No selection means no generation.")
    (magic-sufficient "D" "Absolute adequacy judgment"
     "Check one anonymous candidate against the original." "Use a separate acceptance policy.")
    (magic-prefer "D" "Comparative judgment and local index"
     "Compare candidate texts without provider identities." "An abstention has no selected index.")
    (magic-route-multi "D" "Individual scores, selected indices and callback values"
     "Check one predicate per action." "No qualifying predicate invokes nothing.")
    (magic-route-tree "DD" "Family and leaf Decisions"
     "Choose a family and then one member." "Either level can abstain or defer.")
    (magic-find-omission "G" "One grounded original span or abstention"
     "Read the entire original and draft." "A null proposal does not certify coverage.")
    (magic-check-omissions "D" "Individual passage judgments"
     "Compare each source passage to the draft." "Reject ambiguous or missing quotations.")
    (magic-repair-loop "GD*" "Draft, completed steps and stop reason"
     "Propose a missing rule and verify it before appending." "Stop on rejection, duplicate, error or limit.")
    (magic-select-intervention "G" "A supplied intervention ID"
     "Choose one untried substitution." "Reject unknown IDs.")
    (magic-bisect-environment "G*" "Measured substitutions and stop reason"
     "Choose a local binding to test and observe the result." "Stop on a match, no candidates or limit.")
    (magic-mark-excerpt "G" "Activated region" "Locate the quote verbatim." "Reject unknown or ambiguous spans.")
    (magic-open-indirect "G" "Read-only indirect buffer" "Narrow to a source." "Abstain without a match.")
    (magic-store-selection "G" "Original text in a register" "Store in source order." "Protect occupied registers.")
    (magic-show-xrefs "G" "Native Xref results" "Map selected IDs back to locations." "Require live sources.")
    (magic-annotate-source "G" "Removable note" "Anchor a short note verbatim." "Reject unknown or ambiguous spans.")
    (magic-editor-checked "DGD" "Route, proposal and independent effect review"
     "Check the proposed effect against the request." "Only sufficiently supported effects run.")
    (magic-editor-act "DG" "Route, selected operation and actual effect"
     "Choose one of five editor actions and run only that Atom." "Stop on none, weak confidence or stale objects.")
    (magic-jump "D" "Selection and source visit"
     "Choose one original → visit its checked source." "Abstention leaves point in place.")
    (magic-tag-headings "D" "Tagged Org headings"
     "Classify headings together → add the requested tag." "Nonmatches and existing tags stay unchanged.")
    (magic-focus-hunks "D" "Magit hunk visibility"
     "Classify hunks together → show matches and fold the rest." "A stale hunk blocks the update.")
    (magic-highlight "D" "Assessment and overlays"
     "Assess passages → highlight qualifying rows." "No rows above the cutoff produces no highlights.")
    (magic-edit-in-place "G" "Changed span or abstention"
     "Generate an edit as JSON → verify the original span → replace it."
     "A null proposal, ambiguous match or stale span prevents replacement.")
    (magic-research-coverage "GD" "Coverage and gap distributions"
     "Generate requirements as JSON → judge coverage for each in a single group."
     "No checkable requirement skips the group.")
    (magic-research-next-reads "GDG" "Coverage and reading plan"
     "Generate requirements as JSON → judge coverage → propose readings as JSON."
     "No requirements skips assessment. No gaps skips planning. Nothing is fetched.")
    (magic-research-find "GG" "Local hits and cited answer"
     "Generate terms as JSON → search literal windows in Lisp → read excerpts as JSON."
     "No hits skips reading. The reader can abstain.")
    (magic-research-brief "GG" "Claims and cited paragraphs"
     "Generate claims as JSON → verify quotations → synthesize paragraphs as JSON."
     "No verified claims skips synthesis. Empty paragraphs mean abstention.")
    (magic-research-reconcile "GG" "Paired evidence and verdicts"
     "Generate paired claims as JSON → verify each pair → adjudicate retained pairs as JSON."
     "No verified pair skips adjudication. Rejected pairs remain separate.")
    (magic-research-audit "GG" "Assertion checks and citations"
     "Extract draft assertions as JSON → check each against the original sources as JSON."
     "No checkable assertion skips citation review.")
    (magic-audit-callers "DD" "Per-caller findings, sources and competing judgments"
     "Judge every caller → choose local acquisitions → Xref or supplied objects → construct new witness choices."
     "No sources skips the second Decision. Dynamic calls can escape Xref.")
    (magic-derive-audit "GDD" "Verifiable checks and caller findings"
     "Generate obligations → check quotations → assess all callers → acquire selected evidence → reconsider."
     "Missing anchors or sources can stop a branch. No tests run.")
    (magic-trace-callers "DG" "Callers, helpers and citations"
     "Find callers with Xref → assess them → optionally follow helpers → read selected code as JSON."
     "No accessible callers prevents assessment. No selection skips reading.")
    (magic-work-frontier "GG" "Ready items, blockers and cycles"
     "Extract tasks as JSON → propose dependencies as JSON → compute readiness."
     "No anchored tasks skips the dependency pass.")
    (magic-work-reconcile "GG" "Obligations and open items"
     "Extract obligations as JSON → find later updates as JSON → build a ledger."
     "No obligations skips matching. An absent update leaves an item open.")
    (magic-work-revise "GG" "Drafts with verified spans"
     "Select edit sites as JSON → request replacements as JSON → assemble drafts."
     "No sites or overlapping or protected spans prevent replacement.")
    (magic-work-translate "GG" "Translated drafts"
     "Select prose as JSON → translate by ID as JSON → preserve untouched regions."
     "No valid prose spans skips translation. Broken protections invalidate the draft.")
    (magic-work-resume "GG" "Brief and supporting passages"
     "Extract checkpoints as JSON → generate a JSON brief citing checkpoint IDs."
     "No verified checkpoints skips briefing.")
    (magic-investigate-code "G*" "Investigation and tool observations"
     "Generate a JSON turn → check and run a batch of local tools in order → repeat with observations."
     "Finish, invalid or repeated request, tool error, turn limit or tool budget."))
  "Entries are (NAME PATH RETURN FLOW STOP). Plus denotes independent requests.")

(defun magic-shelf-guide (entry)
  "Describe ENTRY's authored path.  Never infer one from a recorded reply."
  (let* ((name (plist-get entry :name))
         (atom (assq name magic-shelf-guide--atoms))
         (program (assq name magic-shelf-guide--programs))
         (format (nth 1 atom)))
    (cond
     (atom
      (list :path (if (eq format 'native) "D" "G") :format format
            :output (nth 2 atom)
            :flow (pcase format
                    ('prose "Generate ordinary prose or replacement Text.")
                    ('json "Generate Text requested as JSON. The caller must parse and check it.")
                    ('lisp "Generate Lisp source as Text. A separate consumer decides how to use it.")
                    ('native "Request native predicates, choices or scores. The Atom returns raw response Text."))
            :stop (or (nth 3 atom) "One reply ends the call.")))
     (program (list :path (nth 1 program) :parallel (eq name 'magic-dev-change-lens) :output (nth 2 program)
                    :flow (nth 3 program) :stop (nth 4 program)))
     (t (list :path "?" :output "Unclassified" :flow "Inspect the declaration or Lisp source."
              :stop "Not documented for this entry.")))))

(defun magic-shelf-guide-path (guide)
  "Display GUIDE's path without implying that conditional calls ran."
  (let ((path (plist-get guide :path)))
    (pcase path
      ("GDD" (if (plist-get guide :parallel) "G→(D + D)" "G→D→D"))
      ("G*" "G ↻")
      ("GD*" "(G→D) ↻")
      (_ (mapconcat #'char-to-string path "→")))))

(provide 'magic-shelf-guide)
;;; magic-shelf-guide.el ends here
