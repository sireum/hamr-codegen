# Robust parsers, Phase 5: AADL + GUMBO and the SysML adapter (plan)

Since the Phase 9 switch-over (2026-12-25, `RobustParsers-phase9-aadl-plan.md`) the robust AADL reader is the only one:
the old scanner (`ReportUtil.parseAadl`, with `ParsingUtil`), the selector (DA4), and the report's note are deleted, and
the old scanner's results are frozen as the parity baseline.

Requirements: `RobustParsers-requirements.md` §7.1 (AADL with GUMBO), §7.11 (SysML v2 adapter), §8 (integration,
step 6 for `parseAadl`), §10 (criteria), §11 (Phase 5: criteria 1–7 and 9 for AADL; 2 (AST-based), 4, 7, and 9 for the
SysML adapter). Inventory: `RobustParsers-phase0-gumbo-aadl-sysml-inventory.md` §B (AADL and GUMBO) and §C (SysML
GUMBO), with its corrections 7–15.

## Starting point

- **AADL today.** The reporter's only AADL reader is `ReportUtil.parseAadl`, a line scanner (inventory §B.4). Its one
  consumer, `MicrokitReporterPlugin` (the system report's component table), looks up each non-synthetic thread's
  package, its implementation and type by name, their positions, and their `GUMBO` subclause positions. It reads no
  `libraryAnnexes`. Positions are line-only, and links use only `uri#L<beginLine>`.
- **AADL corpus.** 334 `.aadl` files in the test resources (287 packages, 47 property sets), about 105 GUMBO annexes
  in 49 files, and the other annexes (RESOLUTE, AGREE, EMV2, …) whose bodies stay opaque. Constructs absent from the
  corpus (modes, calls, `+=>`, …) get synthetic fixtures (inventory correction 10).
- **An oracle exists.** 179 AIR instance models (`.slang/*_Instance.json`) were produced by OSATE from these models:
  components, features, connections, properties, and GUMBO clauses (`GumboAST`), each with OSATE's position. They are
  instance-level (only what the system instantiates), but every name and position in them is OSATE's.
- **SysML.** hamr/sysml parses SysML v2 into `SysmlAst.TopUnit` (with GUMBO as `GclSubclause`/`GclLib`), with the
  position conventions and acceptance gaps of inventory §C. 103 `.sysml` files, 35 with GUMBO, 79 annexes.
- **Module layout.** hamr-codegen does not depend on hamr/sysml; hamr/sysml's front end depends on
  hamr-codegen-shared. A SysML adapter that consumes `TopUnit` therefore cannot live in hamr-codegen.
- **Shared infrastructure** from Phases 1–4: `SourceText` (code points, lines, columns), `Span`, `Region`,
  `ParserLimits`, `CommentMeta` (markers, placeholders, edit-policy headers), `ChainIndex`/`SpanTree` lookups, and the
  GUMBO clause model of the Rust index (`GumboKind`, `GumboId`).

## Compatibility matrix (AADL, `parseAadl` → `Map[String, ModelPackageReport]`)

What the consumer reads, and what the projection from the new index must give (quirks: inventory §B.4).

| # | Value | Today | Projection |
|---|---|---|---|
| A1 | package name → `ModelPackageReport` | the name after `package ` on any line; one package per file, else an `assert` halts | Equal for files the old scanner handles; no halt |
| A2 | component name → `ModelComponentReport` (thread type and implementation, the consumer's lookups) | lower-case `system`/`thread`/`data` headers only | Equal names for those; components of every category and spelling added (C: allowed additions) |
| A3 | `ModelComponentReport.pos` | 1-based line, beginning one line before the header, ending at the `end <name>` line (first line *containing* it); columns, offset, length 0; uri relative to the report dir | Decision DA1 |
| A4 | `annexSubclauses("GUMBO")` | exact `annex GUMBO` only; ends at the next line containing `**};`, which can be a later non-GUMBO annex's | Decision DA2 |
| A5 | `libraryAnnexes` | one global accumulating map (the last library seen so far in walk order) | Not consumed: the projection gives each package its own libraries; listed, not compared |
| A6 | iteration order | `Map` insertion order from an unsorted walk | The consumer looks up by name only; not compared |

## Decisions for the owner

- **DA1 (positions, A3).** (a) The projection reproduces the old positions, line-only, computed from the index: the
  component's begin line is one line before its header, as today, and its end the `end` line. Reports stay as they
  are. (b) The projection corrects the begin line to the header's own line (a reviewed behavioral correction: every
  component link in the reports moves down one line; expected outputs change and need your review). Recommendation:
  (a) now, like DC1 for C; (b) can be proposed at the switch-over (Phase 9).
- **DA2 (GUMBO subclauses, A4).** (a) Reproduce the quirks (only exact `GUMBO`; the end at the next `**};` even if it
  is another annex's). (b) Corrections: annex names compared case-insensitively (`Gumbo` and `gumbo` occur), the end
  at the GUMBO annex's own `**};`. Recommendation: (b): no MicrokitTests model is affected by either quirk as far as
  the inventory shows, and the parity test would list every affected file by category; if a report changes, you
  review it first.
- **DA3 (oracle for criterion 2/4).** (a) The AIR instance models: compare every component, feature, connection,
  property owner, and GUMBO clause (id, kind, owner, expression span) that AIR has with the index, by name and line
  (AIR keeps OSATE's positions), and list what AIR lacks (uninstantiated classifiers) as unchecked by the oracle;
  fixtures cover those. (b) Run OSATE headless (phantom) over the models to dump its declaration AST: complete, but a
  heavy setup this environment does not have. Recommendation: (a).
- **DA4 (selector).** As D4 and DC3: `org.sireum.hamr.codegen.parsers.aadl` (or `HAMR_AADL_PARSER`), values `legacy`
  (default) and `robust`; the robust path adds a report note. **Deleted (Phase 9, 2026-12-25)** with the old reader
  and the note (`RobustParsers-phase9-aadl-plan.md`, DA7, DA8); a leftover setting is ignored.
- **DA5 (SysML adapter home).** (a) The GUMBO structure parser, with its host dialect as a parameter, in
  hamr-codegen-shared (the AADL parser uses it too); the SysML adapter (span normalization, the acceptance wrapper,
  the index) and its tests in hamr/sysml's front end; the lexer-error listener as a small change to hamr/sysml's
  `SysMLParser_Ext` (inventory §C.1). Commits in the hamr/sysml repository as well. (b) Keep everything in
  hamr-codegen by adding a hamr-codegen → hamr-sysml dependency (it would reverse today's direction and create a
  cycle). Recommendation: (a).

## Steps

0. **Inventory refresh:** recount the AADL and SysML corpora at the current revisions; pin `Gumbo.xtext` and the
   SysML grammar revisions the parsers follow.
1. **AADL lexer:** case-insensitive keywords with the original spelling kept, `--` comments, strings scanned before
   comments, `::` names and `.` implementation names, annex bodies `{** … **}` as raw spans; lossless tokens and trivia
   (criterion 6), markers through `CommentMeta`.
2. **AADL declarations and index:** packages (`public`/`private`, `with`, `renames`), property sets, every classifier
   category (multi-word ones included), `extends` with prototype bindings, `refined to`, feature group types (members,
   `extends`, `inverse of` at both levels), features, subcomponents (arrays), connections, flows, modes, calls,
   property associations (value spans opaque), annex subclauses and libraries; recovery to the next declaration or
   section; the §7.1 lookups with candidates.
3. **GUMBO structure parser (AADL dialect):** sections in order, `modifies`, `infoflow`, `cases`/`compute_cases`,
   `handle`, `monitor` with `alert`, compositions (properties, bindings, aliases, schema), state variables and
   `functions` names; every clause with kind, id and span, descriptor span, owner, and its payload; expressions as
   balanced token spans; GUMBO keywords contextual to the annex. The dialect (comments, keyword case) is a parameter.
4. **Position spot checks (criterion 7)** for AADL and GUMBO, including case-insensitivity, feature group types and
   `inverse of` (synthetic at type level), multi-line descriptors and descriptors containing `--`, and every clause kind.
   Codex review of steps 0–4.
5. **Recovery and limits (criteria 1, 3, 6, 9):** seeded fuzz, damage inside and outside the envelope, token grids,
   round trip with Unicode and NUL, nesting limits, scaling.
6. **Corpus and oracle (criteria 2, 4; DA3):** every `.aadl` file of the resources and of INSPECTA-models with zero
   errors and the regions counted; the AIR comparison.
7. **AADL integration (criterion 5; DA1, DA2, DA4):** the projection onto `ModelPackageReport` by the matrix, the
   selector and robust path, guarded lookups in the consumer (its `.get`s and `assert`), a parity test against
   `parseAadl` on the corpus with categories, MicrokitTests with both readers.
8. **SysML adapter (DA5):** the GUMBO parser's SysML dialect (`//` and `//* … */` comments, case-sensitive keywords,
   KerML expressions as opaque spans, the `library` keyword); span normalization (1-based columns, ends at the last
   token's end with a minimal SysML lexer, the conventions of inventory correction 13); the acceptance wrapper (a fresh
   reporter, lexer errors to the reporter, halts and exceptions to a diagnostic); the index and lookups; criterion 2 on
   the AST (files accepted, nodes indexed, annexes re-scanned, nodes without positions), 4, 7, and 9. Codex review of
   steps 5–8.
9. **Documentation of the limitations, the recorded run, and closing** as in Phase 4.

Exit criterion (§11): criteria 1–7 and 9 for AADL; 2 (AST-based), 4, 7, and 9 for the SysML adapter.

**Decided (owner, 2026-12-20):**
- DA1 (b): the projection's component positions begin at the header's own line (a reviewed correction: report links
  move down one line; expected outputs change only after the owner's review).
- DA2 (b): GUMBO annex names compared case-insensitively, a subclause ends at its own `**};`.
- DA3 (b) if possible: an oracle from OSATE's own declaration model, dumped by a standalone program on the installed
  OSATE's jars (Xtext standalone setup for AADL and GUMBO, no Eclipse workbench; kept in the review archive). If it
  cannot be made to work, the owner is asked before falling back to (a), the AIR instance models.
- DA4: the selector `org.sireum.hamr.codegen.parsers.aadl` / `HAMR_AADL_PARSER`, default `legacy`.
- DA5 (c): the SysML adapter in a separate small module of hamr/sysml (depending only on `hamr-sysml-parser` and
  `hamr-codegen-shared`, with its own tests), kept apart from the front end; the GUMBO structure parser in
  hamr-codegen-shared; the lexer-error listener in hamr/sysml's `SysMLParser_Ext`. The owner approves the hamr/sysml
  commits separately.

## Progress

- 2026-12-20: plan drafted; DA1–DA5 decided.
- **Step 0 (2026-12-20).** Corpus at the current revisions (test resources; INSPECTA-models is a directory there):
  334 `.aadl` files with 262 annexes (outside comments; 272 with the commented-out ones), GUMBO in 49 files; 112 `.sysml` files, 43 with GUMBO (the
  inventory had 103 and 35). **DA3 (b) is feasible:** a standalone program (`phase5-tools/osate-dump/` in the review
  archive) loads `.aadl` files with OSATE's own Xtext setup (`Aadl2StandaloneSetup`, no workbench) on the installed
  OSATE's jars and dumps each declaration with its node offset, length, and line; GUMBO annexes are parsed with
  `GumboStandaloneSetup` from their entry rules (`GumboSubclause`, `AnnexLibrary`). Versions: the installed OSATE core
  is the pinned 2.17.0; its GUMBO plugin (`1.2026.3261303`) predates the pin and lacks compositions, `monitor`, and
  the temporal operators, so the dump puts the local aadl-gumbo build (`~/devel/sireum/osate-plugin/aadl-gumbo`,
  grammar at `76a647a`, the revision the pin was taken to be built from; classes compiled after it) ahead of it. With
  it, `Isolette.aadl` (compositions) parses without errors. The HAMR osate plugin is not needed for parsing.
- **Step 1 (2026-12-20, uncommitted).** `AadlLexer` (shared, `parsers/aadl`): identifiers with their spelling and a
  case-folded `lower`, numbers (separators, fractions, exponents, based numerals), strings scanned before comments
  (multi-line, `\` escapes), `--` comments, annex bodies `{** … **}` as one raw token, the AADL punctuators, unknown
  characters reported as trivia; markers through `CommentMeta`. All 334 corpus files lex without an error and
  round-trip exactly (138,445 tokens, 262 annex bodies).
- **Step 2, first pass (2026-12-20, uncommitted).** `AadlIndex` (symbols with name, case-folded name, name,
  declaration, and header spans, owner, section, category, classifier, `extends`, `inverse of`, `refined to`, detail
  text, opaque value spans; case-insensitive lookups `packageNamed`, `component`, `implementation`,
  `featureGroupType`, `features`, `feature`, `subcomponents`, `connections`, `properties`, `annex`, `symbolAt`) and
  `AadlSyntax` (packages, property sets, every classifier category, all sections, inline property lists, call
  sequences, modes and transitions, annex subclauses and libraries; recovery to `;`, a section keyword, or `end`; no
  recursion but call sequences; linear). Over the 334 corpus files: 287 packages, 47 property sets, 1,701 component
  types, 1,383 implementations, 17 feature group types, 3,115 features, 1,999 subcomponents, 2,392 connections, 354
  flows, 3,126 property associations, 219 annex subclauses and 43 libraries, in 0.7 s; one file reports an error,
  `CmasiLineSearchTaskService.aadl`, whose package ends with another package's name (`end CmasiLineSearchTask_Pkg;`),
  to be checked against OSATE.
- **Step 3, first pass (2026-12-20, uncommitted).** `GumboLexer` and `GumboSyntax` (shared, `parsers/gumbo`), with
  the host dialect as a parameter (AADL: `--` comments, keywords in any case; SysML: `//` and `//* … */` comments, a
  plain `/* */` an error, case-sensitive keywords, `'…'` names). Every section in the grammar's order (out of order or
  repeated: reported), every clause kind with its id and id span, descriptor span, owner, and payload (predicate
  spans; a case's optional assume and its guarantee; infoflow endpoints; an alert's guarantee and port; a property's
  parents and `abstract`; bindings with their points; aliases with their paths; the schema as text; `modifies`
  lists; state variables with their types; functions with signatures, contracts (`reads`, `assume`, `modifies`,
  `guarantee`) and bodies); contextual keywords; recovery to `;` or the next clause or section; no recursion. The AADL
  index reads every annex named GUMBO in any case (`gumbo`, `gumboOf`, `gumboClause(owner, id)`). Corpus: every GUMBO
  annex parses without an error; 219 sections, 239 functions, 43 state variables, 34 invariants, 75 assumes, 315
  guarantees, 113 cases, 12 handlers, 10 infoflows, 8 alerts, 25 `modifies`, 3 compositions with their 40 aliases, 3
  schemas, 25 properties, and 58 bindings, matching the inventory's counts (descriptor counts within 2–3 of its regex
  estimates).
- **Step 4 (2026-12-20, uncommitted).** `AadlParserUnitTest` (5 fixtures): the lexer (case, strings before comments,
  raw annex bodies, based numerals, lossless with Unicode and NUL); every declaration kind with its spans and payload
  (`with`, `renames`, feature group types with `inverse of` at type level, synthetic, and at feature level, every
  category including multi-word ones, features of every kind with inline properties, flows, calls, `extends` with
  prototype bindings, arrays, `->` and `<->` connections, end-to-end flows, modes and transitions, `+=>` and `in modes`,
  property types, definitions, and constants, annexes in any case), the case-insensitive lookups, `symbolAt`, a
  classifier's header line (DA1), and a GUMBO keyword (`on`) as an AADL identifier; GUMBO in the AADL dialect (every
  section and clause kind, ids and spans, a multi-line descriptor containing `--`, payloads, ids in any case) and the
  SysML dialect (comments, the plain `/* */` error, case-sensitive keywords, unrestricted names and KerML expressions
  opaque, `library`); recovery (an `Error` item and the items after it, a classifier missing its `end`, a damaged GUMBO
  clause). Fixes from them: a unit start counts only first on its line (`in data port` inside an item is no classifier
  start), and a property's `in modes` tail is not a `modes` section. A mismatched `end` name is a warning, as in OSATE
  (its grammar accepts it; its validator flags it): the corpus now has no error. Type check clean; the class passes
  under proyek.
- **Step 5 (2026-12-20, uncommitted).** `AadlParserRecoveryTest` (8 tests): a seeded fuzz of 1,200 mutations
  (truncations, deletions, and insertions of AADL and GUMBO tokens, `{**`, `**}`, quotes, NUL, a BOM, Unicode) over 60
  corpus files: no crash, and the AADL tokens and every GUMBO annex body stay lossless; damage after the `:` of a
  member item (garbage, a stray `)`, an extra `]`, an unclosed `(`, 3,000-deep nesting, an equal-length edit) in 60
  files: reported, and every other declaration and GUMBO clause kept exactly with its spans shifted; a classifier
  missing its `end T;` in 56 files: reported, uncertain, everything else exact; an unterminated string or annex body
  in 60 files (outside the envelope): ends, lossless, reported, what precedes intact, nothing later exact, the
  classifier uncertain; the round trip with a BOM, CRLF, NUL, and Unicode; token grids over a file with every
  declaration kind (564 edits) and a GUMBO subclause with every clause kind (408 edits), each token deleted or replaced
  by `!`, with the declarations or clauses away from the edit kept exactly (the excuses, by the envelope, in the
  test's `excused` and `gumboExcused`); and linear time (16,000 against 2,000: ratios 7.5 to 9.8, linear 8) on deep
  value parentheses (closed and not), nested property lists, deep GUMBO expressions (closed and not), long feature
  lists (sound and damaged), many classifiers, and many GUMBO clauses, with a 200,000-deep value parsed without
  recursion. Fixes from them: the second `end` of `end to end flow` no longer ends the classifier; the `end T;` of a
  classifier whose header was damaged is reported and skipped instead of closing the package; an unclosed property list
  `{` stops at the next `name :` item line, and its owner's `;` is not then looked for; and checks the parser lacked,
  each a unit fixture: `public` or `private` in a package, a connection's kind and `source -> destination`, a flow's
  `flow source|sink|path` and features or path, a mode transition's `source -[ … ]-> destination` (garbage after a
  mode's `:` read as a transition before), and the schema grammar (`;` between elements, `,` between a split's two or
  more `sequence` branches, reserved `split`, `sequence`, `label`; one error per schema). Corpus: still no error.
  `AadlParserUnitTest` 8/8 and `AadlParserRecoveryTest` 8/8 under proyek; type check clean.
- **Step 6 (2026-12-21, uncommitted).** DA3 (b) worked: the oracle is OSATE's own declaration model, with no fallback
  to AIR.
  - **The oracle** (`phase5-tools/` in the review archive): `OsateDecls` dumps OSATE 2.17's Xtext model of each file
    (syntax errors only, not linking ones), with every GUMBO annex parsed by the GUMBO grammar at `76a647a`.
    `oracle5.py` compares it with the index:
    - declarations: recall and precision by kind, case-folded name, and owner chain; begin (so the line, DA1), end,
      and name offsets;
    - GUMBO clauses by kind and id: begin, end, id offset, predicate spans (a case's anonymous assume and guarantee
      included), descriptor spans.

    Two extent conventions are checked exactly: a `T.i` name, and `modifies` through its `;`. A recovery region in a
    file without an error is a failure. Its `selftest` requires each kind of wrong record to fail. `fixtures5.py`
    writes agreement fixtures (keywords, identifiers, `renames`, flow paths, the recovery test's grids) that OSATE and
    the index must accept or reject alike.
  - **The recorded run** (`recorded-run-2026-12-21`): no difference.
    - Test resources: 334 files; 16,260 declarations and 1,238 GUMBO clauses in 105 annexes, 52,006 position checks.
    - External: 558 files from CASE, AGREE, gumbo-case-studies, gumbox-case-studies, HAMR-Examples, hamr-tutorials,
      the OSATE examples, and OSATE's plugin jars (the predeclared property sets, the EMV2 and Behavior Annex
      libraries, HAMR's sets); 19,912 declarations and 291 clauses, 58,558 checks. Five files of an older GUMBO
      grammar are rejected by both.
    - Fixtures: 232 files, each accepted or rejected as expected by both (36 compared in full, every declaration kind
      included).
  - **What the oracle found the parser accepting, now reported:**
    - `renames` of any shape (now the four forms of `Aadl2.xtext`);
    - paths with the wrong number of elements: a flow source's or sink's implementation takes an odd number, a flow
      path's two or an odd number from three, an end to end flow an odd number from three;
    - GUMBO keywords as ids in the AADL dialect (any case, so `f` and `t`; seven come from the `Properties.xtext`
      rules GUMBO uses; each one, and no other, is checked against OSATE);
    - AADL keywords as names (76, checked the same way);
    - identifiers OSATE's `ID` rejects (`_x`, `x_`, `x__y`, non-ASCII).

    Also fixed: a well-formed `renames P::all;` recorded a recovery region; the doc of `AadlSymbol` (property
    associations in a member's `{ … }` list are owned by the member, not an opaque span). The test fixtures that
    OSATE rejected were corrected (`f` as a function name, a `renames` and an end to end flow in the grid). Known
    difference: a file may hold several units (the standard allows it; OSATE reads one).
  - **`AadlParserCorpusTest`** (5 tests): every corpus without an error but the five known defects, reported on
    exactly their lines; manifests (tokens parsed 92.75% in the resources, the rest opaque property values and non-GUMBO
    annex bodies; declarations and GUMBO clauses by kind) and inventories; the benchmark under proyek (the resources
    in a median of 391 ms on one thread, reads included; on the 114 of 115 models the old scanner reads, 672 ms against
    its 2,110 ms; the largest file 5 ms; a generated 10,847-line file 91 ms against the one-second target; lookups
    0.2–2.3 µs); linear scaling (8 times the input, 7.9 times the time). `AadlParserUnitTest` gains a step 6 test.
    Under proyek: `AadlParserUnitTest` 9/9, `AadlParserRecoveryTest` 8/8 (580 AADL grid edits), and
    `AadlParserCorpusTest` 5/5; type check clean.
- **Step 7 (2026-12-21, uncommitted).** AADL integration (criterion 5; DA1, DA2, DA4).
  - `AadlLegacyProjection` (reporting package): the indexes of a workspace's `.aadl` files onto `ReportUtil.ModelReport`
    by the matrix:
    - every package of every file (A1, several per file allowed), and every classifier of every category with
      feature group types (A2), by name as written;
    - a classifier's position by lines only, from its header's own line (DA1 (b)) to its `end T;` line (A3);
    - a subclause named `GUMBO` in any case, to its own `**};` line (DA2 (b), A4);
    - each package's own GUMBO library (A5).

    A package declared in several files, a classifier declared twice (any case), and a classifier with two GUMBO
    subclauses are ambiguous and left out; what recovery touched is marked uncertain. `ModelReport` and the new fields
    of `ModelPackageReport` and `ModelComponentReport` carry these; the old scanner fills them empty.
  - The selector (DA4): `org.sireum.hamr.codegen.parsers.aadl=legacy|robust`, else `HAMR_AADL_PARSER`, default
    `legacy`, an unknown value a warning and the old reader (`Parsers.parseAadlModel`). The robust path reads the files
    the old scanner walks, passes syntax errors on as warnings, leaves out a file it cannot read (with a warning), and
    notes the reader once per run. The old scanner now runs guarded: its halt (a file with two packages) is a warning
    and no links, not a crash of codegen.
  - The consumer (`MicrokitReporterPlugin.genReadme`): its `.get`s and its `assert` (a GUMBO subclause on both a thread
    implementation and its type) are guarded lookups (`ReportLookup.aadlPackage`, `aadlClassifier`, `aadlSubclause`). A
    missing or ambiguous artifact gives a warning and its name without a link; an uncertain one gives a warning and keeps
    its link; with two subclauses the implementation's is linked.
  - `AadlReporterParityTest` (4 tests) compares the old scanner and the projection on 114 resource model directories
    (the old scanner halts on the 115th):
    - equal: 1,732 classifiers, one line later (DA1) with the same end; 51 GUMBO subclauses.
    - the rest in categories, each checked against the source:
      - DA2: 8 subclauses named `gumbo`, and 1 that the old scanner ended at a later annex's `**};`;
      - A2: 701 classifiers the old scanner does not read (other categories, `thread group`, other spellings);
      - 17 packages declared in several files of `BaseBehaviorTest/gumbo`, which holds several models (ambiguous);
      - two faults of the old scanner: 4 one-line `system X end X;` declarations that it read on to the next
        `end X…` line, and the 4 implementations it thereby swallowed.

    Differential fixtures (LF, CRLF, a later annex, `gumbo`, other categories, one-line classifiers, two files, a
    classifier twice) each give exactly their categories. Negative tests (a moved end, a dropped subclause or
    classifier, an earlier GUMBO end) are differences. A selector test covers legacy, robust, an unknown value, the
    old scanner's halt, and a damaged classifier reported as uncertain.
  - End to end: MicrokitTests 39/39 (4 ignored) with each reader; the 58 reports of each run are kept
    (`phase5-tools/reports-legacy-vs-robust/` in the review archive). 22 are identical. The 18 JSON reports differ only
    by the robust reader's note. The 18 READMEs differ only in 130 classifier links one line later (DA1); the 12 GUMBO
    subclause links are unchanged. No tracked file was changed by the runs. Type check clean.
- **Step 8 (2026-12-22, uncommitted).** The SysML adapter (DA5 (c), §7.11), in hamr/sysml.
  - Module `hamr-sysml-adapter` (`hamr/sysml/adapter`, package `org.sireum.hamr.sysml.adapter`, not published),
    depending only on `hamr-sysml-parser` and `hamr-codegen-shared`.
  - Acceptance (`SysmlFrontEnd`, `SysmlAdapter.parse`):
    - the front end runs with a fresh reporter, and its lexer's errors are reported;
    - a file is accepted only if the front end reports no error, the AST builder's errors included;
    - a halt, an exception, or a stack overflow becomes an error and no index.

    The lexer errors use `SysMLParser_Ext.parseHL`/`parseSKL` with `reportLexErrors`, a new opt-in path. `parse`,
    `parseH` and `parseSK` keep their behaviour: their lexer still prints errors and drops the character.
  - `SysmlLexer`: a minimal lexer of the pinned grammar (`SysMLv2.g4` at `6320233`), used only to find where tokens end
    and where the `/*{` … `}*/` annex delimiters are. It follows ANTLR's longest match and its edge cases (`/**/` is no
    comment, `//` before a newline takes the next line, one character skipped per error).
  - `SysmlIndex`:
    - **Declarations:** packages, part, port, connection, attribute, interface, allocation, enumeration and metadata
      definitions, and part, port, connection, attribute, item, reference and allocation usages. Each has its name,
      qualified name, name span, whole span, owner, a usage's direction and type, and GUMBO subclauses and libraries.
    - **Span normalization:** the front end gives a context from its first token's start to its last token's start
      (0-based columns, a one-token context of length 0) and a terminal exactly. The two differ in the end column, so
      a context is extended through its last token and a terminal is kept. A position whose line and column disagree
      with its offset, or that does not start or end at a token, is an anomaly and its declaration is uncertain.
    - **GUMBO:** each annex is found between the delimiters around the front end's subclause or library position,
      which excludes them, and its body is re-read by `GumboSyntax` in the SysML dialect.
    - **Lookups:** as AADL's (`named`, `owned`, `qualified`, `definition`, `usages`/`usage`, `annexes`, `gumboOf`,
      `gumboClause`, `symbolAt`); names compare as written.
  - `SysmlAdapterCorpusTest` (criteria 2, 4, 9):
    - **Codegen test resources:** 111 of the 112 `.sysml` files are accepted and indexed: 5,831 declarations, 6,139
      AST nodes (0 without a position), 101 GUMBO annexes (10 libraries) with 1,188 clauses, 0 anomalies, 0 lexical or
      GUMBO errors. The 112th, `AGREE-SysMLv2/agree-in-language-comment/Integer_Toy.sysml` (an AGREE example no test
      reads), is rejected by hamr/sysml's parser. It is listed as excluded, and the test fails if it is ever accepted.
    - **Criterion 4 against the front end's own GUMBO AST:** each annex's re-scan holds exactly the AST's clauses (kind,
      id, owner). All 839 compared clauses span what the AST's normalized position spans, except that the AST's 127
      functions end before their `;` (`ruleFuncSpec: ruleSlangDefDef ';'`). All 390 descriptors are equal.
    - **hamr/sysml's own test resources (reported only):** 267 of 319 accepted, with 0 anomalies and 0 GUMBO errors.
      The 52 rejected are OMG examples beyond the subset hamr/sysml reads; 7 of them crash its builder (5 NPEs, 2 halts),
      and the guard turns each into a diagnostic.
    - **Speed:** on the corpus (17,038 lines) the adapter takes a median 70 ms against the front end's 443 ms. On
      generated files of 2,500 to 20,000 lines it stays at 7.3–7.6 µs per line (10,000 lines: 76 ms). A qualified
      definition plus a GUMBO clause in it takes 5.5 µs to look up.
  - `SysmlAdapterUnitTest` (7 tests, criterion 7):
    - **Spans:** each indexed kind, ending at its last token, with 1-based columns and code-point offsets (an emoji
      before them).
    - **GUMBO:** the annex delimiters and every clause kind in the SysML dialect: a multi-line descriptor, a case, a
      handler, an alert, case-sensitive ids, a library, and infoflow endpoints read by the GUMBO parser alone.
    - **Normalization:** contexts, a one-token context, a terminal, and both anomalies.
    - **The lexer's edge cases;** CRLF.
    - **Acceptance:** an empty subclause (the builder throws), a back-tick (a lexer error the default front end only
      prints), a block comment in an annex, an unterminated `//*`, `rep`, truncation, all diagnostics.
    - **A seeded fuzz of 600 mutations:** no exception escapes. All 178 mutated files the front end accepts normalize
      completely, with no error from the adapter's lexer.
  - **Front-end bug found, not fixed (hamr/sysml, owner's call; fixed after the p5b review, below):** `SysMLAstBuilder.visitInfoFlowClause` matches the
    clause's tokens from its `:` on, with no case for `:`, `from`, `(`, `,` or `)`. Every SysML `infoflow` is therefore
    a `MatchError`, which is why the SysML corpus has none. The unit test records it as rejected and fails once it is
    fixed.
  - hamr/sysml's `TestParser` (432/432) and `TestFrontEnd_SysMLv2_models` (6/6) pass with the `SysMLParser_Ext`
    change. No tracked file was changed by the runs. Type check clean.

## Review of steps 0–4 (p5a, a Claude subagent: Codex was out of credits)

Brief, snapshot, and review: `review-p5a-*` in the review archive. 19 findings (4 P1, 8 P2, 7 P3), all fixed
(2026-12-20), each with a fixture in `AadlParserUnitTest` (now 7):

1. An unclosed `(` or `[` in a property value or GUMBO expression ran to the end of the file: `(`, `[`, and `{` are
   counted apart; a value ends at a `;` outside `[ … ]`, an expression at a `;` outside `{ … }`, and an unclosed bracket
   is reported where a `;` or a boundary first on its line shows it.
2. A truncated file reported nothing: a package, property set, or classifier missing its `end` at the end of the file,
   and a composition, schema, or property missing its `}`, are reported and uncertain.
3. Recovery skipped the boundary where the damage showed: it is counted from the item's first token, so a section
   keyword, `end`, or clause keyword where the damage shows is kept; a missing `;` no longer makes `flows` or `end` a
   classifier.
4. `gumboClause` returned alerts (named by the guarantee they refer to): it returns clauses named by their own id;
   alerts, handlers, and bindings have their own lookups.
5. Property lists after mode transitions and call sequences are read.
6. Feature prototypes `[in|out] feature` are read.
7. Subcomponents: prototype bindings, arrays of any dimension, element implementations.
8. A classifier header not first on its line is read in a package (only recovery inside a classifier uses the line).
9. A GUMBO section keyword ends an expression only first on its line and not after `.` or `::` (`Phase.Initialize`).
10. Schema elements are indexed: `SchemaLabel` and `SchemaRef` clauses with their nesting.
11. An unterminated annex keeps its body to the end of the file and is uncertain, with every GUMBO clause read in it.
12. The fixtures pin the name and whole spans of every declaration kind, GUMBO clauses through the AADL index in file
   coordinates, duplicates as candidates, and every recovery counterexample with its diagnostic.
13. Function contracts are kept (`refs`). 14. Alias path spans are the path's tokens. 15. A `with`'s symbols span the
   whole clause through `;`. 16. Names are the tokens' texts (`T . i` is `T.i`). 17. A damaged mode or call sequence
   is uncertain, with no `Error` beside it. 18. An item after an annex subclause or properties is reported. 19.
   Strings in single quotes; the SysML `library` keyword checked both ways; named arguments for calls with more than
   three.

Corpus after the fixes: the 334 files parse with no error; the same clause counts, and the 3 schemas' 1 label and 15
references. Type check clean; `AadlParserUnitTest` 7/7 under proyek.

## Codex review of steps 5–8 (p5b)

Brief, snapshot, and review: `codex-p5b-*` in the review archive. 11 findings (2 P1, 9 P2); the owner had all of them
fixed, and the `infoflow` crash in hamr/sysml's builder as well (2026-12-23):

1. **P1, the README crashed on a qualified package name:** `genReadme` asserted a classifier path of two segments.
   `ReportUtil.splitClassifier` takes the package as every segment but the last (`P::Q::T.i` is `P::Q` and `T.i`); a
   path without a package is a warning and no link. `AadlReporterParityTest` projects a `package P::Q` and finds its
   classifiers and subclause through `ReportLookup`.
2. **P1, a feature lost after a damaged property list:** recovery stopped at the next feature's line, then the
   property tail scanner read on through it. The tail now ends at a section keyword, a unit start, or an item's line
   (`AadlSyntax.propertyAssociation`); a unit test pins the two errors, the damaged feature uncertain, and the next one
   exact.
3. **The SysML GUMBO dialect disagreed with the front end's lexer:** a `//` note before a line feed takes the next
   line (the grammar's `RULE_SL_NOTE`), an unrestricted name may span lines, and SysML names follow `RULE_ID` (`_`
   anywhere, ASCII letters only).
4. **A `:` inside an unrestricted name split a qualified name:** `SysmlIndex.lastSegment` splits at the last `::`
   outside `'…'`, skipping `\` escapes.
5. **GUMBO in an import's or alias's annotations was not indexed:** it is now, owned by the declaration holding the
   import or alias; enumeration values' bodies are walked too.
6. **`normalize` could certify a wrong span for a `mergePos` position** (its end coordinates are its second part's):
   the span is decided by the end coordinates alone. They are a terminal's last character, the single-token form, or
   a context's last-token start, else the position is an anomaly ("ends inside a token", "neither its last
   character nor the start of its last token").
7. **The parity test's allowed categories trusted the projection:** each `~` category, and the DA1 one, now holds only
   when the source confirms it:
   - a classifier position's first line holds its header and its last line is the first `end <name>;` from there;
   - a GUMBO subclause's first lines hold `annex gumbo {**` (the header may span lines) and its last is the first `**}`
     from there, within the classifier;
   - an ambiguity has several declarations in the source.

   Negative mutations on each category's own fixture must each turn into a difference: a GUMBO end moved to its begin
   line, a subclause moved or put in another file, a classifier one line off, and false ambiguity of a package, a
   classifier, and a subclause.
8. **The GUMBO recovery grid excused every sibling in the edited section:** an owner that merely holds the edit keeps
   its other clauses; only its span and uncertainty are excused. The narrower grid then showed two parts of the
   envelope the blanket rule had hidden, now explicit rules:
   - an alias group keyword (`components`, `ports`, `state`) re-reads the aliases after it;
   - a schema's structure (braces, `;`, `,`, `split`, `sequence`) regroups its elements and the composition's later
     clauses.

   A negative test drops an unaffected sibling (`cg` after an edit inside `ca`) and requires the grid to fail.
9. **The OSATE oracle did not compare GUMBO ownership:** each annex's owners and library flag, and each clause's
   section (where it lies) and named owners (handler, case, composition, property), are compared. The self-test adds
   clause re-owned, annex re-owned (package, classifier), and library flipped; it catches all 24 kinds of wrong record.
10. **The SysML criterion-4 cross-check left out predicates, payloads, and hosts** (`SysmlGumboCrossCheck`, shared by
    the unit and corpus tests). It now compares:
    - each annex's host and kind, and each clause's span, descriptor, predicates, and infoflow endpoints;
    - the `modifies` expressions per owner, and the schema elements per composition.

    The front end positions expressions imprecisely. The re-scan's span must first be an expression by the source alone
    (token boundaries, balanced brackets, followed by `;` or `,`). Then the AST's span must normalize and lie within
    it, and the text outside it must be one of these constructs; any other difference fails:
    - the parentheses at its ends left out (`(a) & (b)` is at `a) & (b`);
    - a leading unary minus left out;
    - a feature chain's head left out (`ra#(0).g == x` at `g == x`);
    - an `if` positioned at an operand, or with no position;
    - an R2U2 temporal expression positioned at its operator's keyword (`Globally[0,3] e`, `a Release[0,5] b`; the
      pinned grammar's ten operators, followed by `[`).

    On the codegen corpus 511 predicates are equal. 140 lie within the re-scan's: 115 by parentheses, 12 temporal,
    6 minus, 3 chain heads, 3 `if` operands, and 1 `if` without a position. `modifies` is 50 equal and 2 by parentheses.
    Unit tests check each construct, the refusals (an operand dropped, a span past the re-scan's, a re-scan span the
    source contradicts), and a tampered index (annex host, kind, a predicate cut or dropped).
11. **The oracle assumed `T.i` had no trivia around the `.`:** the implementation's name offset is the source token after
    the `.`, and only when the type's name is the identifier at the index's offset. Five `implname` fixtures
    (`T . i`, `T. i`, `T .i`, comments) are added; the previous oracle fails each of them.

- **The `infoflow` crash (hamr/sysml):** `SysMLAstBuilder.visitInfoFlowClause` has a default case for the tokens
  around the endpoints. The adapter's fixture has its infoflow back, and an infoflow is accepted.

Checks after the fixes:
- **SysML adapter:** `SysmlAdapterUnitTest` 10/10; `SysmlAdapterCorpusTest` 3/3 (111 of 112 accepted, 923 clauses
  compared, 101 annex hosts equal, speed unchanged: median 69 ms against the front end's 368 ms).
- **AADL:** `AadlParserUnitTest` 9/9, `AadlParserRecoveryTest` 8/8 (580 AADL and 408 GUMBO grid cases),
  `AadlParserCorpusTest` 5/5, `AadlReporterParityTest` 6/6.
- **End to end:** MicrokitTests 39/39 (4 ignored) with each reader; the 18 READMEs differ only in the same 130
  classifier links one line later (DA1) as at step 7. hamr/sysml's `TestParser` 432/432 and
  `TestFrontEnd_SysMLv2_models` 6/6 with the builder fix. No tracked file was changed by the runs.
- **OSATE oracle** (`phase5-tools/oracle/recorded-run-2026-12-23`): 0 failures on the test resources (334 files, 1,343
  owner checks), the external corpus (558 compared, 5 rejected by both, 330 owner checks), and 237 agreement fixtures
  (41 compared, 196 rejected by both, every expectation met).

## Codex verification of the p5b fixes (p5c)

Brief, snapshot, and review: `codex-p5c-*` in the review archive. Of the 11 p5b findings, 1–5 and 9 are fixed in
general; 6, 7, 8, 10, and 11 were partial. 8 new findings (all P2), all fixed (2026-12-23):

1. **A well-delimited but wrong predicate could pass** (a minus dropped where the front end's folded literal is
   positioned, a span from the clause's start, one through the next clause). Each predicate's extent now comes from its
   clause's delimiters alone (`SysmlGumboCrossCheck.clauseExprs`):
   - `… : e ;` after the first `:` at bracket depth 0, through the token before the clause's last `;`;
   - `case … : (assume e1 ;)? guarantee e2 ;`;
   - `modifies e1, …, en ;`, split at the commas at depth 0.

   For a clause with a position the clause is the AST's normalized span; for `modifies`, the re-scan's, checked to
   start with `modifies` and hold no `;` at depth 0. The re-scan's expressions must be those exactly, before the AST's
   positions are compared with them.
2. **`normalize` rejected a merged position ending in an unrestricted name that spans lines:** `toPosOptT`'s end for
   such a name, its first line and start column plus its length less one, is now recognized for the last token ending
   at the span's end, alone or copied by `mergePos`. This is a production fix, covered by a unit case and a
   front-end-generated predicate.
3. **An A2 classifier's GUMBO subclause could vanish:** the projection must have as many subclauses as the source has
   headers in the classifier (one: projected; several: ambiguous; none: none).
4. **The parity test's source checks read comments, and limited headers to four lines:** they read each line's code,
   its `--` comment (outside strings) left out. An annex header runs over any number of lines to its `{**`, and its
   end is the first `**}` after that `{**` (raw text: an annex body has no comments). The new `a2_gumbo` fixture has a
   comment holding `end pr;` and a header split by comments, with three mutations.
5. **The GUMBO grid's composition rules were broader than the envelope:**
   - a separator between an owner's elements (`;`, `,` in a schema) excuses only the elements on both sides of it;
   - schema structure means braces and group keywords only;
   - an owner's header ends at its first `{`;
   - `components`, the default alias group, excuses only the first alias after it.

   The grid fixture has a second component alias. Two negative tests drop the later property after a lost schema
   separator, and the second alias after a lost `components`.
6. **The oracle accepted an implementation's name offset at OSATE's `i`:** it now always checks it by the source (the
   type's token at the index's offset, the segment after the `.` at OSATE's), even where the two agree. The self-test
   adds that mutation and catches all 25 kinds.
7. **The SysML annex's own qualified name was not compared:** each annex's qualified name and name (`<host>::GUMBO`)
   are, and its host is matched by position (the AST host's normalized span is the owner's span) as well as by name.
8. **Schema elements were compared as strings only:** each element's span is the AST's normalized position, and its
   name and reference spans hold its names in the source.

Checks after the fixes:
- **SysML adapter:** `SysmlAdapterUnitTest` 11/11, with a test of tampered predicates, annex name, and schema spans.
  `SysmlAdapterCorpusTest` 3/3: all 651 predicates and 52 `modifies` expressions are what their clauses' delimiters
  give; 101 annex hosts equal by name and position, 101 qualified names; 35 schema element spans equal.
- **AADL:** `AadlParserRecoveryTest` 8/8 (420 GUMBO grid cases), `AadlReporterParityTest` 6/6. No AADL or GUMBO
  parser code changed.
- **Type check** clean.
- **OSATE oracle** (the recorded run replaced in `phase5-tools/oracle/recorded-run-2026-12-23`): 0 failures on the
  test resources and the external corpus (their robust dumps byte-identical to the p5b run's) and on the 237
  agreement fixtures (41 compared: 177 declarations, 66 GUMBO clauses, 80 owner checks); the self-test passes.

## Step 9: limitations and the recorded run (2026-12-23)

### Limitations: AADL and GUMBO

What the parser does not do, and how each case shows in the index (`AadlSyntax`'s and `GumboSyntax`'s Scaladoc state
the same envelope):

- **No name resolution.** Names are read as written, with no linking: classifier references, `extends`, feature and
  connection endpoints, property names and `applies to` paths are text. A reference to something that does not exist is
  not an error. Duplicates are kept as candidates (§4), and the projection reports a package declared in several files,
  or a classifier declared twice, as ambiguous.
- **Opaque bodies.**
  - Property values are opaque spans: 9,870 of the test resources' 10,027 opaque tokens.
  - Annex bodies other than GUMBO are opaque (RESOLUTE, AGREE, EMV2, ACL, BLESS, ASSERTION, EMV2X, BLESSX,
    GUMBODRAFT in the resources; `behavior_specification` in OSATE's plugins).
  - GUMBO expressions are balanced, opaque token spans: neither their operators nor their types are checked.
- **More permissive than OSATE in one place.** A file may hold several packages and property sets (the standard allows
  it; OSATE reads one). A GUMBO section out of order or repeated is reported as an error and still read. Everything
  else the oracle tests is accepted or rejected as OSATE does: the keyword sets as names, identifiers, the four forms of
  `renames`, and flow path lengths (agreement fixtures, 196 rejected by both).
- **Recovery envelope.**
  - A damaged item is skipped to its `;` (outside the brackets it opened), or to the next section keyword, `end`, or
    classifier start, counted from its first token, so the boundary where the damage shows is kept.
  - A damaged property tail ends at a section keyword, a unit start, or an item's line (p5b #2).
  - An unclosed `(`, `[`, or `{` is reported where it cannot go on.
  - A classifier, package, or property set missing its `end` is uncertain, ended by the next one or the end of the
    file.
  - Lexical damage (an unterminated string or annex body) runs to the end of the file, and what it cuts short is
    uncertain.
  - In GUMBO, a damaged clause is skipped to its `;`, or to the next section or clause keyword where a clause can
    start, and kept as an `Error` clause. A composition, schema, or property missing its `}` is uncertain, and lexical
    damage in an annex runs to the annex's end. A composition alias group keyword re-reads the aliases after it, and
    damage to a schema's structure regroups its elements and the composition's later clauses (the grid's envelope, p5b
    #8 and p5c #5).
- **The legacy projection** (`AadlLegacyProjection`) gives the old scanner's report model (lines only, no columns),
  with the decided differences DA1 and DA2 and the categories of the compatibility matrix. The default reader stays
  `legacy` (DA4) until Phase 9's switch-over.

### Limitations: the SysML adapter (§7.11)

- **The front end decides acceptance.** A file the front end rejects (a parse error, an AST builder error, a crash,
  which the guard turns into a diagnostic) has no index. The adapter has no recovery and no lossless token stream of
  its own, so it is exempt from criteria 1, 3, and 6.
  - Codegen corpus: 1 of 112 files rejected (`Integer_Toy.sysml`, an AGREE example).
  - hamr/sysml's own resources: 52 of 319 rejected, OMG examples beyond the subset the front end reads.
- **What is indexed:** packages; part, port, connection, attribute, interface, allocation, and enumeration
  definitions (and metadata definitions once the front end builds them: its `visitMetadataDefinition` is never called,
  so a `metadata def` is dropped before the adapter sees it); part, port, connection, attribute, item, reference, and allocation usages; GUMBO subclauses and
  libraries. Comments, documentation, textual representations, imports, aliases, and metadata placeholders are counted, not
  indexed (308 in
  the codegen corpus). A node without a front-end position is counted and not indexed: 0 in the codegen corpus, 31 in
  hamr/sysml's resources.
- **Positions come from the front end, normalized:**
  - each span ends at its last token's end, with 1-based columns and code-point offsets;
  - a position that does not fit one of the front end's three forms is an anomaly, its declaration uncertain (0 in
    either corpus).
  - GUMBO spans come from the re-scan and are exact. The front end's own expression positions are imprecise (they
    leave out parentheses, a leading minus, a feature chain's head; an `if` or temporal expression sits at a part). The
    cross-check counts those cases, and the index never uses them.
- **GUMBO in the SysML dialect** is read as in AADL, with the dialect's comments, case-sensitive keywords and names,
  and KerML expressions as opaque spans.
- **Names compare as written** (SysML is case-sensitive). Qualified names join declared names with `::`, an
  unrestricted name with its quotes.
- **Not wired into codegen.** The adapter is a separate hamr/sysml module (DA5 (c)); no consumer reads it yet.

### The recorded run

Runs per class in clones of one compiled core (`out/p5c-core`), each with its own temp folder (`--java -Xmx6g`), on an
Apple M3 Max under other sessions' load (load average 10 to 15), `testmodes` empty, `HAMR_REGEN_EXPECTED` unset.
Revisions: codegen `bdd25fd2`, test `21fbd38d`, hamr/sysml `dfc2e5d`, plus the p5c fixes (uncommitted).

The test resources held another session's untracked model at the time (`models/CodeGenTest_Base/trigger-data`, one
`.aadl` file). It is counted below (335 files, 116 models); the oracle's list predates it (334).

| Criterion | AADL and GUMBO |
|---|---|
| 1 No crash | Every corpus file parses without a crash; the seeded fuzz runs 1,200 mutations of 60 files with no crash and nothing lossy (`AadlParserRecoveryTest`) |
| 2 Coverage | AADL layer (an annex body is one token). Test resources: 335 files, 138,332 tokens, 0 errors; 16,287 declarations, 1,238 GUMBO clauses; 7.25% of tokens opaque (property values 9,870, non-GUMBO annex bodies 157), none uncertain or recovered. External (CASE, AGREE, gumbo- and gumbox-case-studies, HAMR-Examples, hamr-tutorials): 451 files, 0 errors outside the 5 known HAMR-Examples files in an older GUMBO grammar; 5.97% opaque. OSATE's plugin examples: 112 files, 0 errors; 5.19% opaque. GUMBO layer (each annex's own tokens, Codex p5d #7): test resources 28,573 tokens, 31.48% parsed, 68.52% opaque (the expressions: predicates, function bodies, `modifies` lists), none uncertain or recovered; external 5,320 tokens, 68.55% opaque, 213 recovered (4.00%) and 6 uncertain, in the 5 known-defect files, the only ones with errors |
| 2 Oracle (DA3) | OSATE's own model of every file: 334 resource and 558 external files compared, 0 failures (`phase5-tools/oracle/recorded-run-2026-12-23`, self-test 25 of 25 kinds caught) |
| 3 Recovery | Inside the envelope: 360 cases with 0 failures; missing `end`: 56; outside it: 120; AADL grid: 580 cases; GUMBO grid: 420 cases; all 0 failures, with negative tests for unaffected siblings |
| 4 GUMBO | Every clause of every annex against OSATE's: kind, id, owner chain, begin, end, id offset, predicates, descriptor (the oracle); and GUMBO parity of the projection (below) |
| 5 Parity | 115 of 116 models the old scanner reads: 1,738 classifiers equal but for DA1, 51 GUMBO subclauses equal; every other difference in a category the source confirms (A2 703, DA2 9, ambiguous 17, the old scanner's one-line quirks 8). MicrokitTests 39/39 (4 ignored) with each reader; the 18 READMEs differ only in 130 links one line later (DA1) |
| 6 Round trip | The tokens and trivia reproduce the input exactly, GUMBO annex bodies tiling too: each of the fuzz's 1,200 mutations of 60 corpus files; every damage case inside the envelope (360), missing `end` (56), and outside it (120); every AADL (580) and GUMBO (420) grid edit (the last three groups since p5d #8); and the round-trip fixtures (Unicode, NUL, a BOM, CRLF, unterminated strings and annex bodies, EOF trivia), whose UTF-8 also re-encodes byte for byte (`AadlParserRecoveryTest`) |
| 7 Positions | `AadlParserUnitTest` 9 fixture groups: every declaration kind, case-insensitivity, feature group types and `inverse of`, multi-line descriptors with `--`, every GUMBO clause kind with `alert` and bindings |
| 9 Speed | Below |

| Criterion | SysML adapter |
|---|---|
| 2 Coverage (on the AST) | Codegen corpus: 111 of 112 files accepted; 6,139 AST nodes met, 0 without a position; 5,831 declarations; 101 GUMBO annexes (10 libraries) re-scanned, 1,188 clauses; 0 anomalies, 0 lexical or GUMBO errors. hamr/sysml's resources (reported): 267 of 319 accepted, 4,584 declarations, 55 annexes |
| 4 GUMBO | Against the front end's GUMBO AST: 923 clauses by kind, id, and owner, each span equal (127 functions but for their `;`); 463 descriptors; 651 predicates and 52 `modifies` expressions exactly what their clauses' delimiters give, the AST's positions within them as the front end puts them; 101 annex hosts by name and position, 101 qualified names; 35 schema elements and their spans |
| 7 Positions | `SysmlAdapterUnitTest` 12 tests: the name and item spans of every indexed kind the front end builds (p5d #6), normalization (every form and anomaly), every GUMBO clause kind, the cross-check's refusals and tampered indexes, the lexer's edge cases, CRLF, acceptance, a 600-mutation fuzz |
| 9 Speed | Below |

**Speed (criterion 9).** Medians of timed rounds after warm-up, on one thread.

| Measure | Result |
|---|---|
| AADL test resources (335 files, 2.3 MB, with reads) | 309 ms: lexing, parsing, index, GUMBO |
| The 305 files of the models the old scanner reads | New 268 ms, old scanner 1,973 ms |
| Largest AADL file (`PCA_Operation.aadl`, 816 lines) | 5 ms |
| Generated 10,847-line AADL file | 87 ms, against the one-second target |
| AADL scaling (×8 input; linear 8) | 8.3 on the corpus file, 6.5 to 9.7 on nine generated shapes |
| AADL lookups (477 declarations) | `component` 1.8 µs, `features` 289 ns, `properties` 236 ns, `symbolAt` 224 ns, `gumboClause` 1.0 µs |
| SysML adapter, codegen corpus (111 files, 17,038 lines) | 80 ms, against the front end's 410 ms |
| SysML adapter, largest file (`Regulate.sysml`, 801 lines) | 2.3 ms |
| SysML adapter, generated 2,499 to 20,003 lines | 7.1 to 7.4 µs per line (10,003 lines: 71 ms); largest over smallest per line 1.01 |
| SysML lookups (a qualified definition, then a GUMBO clause in it) | 3.8 µs a pair |

Runs (`p8/rec` in the session scratchpad):
- `AadlParserUnitTest` 9/9, `AadlParserRecoveryTest` 8/8, `AadlParserCorpusTest` 5/5, `AadlReporterParityTest` 6/6;
- `SysmlAdapterUnitTest` 11/11 (12/12 after the p5d fixes), `SysmlAdapterCorpusTest` 3/3;
- MicrokitTests with each reader 39/39 (4 ignored).

No tracked file was changed by the runs.

After the p5d fixes (tests, the oracle, and this text only; no production code), the classes they touch ran again on a
new core with the same results but the added checks: `AadlParserUnitTest` 9/9, `AadlParserRecoveryTest` 8/8,
`AadlParserCorpusTest` 5/5 (with the GUMBO layer above), `AadlReporterParityTest` 6/6, `SysmlAdapterUnitTest` 12/12,
`SysmlAdapterCorpusTest` 3/3; the oracle as in its recorded run (238 fixtures).

Phase 5's exit criterion (§11) is met: criteria 1–7 and 9 for AADL, and 2 (on the AST), 4, 7, and 9 for the SysML
adapter, from this recorded run, with the limitations above. Four reviews (p5a by a Claude subagent; p5b, p5c, and p5d
by Codex) had all their findings fixed (p5d below).

## Codex verification of the p5c fixes and step 9 (p5d)

Brief, snapshot, and review: `codex-p5d-*` in the review archive. Of the 8 p5c findings, 1, 2, and 7 are fixed in
general; 3–6 and 8 were partial. 8 new findings (all P2), all fixed (2026-12-23):

1. **An inline GUMBO header was not counted**, so its subclause could vanish.
2. **The parity test's source checks read strings.**

   Both are fixed by reading the files' tokens (`AadlLexer`, tied to OSATE by the oracle) instead of lines:
   - a classifier header is its category words and its name at a declaration boundary (after `;`, `public`,
     `private`, or the file's start), and its end the first `end <name> ;` after it;
   - a GUMBO subclause is `annex gumbo` and its body token, at any column;
   - an ambiguity is counted by headers;
   - strings, comments, and annex bodies are single tokens or trivia.

   New fixtures cover a string holding `end pr;` and an inline subclause, each with a mutation.
3. **A lost schema `}` excused the next property:** the parser stops a schema at `property` or `abstract`, closed or
   not. So a lost closer excuses the composition's clauses only up to there, and no "next clause after a closer";
   a lost opener still excuses the rest (its extra `}` closes the composition early). A negative test drops the
   property after the schema's `}` is lost.
4. **The oracle accepted an implementation offset at its type's name in a comment:** the index's offset must be the
   type's token in the implementation's header. A sixth `implname` fixture puts a comment holding the type's name, and
   the self-test mutation puts the offset at a later occurrence of it; 26 kinds caught.
5. **Schema element names and references were checked by text only:** they are now derived from the element's own
   tokens (`label l`, `c`, `c @ l`) and compared exactly. New mutations move the name to the same name elsewhere and
   drop the references.
6. **Position spot checks were missing for most indexed SysML kinds:** a new unit test pins the name and item spans
   of every other kind. A `metadata def` is not built by the front end at all (`visitMetadataDefinition` is never
   called), which the test records and the limitations now say.
7. **Coverage counted AADL tokens only:** the corpus test reports the GUMBO layer too (step 9's table).
8. **The round-trip row claimed more than was run:** the damage cases and both grids now check it, as the row says.

Runs after the fixes: see step 9 (the classes they touch, on a new core; the oracle's recorded run). No tracked file
was changed by the runs.

**Phase 5 is closed** (2026-12-23). That covers every step (0–9), four reviews (p5a, p5b, p5c, p5d) with all their
findings fixed, the documented limitations, and the recorded run of step 9 as amended by the p5d section. The default
AADL reader stays the old scanner (`HAMR_AADL_PARSER=legacy`) until Phase 9's switch-over; the SysML adapter waits for
a consumer.

