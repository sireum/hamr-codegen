# Robust parsers, Phase 3: Rust integration (plan and compatibility matrix)

Status (2026-12-19): **Phase 3 is done**: criteria 5 and 7 for Rust are met, the Codex review is fixed, and the work is committed (codegen `8b0962d5`, test `8b2fc688`). The old reader stayed the default until Phase 9: since the Rust switch-over (2026-12-23, `RobustParsers-phase9-rust-plan.md`), the robust reader is the only one; the old scanner, the selector (D4), and the report's note are deleted, and the old scanner's results are frozen as the parity baseline. Nothing in Phase 3 is implemented. The compatibility matrix
below must be reviewed and its open decisions settled before any adapter or reporter code is written
(requirements §8 step 2, §11).

Requirements: `RobustParsers-requirements.md` §8 (integration), §10 criteria 5 (parity) and 7 (position spot checks),
§5.4 (GUMBO ids and the legacy clause `Position`), §5.5 (lookups). Phase 2 delivered the index that this phase connects
(`RobustParsers-phase2-plan.md`).

## Scope

Phase 3 connects the new Rust/Verus index to the one consumer of the old Rust scanner, the Microkit reporter:
- `MicrokitReporterPlugin` (`jvm/src/main/scala/org/sireum/hamr/codegen/microkit/plugins/reporting/`), which reads four
  generated files per Rust thread through `Parsers.parseRust` and the legacy `RustContainers.RustFile`;
- through it, `ReportUtil` (the GUMBOX lookups by name) and `AttestationReporterPlugin` (positions taken from the
  reporter's `GumboReport`), and the outputs `reporting/codegen_report_{aadl,sysml}.json` and
  `codegen_readme_{aadl,sysml}.md`, of which 24 expected reports and 22 READMEs are under `jvm/src/test/results`.

The C side of the same reporter (`Parsers.parseC`, `CFile.getMethgod`, `CFile.getField`) is Phase 4; its rows are listed
at the end only so that the reporter's guarded-lookup policy covers it. MSD and AADL (`parseMSD`, `ReportUtil.parseAadl`)
are later phases with matrices of their own (§8 step 6).

## The files and what is read from them

Per Rust thread `T` (periodic only; the reporter halts on sporadic handlers and type invariants today):

| File | Old call | `userModifable` | Read |
|---|---|---|---|
| `crates/T/src/bridge/extern_c_api.rs` | `parseRust(…, F)` | F | `functions` (`unsafe_get_p`/`unsafe_put_p`), `externs` (asserted to be exactly 1) and its `methods` |
| `crates/T/src/bridge/T_api.rs` | `parseRust(…, F)` | F | `getImplH` for `T_Application_Api<API: T_Get_Api>` and `<API: T_Put_Api>` and their `methods`; `traits` `T_Get_Api`/`T_Put_Api` and their `methods` (`unverified_*`); GUMBO clauses of `get_p` (ensures) and `put_p` (requires) |
| `crates/T/src/component/T_app.rs` | `parseRust(…, T)` | T (clauses only inside markers) | `structs(T)` and its `fields`; `getImpl(T)` and its `methods` (`initialize`, `timeTriggered`, `handle*`) with their GUMBO clauses; top-level `functions` (GUMBO library functions) |
| `crates/T/src/bridge/T_GUMBOX.rs` (if present) | `parseRust(…, F)` | F | every top-level function, name to position |

A parse failure of any of them today suspends the whole report (`suspendReporting`): `tryParse` turns the old parser's
errors into warnings and returns `None`.

## Legacy semantics that the matrix refers to

From `RustParser.scala` (the authority while both parsers exist, §5.4):
- **Items seen.** Only items outside function bodies and outside `mod` blocks: bodies are skipped by brace balancing,
  and a `mod` is not recognized. Top-level `fn`, `struct`, `impl`, `trait`, `extern`, and `const`; functions and
  constants directly in an `impl`, `trait`, or `extern` block are its `methods`/`constants`.
- **Names.** An impl is named by the first name after `impl` and its generics: `impl Tr for S` is `Tr`; `impl<API:
  B> N<API>` is `N` with `GenericParam(API, B)` (one parameter only). `extern` reads up to the next `{` as an extern
  block, so `extern "C" fn f() {` and `extern crate c;` also count (the Phase 1 parity test met 1,008 such items in the
  corpus).
- **Maps.** `functions`, `traits`, `structs` are `HashSMap`s and `methods`, `fields`, `constants` are Slang `Map`s: a
  repeated name keeps its first place in iteration order and takes the last value.
- **Fields.** Only lines starting with `pub` inside a struct (`pub x: T`, `pub ghost x: T`); other fields are not
  recorded. Position: from `pub` up to before the next `,` or newline.
- **Positions.** A function: from its first qualifier among `pub`, `open`, `spec`, `const`, `exec` (not `proof`,
  `unsafe`, `pub(crate)`'s parenthesis, or attributes) through its body. A struct, impl, trait, or extern block: from
  its keyword (a struct's `pub` is dropped once it closes) to its closing brace. Positions drift after some skipped
  constructs (`TODO.md`, "positions drift after skipped constructs": 829 of 51,120 functions in the corpus).
- **GUMBO clauses.** `// assume|guarantee|case <id>` comments in a function's contract, before its body; in
  `userModifable` files only inside `// BEGIN MARKER`/`// END MARKER`. The id is the rest of the line, untrimmed (a CRLF
  file keeps `\r`). Synthetic ids (`AADL_Requirement`, `Monitor_Requirement`) are recorded like others. The clause
  position is the defective one of §5.4: it begins at the id comment, its offset is the comment line's end, and its end
  is found by scanning to the next `,`, `/`, `ensures`, or `{` at any depth.
- `#[verus_spec(…)]` contracts are not read at all.

## Compatibility matrix (Rust)

Rule column: **Equal** = the projection must give exactly today's value for every file the old parser accepts.
**Corrected** = may differ where the old value is a defect, as listed. **Decide** = an open decision for the owner
(next section). Every lookup in the "Guard" column becomes a guarded lookup (§8 step 3; policy below).

| # | Reporter use | Value | Rule | New source | Guard (today) |
|---|---|---|---|---|---|
| 1 | `structs.get(T)` (`MicrokitReporterPlugin.scala:283`) | the component struct | Equal membership; position **Decide (D1)** | top-level `idx.structs` named `T` | `.get` → missing/ambiguous |
| 2 | `componentAppStruct.fields.get(s.name).pos` (:369), GUMBO state variables | each state variable's field | Equal names for `pub` fields; non-`pub` fields become visible (Corrected: the old scanner drops them); position **D1** | `idx.fields(T)`: one candidate expected | `.get` |
| 3 | `getImpl(T)` (:284) | the inherent impl of `T` | Equal | `idx.getImpl(T, None(), None())` | `.get` |
| 4 | `componentAppImpl.methods` (:373, :380, :459) | `initialize`, `timeTriggered`, `handle*`: entry points and their order | Equal names and iteration order (first place, last value); position **D1** | methods of #3 in source order, the legacy collapse applied for the report map | `.get` |
| 5 | `functions` of `T_app.rs` (:285, :411) | GUMBO library functions by name | Equal for top-level functions; functions in `mod`s or bodies stay out (Equal, by path) | `idx.fnsByPath(id)` at the top level | already an error on a miss |
| 6 | `getImplH(GenericParam("API", "T_Get_Api"), "T_Application_Api")` and `_Put_Api` (:298, :300) | the API impls | Equal | `idx.getImpl("T_Application_Api<API>", None(), Some("API: T_Get_Api"))` | `.get` at :337/:345 and :433/:438 |
| 7 | `rustImpl.methods.get("get_p"/"put_p")` (:308) | Rust/Verus API per port | Equal; position **D1** | methods of #6 | `.get` |
| 8 | `traits.get("T_Get_Api")`, `methods.get("unverified_get_p")` (:314, :340, :345) | unverified interface per port | Equal; position **D1** | `idx.traits` by name, its methods | `.get` |
| 9 | `functions.get("unsafe_get_p")` of `extern_c_api.rs` (:320) | Rust/C interface per port | Equal; position **D1** | top-level `fnsByPath` | `.get` |
| 10 | `externs.size == 1` and `externs(0).methods.get("get_p")` (:326, :327) | the C extern per port | Equal on generated files (one `extern "C" {` block); the old count of `extern "C" fn`/`extern crate` as blocks is Corrected | `ExternBlock` items and their functions | `assert`, `.get` |
| 11 | `init.ensures.gumboClauses` (:374) | `initializeReport`: every id in `initialize`'s `ensures`, in order | Equal ids and order after trimming, synthetic ids included as today; the untrimmed `\r` of CRLF files Corrected; position **D2** | entries of `ensures` of #4 `initialize` with `gumboOpt`, inside markers | `ensures.get` |
| 12 | `timeTriggered.getAssumeClausePos(id)`, `getGuaranteeClausePos(id)` for compute assumes, guarantees, cases (:389, :393, :397) | the clause of each compute id | Equal membership; position **D2** | `idx.gumboClauses(path, id)` narrowed to `requires`/`ensures` | `halt` |
| 13 | `getApiImpl.methods.get("get_p").getGuaranteeClausePos(assume id)`, `putApiImpl … getAssumeClausePos(guarantee id)` (:433, :438) | integration clauses, in `T_api.rs` (all clauses, no markers) | Equal; position **D2** | as #12 on the API impl's methods | `.get`, `halt` |
| 14 | `g.functions` of `T_GUMBOX.rs` (:352) | `gumboxMethods`: every top-level function name to position, in order | Equal names and order (first place, last value); position **D1** | top-level functions in source order | none (whole map) |
| 15 | `gumboxMethods.get("I_Assm_p" / "I_Guar_p" / "initialize_<id>" / "compute_spec_<id>_assume" / "_guarantee" / "compute_case_<id>" / <GUMBO function>)` (`ReportUtil.scala:247, 280, 298, 323, 347, 363, 379`) | GUMBOX function per GUMBO element, **by name** | Equal (names come from #14); doc-comment ids (`gumboDocOwners`) are available but not required | #14 | `.get` |
| 16 | `gumboReport.methodsReport`, `stateReport`, `initializeReport`, `computeReport` (`AttestationReporterPlugin.scala:120, 154, 243, 272, 298`) | positions passed on | follow #2, #5, #11, #12 | — | `.get` |
| 17 | parse failure → `suspendReporting` (:126) | whole report suspended | **Decide (D3)** | recovered index with diagnostics | — |
| 18 | `#[verus_spec(…)]` contracts | not read today | Corrected: read (32 corpus files have attribute-form ids the old scanner misses; Phase 0 spike) | Phase 2 index | — |
| 19 | GUMBO clause ids after an entry that ends in white space before its comma (`x > 0 ,`) | the old scanner runs on past the comma and swallows the next id comment (§5.4) | Corrected: every id is recorded (found by the Codex review's fixture; the corpus has none) | Phase 2 index | — |

Nothing else of `RustFile` is used by any consumer: `RustFn.visibility`, `isConst`, `isOpen`, `kind`, `RustConst`, and
the `constants` maps are built but never read. The projection may leave them as today or fill them from the index;
they are not compared.

## Decisions for the owner

- **D1. Item positions (functions, structs, impls, traits, extern blocks, fields).** These go to the JSON reports and
  the README links (`#L<beginLine>`), and the expected reports under `jvm/src/test/results` hold all six numbers
  (begin/end line and column, offset, length). Options:
  - (a) *Legacy extent from native spans:* the projection uses the old extent convention (a function from its first
    `pub`/`open`/`spec`/`const`/`exec` through its body; containers from their keyword to the closing brace; fields
    from `pub` to before the `,`), computed from the index, so the drift of `TODO.md` disappears and nothing else moves.
    Expected reports change only where the old scanner drifted.
  - (b) *Native spans:* item spans as the index has them (attributes and doc comments excluded, all qualifiers
    included, the closing brace included). Every position in every expected report changes; one owner-reviewed
    regeneration.
  - **Recommendation: (a)** for Phase 3: the diff the owner reviews is then exactly the drift corrections, which the
    parity test can list one by one. Moving to native spans can be a separate, later decision.
  - **Decided (owner, 2026-12-19): (a).**
- **D2. GUMBO clause positions.** The legacy clause `Position` is defective (§5.4: its offset is the end of the id
  comment's line, and its end stops at a `/` or a comma at any depth). The index keeps both the id comment's span and the
  entry's span. Options:
  - (a) *Reproduce the legacy position exactly* (begin at the id comment, the old end rule), so clause positions in the
    reports do not change;
  - (b) *Corrected:* begin line/column at the id comment as today (the README link is unchanged), end at the entry's
    real end, offset and length from that span; the JSON changes for every clause.
  - (c) *Entry span only* (from the expression, without the comment).
  - **Recommendation: (b)**: it keeps what a reader sees (the link line) and fixes what is wrong; (a) would mean
    re-implementing a scanner bug on top of the new index, which §8 allows but does not favor.
  - **Decided (owner, 2026-12-19): (b).**
- **D3. Parse errors.** Today any error suspends the whole report. With a recovered index (§8 step 5), options:
  - (a) keep suspending when the new parser reports an error in any of the four files;
  - (b) report from the recovered index, with a warning per file and per damaged region, and the guarded lookups
    marking each artifact that is missing, uncertain, or ambiguous;
  - **Recommendation: (b)**, as §8 step 5 asks; uncertain items (`RustItem.uncertain`, `RustDerived.uncertain`) are
    reported as uncertain, never as exact.
  - **Decided (owner, 2026-12-19): (b).**
- **D4. Selector.** One switch per consumer (§8 step 4), for the tests that run the reporter both ways, the owner's
  trial runs, and rollback after the default changes; it is deleted with the old reader (Phase 9). Options were a system
  property, an environment variable, a codegen CLI option (generated into codegen's options and from there into the
  OSATE form, the SysML tooling, and the MCP schema, and an interface change to remove later), or one structured property
  for all consumers.
  - **Decided (owner, 2026-12-19):** the system property `org.sireum.hamr.codegen.parsers.rust=legacy|robust`, read in
    `Parsers_Ext.parseRust`, with the environment variable `HAMR_RUST_PARSER` as a fallback (so that runs through the
    native `sireum` and OSATE's child JVM need no launcher change); the property wins when both are set; an unknown value
    gives a warning and the old reader. The default is `legacy`. The report's tool section records which parser produced
    it. Later consumers get their own property (`…parsers.c`, `…parsers.aadl`, `…parsers.msd`).
  - **Deleted (Phase 9, 2026-12-23)** with the old reader and the note (`RobustParsers-phase9-rust-plan.md`, DR2, DR3);
    a leftover setting is ignored.

## Guarded-lookup policy (§8 step 3)

For every lookup marked in the matrix:
- *Missing:* a warning naming the artifact (for example `struct T` or `T::initialize`) and the file; the link is
  omitted from the report; reporting continues.
- *Ambiguous* (several candidates, e.g. `cfg`-gated alternatives; `fields` and `getImpl` return candidates): a warning
  listing the candidates' positions; the link is omitted; the reporter does not pick one.
- *Uncertain* (the candidate or its derived record is uncertain after damage): the link is kept and marked uncertain
  in the report, with a warning. Whether the JSON schema gets an `uncertain` flag or the warning alone suffices is part
  of D3.
- The `assert` on the extern count and the halting `getAssumeClausePos`/`getGuaranteeClausePos` become guarded lookups
  on both paths (old and new), so the old path's behavior changes only where it would have halted.

## Steps

1. **This matrix, reviewed** (D1–D4 settled). No code before that.
2. **Differential fixtures and a parity harness.** For every file in the corpus (the 6,826 `.rs` files of the Phase 0
   corpus, which include the four reporter files of every Rust test model) on which the old parser succeeds: run both,
   project the new index, and compare every value of rows 1–15 by the rule settled in the matrix. Differences are
   classified (allowed by a row, or a failure). Fixtures pin the §5.4 cases (LF and CRLF, nested commas, division,
   `if/else`, whitespace before a delimiter, a clause outside a marker in an `_app.rs`), drifting positions, duplicate
   names, `pub` and non-`pub` fields, `extern` forms.
3. **The adapter** (JVM module, §2): `RustLegacyProjection.project(idx: RustIndex, f, rootDir, userModifable):
   RustFile` producing today's containers by the settled rules, and keeping the index beside it for the guarded
   lookups (`Parsers.parseRust` returns both on the new path).
4. **Guarded lookups** in `MicrokitReporterPlugin` and `ReportUtil` per the policy, on both paths; tests for missing,
   ambiguous, and uncertain artifacts.
5. **`tryParse` for the new parser** (§8 step 5): I/O failures as today; syntax errors as diagnostics with the
   recovered index (D3).
6. **The selector** (D4), default `legacy`.
7. **Parity and reporter tests (criterion 5):** the harness of step 2 over the corpus; the reporter's existing tests
   (the 24 expected reports and 22 READMEs) pass on the legacy path unchanged, and on the robust path with only the matrix-allowed
   differences, which the owner reviews before any expected output is updated.
8. **Position spot checks (criterion 7) for Rust:** unit tests pin name, item, and body spans for a representative item
   of every indexed kind (fields, parameters, locals, shadowing, destructuring, duplicate impl methods). Much of this
   exists from Phases 1 and 2; the step audits it against the criterion's list and fills gaps.
9. Reviews (Codex, or a fresh Claude), fixes, recorded run, commit with the owner's approval.

Exit criterion (§11): criteria 5 and 7 for Rust. Switching the default and deleting the old reader is Phase 9, after the
frozen oracle baseline (§8 step 8).

## Progress

- **Steps 2 and 3, first run (2026-12-19).** `RustLegacyProjection` projects the index onto `RustContainers.RustFile` by
  the matrix (D1, D2); a harness runs the old scanner and the projection on all 6,826 corpus files and compares every
  item, name, map order, field, function, clause id, and position. On the 6,395 files the old scanner accepts (it rejects
  431), everything is equal or in an allowed category:

  | Equal | Count |
  |---|---|
  | function positions | 50,212 |
  | field positions | 5,442 |
  | impl, struct, trait, extern block, constant positions | 4,587; 1,890; 1,360; 726; 1,768 |
  | clause begin and end (offset and length corrected, D2) | 643 |
  | item lists, method maps, `functions` maps, field orders | all files but the categories below |

  | Allowed difference (matrix row) | Count |
  |---|---|
  | `extern "C" fn` or `extern crate` read as an extern block by the old scanner (10) | 337 files |
  | the old scanner leaves a struct without braces unfinished, end `0:0` (D1) | 686 structs |
  | old position drifted after a skipped construct (D1); the new one is on the item's declaration | 495 functions, 13 constants |
  | the old scanner ends an item at a `;` inside it (`[u8; N]` in a signature or type) | 16 functions, 41 constants |
  | an extern block started at an earlier `extern crate` | 7 |
  | non-`pub` fields now visible (2) | 98 structs |
  | clause end corrected (D2) | 61 clauses |
  | attribute-form contract now read (18) | 78 clause lists |
  | a marker form the old scanner does not know (`// BEGIN COMPUTE ENSURES`) | 1 clause list |

  The old scanner's conventions reproduced from the index: a function begins at its first `pub` (not `pub(`), `open`,
  `spec`, `const`, or `exec`, a container at its keyword; the end line and column are those of the closing `}` or `;`
  and the length stops before it; a field runs from `pub` to the first `,` or line end after its name, with a length one
  short; a synthetic id comment yields one clause (its first entry).

- **Steps 3–6, written (2026-12-19), type-checked, not yet compiled or run in the module.** `RustLegacyProjection`
  (with `projectReport`: the keys of uncertain and ambiguous artifacts, `RustContainers.RustReportFile`); the selector in
  `Parsers_Ext.parseRust` (D4) and the robust path, which uses the recovered index and passes syntax errors on as
  warnings (D3); `ReportLookup` (the guarded-lookup policy) used for every Rust lookup in `MicrokitReporterPlugin` and
  for the GUMBOX and integration links in `ReportUtil.generateGumboReport`, which shows an empty cell for an artifact
  not found. How the report records the reader (owner, 2026-12-19): no new `ToolReport` field (it would change the JSON of
  every report now and again when the selector is deleted); the robust path adds one warning per run naming the
  parser; and the warnings raised while reporting (artifacts not linked, the reader in use) are refreshed into the tool
  report at the end, which was made before the sources were read (only the console had them). `RustReporterParityTest` runs the harness
  as a test (it passes when compiled outside the module).

- **Steps 5–7 run in the module (2026-12-19, `--out out-parsers`).** `RustReporterParityTest` passes in the module. The
  reporter's outputs (`codegen_report_*.json`, `codegen_readme_*.md`, the attestation reports) have no expected copies:
  `CodegenTest` compares the generated sources and asserts only that the reporter did not suspend and codegen had no
  error. `MicrokitTests` (39 models, 4 ignored as before) passes with both readers; the 61 report files of the legacy run
  were kept and compared with the robust run's (`phase3-tools/reports-legacy-vs-robust/`): 48 are identical, every README
  among them. The 13 others differ only in
  - GUMBO clause positions (D2), 214 entries (compute assumes, guarantees, and cases; initialize; integration; and the
    same clauses in the attestation reports): begin line and column unchanged, offset and length now from the id comment
    to the clause's end, and in 16 of them the end itself later, where the old scanner had stopped early;
  - the parser note, one warning per report.
  No function, struct, field, impl, or trait position differs in these generated files.

- **Step 8 (2026-12-19).** The existing Rust tests checked spans against each other (the `sigs` comparison) or pinned a
  few names and bodies; criterion 7 asks for pinned spans of every kind. A new unit test pins, for one source with every
  item kind the index has (use, extern crate, const with an attribute and a doc comment, static, type alias, struct with
  named and tuple fields, enum with unit, tuple, and struct variants, union, trait with a method, impl with two methods
  named alike, module, `macro_rules!`, macro call, extern block, `spec` and `proof` functions, broadcast group and use,
  `assume_specification`, `global` layout), the item, name, and body spans; fields and variants; parameters, among them a
  destructured one; and the bindings with line and column (two shadowing `let x`, a destructuring `let (a, b)`, a
  `let … else`). A second source pins the comment metadata: an edit-policy header, keyword and positional marker pairs,
  a placeholder, and a GUMBO id with its description on the entry it labels. Unit tests: 94 pass.

## Codex review of Phase 3 (2026-12-19)

Codex reviewed Phase 3 (`codex-phase3-review.md`, brief `codex-phase3-brief.md`, on `codex-phase3-snapshot/`): 0 P1, 4 P2,
1 P3, read statically. Each was reproduced first, and all are fixed:
1. *Report maps outside the guards.* The GUMBOX functions, the `initialize` clauses, and the entry points went into the
   report unchecked. Each GUMBOX function and entry point now goes through `ReportLookup.guard` (an ambiguous one is not
   linked, an uncertain one is with a warning); an `initialize` clause id held by several clauses is not linked (the
   synthetic ids keep the last, as before); the application methods are looked up once each, so their warnings are not
   repeated. The API impls and the extern block are looked up when a port needs them, as the old reporter did, so a
   component without ports gets no new warning on the legacy path.
2. *D1 boundaries.* The projection now reads keywords as the old scanner does (white space or the start of the file
   before, white space or a comment after: `pub (crate) fn` starts at `pub`, `pub(crate) fn` at `fn`), and ends a field
   by its comment-aware scan (a `,` in a block comment does not end it, a line comment runs to the line end).
3. *Legacy visibility.* Items inside a `verus!` the old scanner does not read as one (`vstd::prelude::verus! { … }`,
   which it skips as a brace group) are not projected.
4. *The parity test* now aligns the items in order and compares every aligned pair (a file with an extern correction is
   still compared in full); an extern correction must come from an `extern "C" fn` or `extern crate` in the index; every
   new position is checked on its own (line and column against offsets, a legacy start word, a `}` or `;` at its end,
   the name inside); a clause position must be the D2 one computed from the index entry; the attribute-form and marker
   exemptions are checked per function. Differential fixtures (LF and CRLF, nested commas and `if/else` in a clause,
   white space before a comma, a clause outside the markers of an `_app.rs`, duplicate methods, `pub` and non-`pub`
   fields with commas in comments, `pub (crate)`, extern forms, a qualified `verus!`) and tests of the guarded lookups and
   of `projectReport`'s keys were added. The fixture with white space before a comma showed a difference the matrix did
   not list: matrix row 19.
5. *Criterion 7.* The pinned spans carry offset and length, so two spans with the same text are told apart; and the
   GUMBOX descriptor with a `*/` inside it is pinned: the comment ends early, what follows is reported and recovered, the
   next function is exact, and the comment's id stays in the index owned by no function (the parser now collects the doc
   ids before an error item instead of dropping them).

With the full comparison, 829 functions fall in "old position drifted" (495 when files with an extern correction were
skipped), as the Phase 1 parity test counted; each new position passes the independent check.

Rerun after the fixes (`--out out-parsers`): the recorded run of `RustParserUnitTest`, `RustParserSpikeTest`,
`RustParserRecoveryTest`, `CParserSpikeTest`, and `RustReporterParityTest` with the Verus corpus and the oracle dumps,
115 tests, all pass (the Phase 2 numbers unchanged, 2,139 doc ids); `MicrokitTests` passes with both readers, and each
reader's 61 report files are identical to its run before the fixes, so the comparison between the readers stands (214
clause positions, 7 parser notes).

## Appendix: C rows (Phase 4)

| Reporter use | Value | Guard (today) |
|---|---|---|
| `cFile.getMethgod("get_p"/"put_p")` (:206) | C interface per port | halts when missing |
| `cFile.getField("p_queue_n")` (:213) | the shared-memory variable | halts when missing |

They take the same guarded-lookup policy in Phase 3 (step 4), on the old C parser; their projection from the new C index
is Phase 4's matrix.
