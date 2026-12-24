# Robust Parsers: Phase 9, the Rust switch-over (plan)

Status (2026-12-23): DR1–DR4 decided by the owner (each the recommended option); steps 1–3 done; the owner signed off
on the baseline and the recorded run (step 4); step 5 (the switch) done; the Codex review (p9b, step 6) done, its 2
findings fixed and verified; uncommitted, awaiting the owner's commit approval. Requirements: `RobustParsers-requirements.md` §8
(steps 4 and 8), §10 (criterion 5), §11 (Phase 9). The Rust consumer's projection, guarded lookups, selector, and parity
test were delivered in Phase 3 (`RobustParsers-phase3-plan.md`, matrix rows 1–19, D1–D4). The MSD switch-over
(`RobustParsers-phase9-msd-plan.md`) set the pattern followed here.

This plan covers only the Rust reader of the Microkit reporter: `Parsers.parseRust`, which reads four generated files
per Rust thread (`extern_c_api.rs`, `<T>_api.rs`, `<T>_app.rs`, `<T>_GUMBOX.rs`). The C and AADL consumers keep their
selectors and old readers.

## Starting point

- **The old reader:** `RustParser` (1,036 lines, a hand-written scanner over the text), producing
  `RustContainers.RustFile`. Its conventions are in Phase 3's "Legacy semantics" (items outside bodies and `mod`s,
  names, first-place-last-value maps, `pub` fields only, the old extents, the defective clause positions).
- **The new reader:** the Rust/Verus index (`RustItemParser`) and `RustLegacyProjection`, which projects it onto the
  same `RustFile` by the matrix (D1 (a): legacy extents from native spans, so drifted positions are corrected; D2 (b):
  clause begin as before, end, offset, and length corrected; D3 (b): report from the recovered index).
- **The selector (D4):** `Parsers_Ext.parseRust` reads `org.sireum.hamr.codegen.parsers.rust` or `HAMR_RUST_PARSER`,
  `legacy` (the default) or `robust`; the robust path adds the note "Rust sources were read with the robust parser".
  `isRobustRust` is the selector's only other reader.
- **The consumer:** `MicrokitReporterPlugin` and `ReportUtil` go through the guarded lookups (`ReportLookup`) with
  either reader (Phase 3 step 4 and its review).
- **Parity (criterion 5), today:** `RustReporterParityTest` runs both readers live:
  - the corpus: every `.rs` under the test resources (not following symlinks, so not the INSPECTA checkout) and
    `results/`, today 6,714 files (6,826 in Phase 3), of which the old scanner accepts about 95 %;
  - every item, name, map order, field, function, clause id, and position compared; each allowed difference checked
    against the construct that allows it; each new position checked on its own (line and column against offset, legacy
    start word, `}` or `;` at its end, the name inside; a clause position against D2 from the index);
  - 9 differential fixtures, each with exactly its categories; the guarded-lookup tests.
- **End to end (Phase 3):** MicrokitTests passed with each reader. Of the 61 report files, 48 were identical (every
  README); 13 differed only in 214 GUMBO clause positions (D2) and the reader's note. The reports have no expected
  copies, so switching the default changes no golden file.
- **Other users of the old reader:** `RustReporterParityTest`, and `RustParserSpikeTest` (the Phase 0 comparison of
  GUMBO clause ids against the old scanner, and an old-against-new timing). Nothing outside the reporter and these
  tests. `RustContainers` stays (the projection produces it); `ParsingUtil` stays (the C and AADL old readers use it).
- **The inputs are not stable on their own:** `results/` is git-ignored and regenerated. The 6,714 files hold 1,308
  distinct contents (7.0 MB); the four reporter files are 409 of them (3.5 MB).
- **The Rust recorded run** is Phase 3's (2026-12-19/20). Shared parser code has changed since (`CommentMeta`,
  `SourceText`, `ParserLimits` in Phase 6); the Rust unit, parity, and recovery tests were rerun then and passed, but no
  full recorded corpus run with the Verus corpus and the Phase 2 oracle has been made since.

## What the switch-over needs (§8 step 8, §11)

As for MSD: a frozen baseline of the old reader on the parity corpus and every differential fixture (revision, input
hashes, compared fields, old values, approved differences), owner-reviewed; the replay against it passes; all
applicable criteria for Rust, criterion 2 from a recorded corpus run; the owner's sign-off; then the new reader is the
default and the old reader is deleted.

## Decisions for the owner

Decided 2026-12-23: DR1 (a), DR2 (a), DR3 (a), DR4 (a).

### DR1: what the baseline holds

- **(a) Recommended: self-contained, the whole parity corpus, plain text** (`resources/rust-baseline/`, as for MSD):
  - the 1,308 distinct inputs and the 9 fixtures (about 7 MB), deduplicated by content and by whether the file is read
    as user-modifiable (`_app.rs`), each under its file name when replayed;
  - the old reader's complete `RustFile` for each input it accepts, in a line format: every item with every field
    (names, visibility and kinds, maps in their order, fields, constants, `requires`/`ensures` with each clause id and
    position, every position with line, column, offset, length), and for the rejected ones the old reader's error. The
    replay reads it back into a `RustFile` and runs Phase 3's comparison unchanged against the projection, so nothing
    the live comparison checks is lost;
  - the approved categories per input (the matrix's allowed differences, with their counts), the manifest, and
    `approved.md` (provenance, format, approved differences).

  Estimated size: about 10 MB in the test submodule (its expected bundles are 74 MB).
- (b) The same, but only the four reporter files (409 distinct inputs, 3.5 MB) and the fixtures. Smaller, and it
  covers every file the consumer reads, but it drops the parity coverage of the other generated and user Rust files,
  which §8 step 8 asks for ("the parity corpus").
- (c) As (a), with the inputs compressed (about 1.5 MB, not diffable).

### DR2: the selector after the switch

- **(a) Recommended: delete it with the old reader** (`rustParserProperty`, `HAMR_RUST_PARSER`, `rustParser`,
  `isRobustRust`), as for MSD; a leftover setting is ignored.
- (b) Keep it for a deprecation period.

### DR3: the report's robust-reader note

- **(a) Recommended: drop it,** as for MSD.
- (b) Keep it.

### DR4: the tests that run the old reader

- **(a) Recommended:**
  - `RustReporterParityTest` becomes the replay (with the MSD replay's completeness checks: the manifest and the old
    values consistent, frozen counts, damaged-baseline and tampering negatives). It keeps the differential fixtures
    (against their frozen values) and the guarded-lookup tests.
  - `RustParserSpikeTest` drops its Phase 0 comparison with the old scanner (superseded by Phase 3's parity, which the
    replay keeps) and the old reader's timing (the last numbers are recorded in this plan).
- (b) Keep a copy of the old reader under the tests. Contradicts §8 step 4; not recommended.

## Steps

0. This plan; the owner's decisions.
1. **Baseline generator** (test-only, while the old reader exists), as for MSD: list the parity corpus and the
   fixtures, deduplicate, place each copy as replay places it, run the old reader on the copy and check it against the
   original, write the DS1 files. The approved categories come from Phase 3's comparison of the projection, and must be
   matrix-allowed (`~` categories); anything else stops the generation. Output to a scratch folder first.
2. **Replay test:** read each frozen `RustFile` back, project the input, run Phase 3's comparison; exactly the approved
   categories per input; the completeness checks and negatives. Run beside the live parity test: both must pass.
3. **The recorded run** for Rust (fresh, since shared code changed): `RustParserUnitTest`, `RustParserSpikeTest` (with
   the Verus corpus and the Phase 2 oracle dumps when available), `RustParserRecoveryTest`, `RustReporterParityTest`
   with the replay, MicrokitTests with each reader, and the reports compared (only D2 clause positions and the note may
   differ, as in Phase 3).
4. **Owner sign-off** on the baseline and the recorded run.
5. **The switch:** `parseRust` uses the robust reader (DR2, DR3); delete `RustParser.scala`; the tests as DR4 says;
   MicrokitTests passes, its reports equal the robust-reader run's of step 3 without the note.
6. Codex review of steps 1–5 (and a check of the MSD p9a fixes), the fixes, and the commit (with the owner's approval).

## Progress

### Steps 1–2: the baseline and its replay (2026-12-23, uncommitted)

- **The generator** is a test of `RustReporterParityTest`, active only with `HAMR_RUST_BASELINE_OUT=<new dir>`. It
  lists Phase 3's parity corpus and the 9 fixtures, deduplicates them by text and by `_app.rs` (read as
  user-modifiable), and writes each input under its file name in a fresh directory. It then runs the old scanner on
  that copy, and checks:
  - the copy reads as the original does;
  - the serialized `RustFile` reads back to the same records;
  - every category of Phase 3's comparison is `=` or `~`.
- **The serialization** writes the old `RustFile` completely: every item and field, the maps in their order with their
  keys, every position with its uri, lines, columns, offset, and length. `deserialize` reads it back, so the replay
  runs Phase 3's `compare` unchanged.
- **The baseline** (`jvm/src/test/resources/rust-baseline/`; about 7 MB of inputs, 2 MB of old values, 1 MB of
  manifest; format and provenance in its `approved.md`):
  - 1,319 distinct inputs for 6,727 labels (1,957 resources, 4,761 `results/`, 9 fixtures);
  - the old scanner read 1,226 (26,155 record lines, 12,542 functions) and rejected 93;
  - every category is recorded with its count, the equal ones included: a lost comparison is a difference too;
  - the allowed categories are those of Phase 3's matrix (table in `approved.md`);
  - its `.gitattributes` stores the inputs byte for byte (the CRLF fixture), as for MSD.
- **The replay** (`replay`, as for MSD): the manifest and the old values must both be there and agree on ids, file
  names, and outcomes, with the frozen counts (1,319 inputs, 1,226 read, 26,155 lines). Then:
  - every input's hash is checked;
  - an input the old scanner read gives exactly its approved categories with their counts;
  - one it rejected is projected without an exception;
  - the tamperings of each fixture's projection change the categories: items reordered or dropped, a function
    renamed, a position moved, a clause id changed, a field dropped.

  The test replays six damaged copies of the baseline, each of which must fail.
- **The replay found a gap in Phase 3's comparison:** a function only the projection has (matrix row 10: an
  `extern "C" fn` the old scanner read as an extern block) was checked by kind but not by position. A moved position
  went unnoticed. Such functions are now checked on their own, as paired ones are (`validNew`); no corpus file is
  affected.
- **Results:** `RustReporterParityTest` 5 of 5. The replay: 1,319 inputs, 1,226 compared, 0 failures. The live
  parity: 6,718 files, 6,287 compared (the old scanner rejects 431), no failure category.

### Step 3: the recorded run (2026-12-23)

Each class ran in its own clone of one compiled core (`out/p9r-core`), with its own temp folder and log
(`--java -Xmx6g`). `testmodes` was empty and `HAMR_REGEN_EXPECTED` unset. Revisions: codegen `c7b55001`, test
`dbd8702e`, with steps 1–2 uncommitted. Logs and reports: review archive `phase9-rust/`.

| Criterion | Result |
|---|---|
| 1 No crash, recovery fuzz | `RustParserRecoveryTest` 3 of 3: 1,200 mutations of 60 files, no crash, nothing lossy |
| 2 Coverage | `RustParserSpikeTest` 9 of 9: the corpus, 6,718 files (3.4 M tokens), no lexer or parser error; the bundles, 2,151 `.rs` entries, none; the Verus corpus at the pin `d17fbd0` (vstd and examples, 288 files): nothing lossy, no file with an error, 6,665 clause entries, 375 macro invocations each a recorded region |
| 3 Recovery | 284 damages inside the envelope and 60 outside, no failure |
| 4 GUMBO | doc ids of 266 GUMBOX and `contracts.rs` files, 2,139 ids, no failure; GUMBO parity: 49,008 owners over the 6,287 files the old scanner reads |
| 5 Parity | the replay against the frozen baseline (steps 1–2) and the live parity, both passing |
| 6 Round trip, 7 Positions, 8 Both forms | `RustParserUnitTest` 94 of 94 |
| 9 Speed | the corpus parsed in 4,069 ms (the old scanner 9,567 ms); the largest file, 1,792 lines, 18.6 ms; ×16 scaling at 11.2–11.7 µs per line; construction ratios 2.0–4.8 for 4 times the size |
| End to end | MicrokitTests 39 of 39 (4 ignored) with each reader |

**The reports.** Of the 136 report files each run regenerated, 123 are identical, every README among them. The 13
others differ only in 214 GUMBO clause positions (124 in the reports, 90 in the attestation reports; begin line and
column unchanged, end, offset, and length per D2) and the reader's note (7 reports). This is exactly Phase 3's result.
No item, field, or other position differs (`rustreportdiff.py`).

**The Phase 2 oracle was not rerun.** The `orc5` resolver's build and its dumps were not kept. The Rust parser has not
changed since Phase 3's recorded run, which included the oracle dumps. Since then only the shared `CommentMeta` (markers)
and `SourceText` changed, in Phase 6; neither is in what the oracle compares (bindings, scopes, clause entries, uses,
and tree nodes). Rebuilding it is possible (`phase2-tools/oracle/README.md`) if the owner wants it before the switch.

### Step 4: sign-off (2026-12-23)

The owner signed off on the baseline and the step 3 recorded run, without a rerun of the Phase 2 oracle, and asked for
the Codex review (step 6).

### Step 5: the switch (2026-12-23, uncommitted)

- **`Parsers_Ext.parseRust`** is the robust reader: the Rust/Verus index projected by `RustLegacyProjection`, syntax
  errors passed on as warnings and the recovered index used; only a file that cannot be read gives none. The selector
  (`rustParserProperty`, `HAMR_RUST_PARSER`, `rustParser`, `isRobustRust`) and the report's note are deleted (DR2, DR3);
  a leftover setting is ignored. `parseRustRobust` is gone (it is `parseRust` now).
- **`RustParser.scala` is deleted** (1,036 lines). `RustContainers` stays (the projection produces it); two comments of
  `RustLegacyProjection` now name the old scanner's rules as deleted.
- **`RustReporterParityTest`** (DR4) keeps:
  - the replay, which now also checks that each frozen record is written back to the same lines (`serialize` stays as
    the format's writer for that check); the baseline must exist;
  - the fixtures, each with exactly its categories, now against its frozen old values;
  - the guarded lookups.

  The generator, the live comparison with the old scanner, and the corpus walk are removed. The version with them is
  in the review archive (`phase9-rust/RustReporterParityTest-with-generator.scala`), with the old scanner and
  `Parsers_Ext` before the switch.
- **`RustParserSpikeTest`** (DR4): the GUMBO parity test against the old scanner is removed (clause ids are compared in
  the replay, by Phase 3's comparison); the timing measures only the new parser. The old scanner's last numbers, from
  step 3: the corpus (6,718 files) in 9,567 ms against 4,069 ms for the new parser; GUMBO parity 49,008 owners over the
  6,287 files the old scanner read, no failure.
- **Docs:** the requirements' status, the Phase 3 plan (status, D4), and the TODO entry on drifting positions (fixed by
  D1 (a)). `approved.md`'s provenance already names the generator as removed with the old reader.

**The runs** (one compile into `out/p9r-core`, each class in its own clone, temp folder, and log, `-Xmx6g`; `testmodes`
empty, `HAMR_REGEN_EXPECTED` unset; logs in the review archive, `phase9-rust/step5/`):

| Class | Result |
|---|---|
| `RustReporterParityTest` | 3 of 3: the replay, 1,319 inputs, 1,226 compared (26,155 lines), 0 failures; the six damaged baselines fail; the fixtures; the guarded lookups |
| `RustParserUnitTest` | 94 of 94 |
| `RustParserSpikeTest` | 8 of 8: the corpus, 6,694 files (`results/` has changed since step 3), no lexer or parser error; the bundles, 2,151 entries, none; Verus `d17fbd0`, 288 files, nothing lossy, no error, 6,665 clause entries; doc ids 2,139, no failure; timing 5,694 ms, on a machine under heavy load from other work (load average above 50) |
| `RustParserRecoveryTest` | 3 of 3 |
| MicrokitTests | 39 of 39 (4 ignored), with a leftover `HAMR_RUST_PARSER=legacy` |

**The reports.** The 136 report files MicrokitTests regenerated equal step 3's robust-reader reports, except that 7
reports lack the reader's note (63 lines removed, none added). The leftover setting was ignored.

## Codex review of steps 1–5 (p9b)

Codex reviewed the switch-over on 2026-12-23: no P1, 2 P2, both in what the replay can detect (`codex-p9b-review.md`
in the archive). It found no defect in the baseline (every input hash, and every corpus label still present against
its original, rechecked), the switch in `parseRust`, the old scanner's dependents (none left), or the end-to-end
evidence; the missing Phase 2 oracle rerun does not block the commit; the MSD p9a fixes are complete. The frozen values
need no regeneration.

- **P2 #1: the replay accepted losing the `extern "C" fn` that only the projection has.** Matrix row 10 was allowed
  by a count (the old scanner's extra extern blocks against the new functions and the `extern crate`s), so in
  `externs.rs` an `extern crate` covered a lost function. The hole was in Phase 3's live comparison too. Now each
  construct is matched by where it starts: every function only the projection has must be an `extern` function with
  an old extern block starting at its `extern`, and every extern block only the old scanner has must start at the
  `extern` of such a function or of an `extern crate`. A new tampering drops each top-level function in turn.
- **P2 #2: removing the spike test's GUMBO parity lost checks of the raw index.** Phase 3's comparison collapses
  entries sharing an id comment on both sides, so a duplicated entry passed; its D2 check derives the clause extent
  from the index it checks. The spike test's comparison is restored as `gumboParity`, against the frozen old files: the
  owners aligned in order, the non-synthetic id sequences of the raw entries, the synthetic ids, and, where the old
  position is calibrated by the text, the name's line, the old id inside the id comment, and the old clause end inside
  the entry. It runs over every input the old scanner read, with frozen totals. Its negatives mutate each fixture's
  index: an entry duplicated, an entry's bounds moved, its id comment moved.

Status (2026-12-24): first run of `RustReporterParityTest` after the fixes (compiled; 2 of 3 passed): the stricter
extern matching keeps every corpus input's counts (no new failure); `gumboParity` over the 1,226 inputs gave the
totals 12,542 owners, 12,414 calibrated, 128 skewed, 1 collapsed, 428 hidden, 225 externs, 343 pairs, 47 attribute-form
only, 1 unrecognized marker, with failures only on two fixtures, which the spike test's corpus never had, and in its
negatives:
- `qualified_verus.rs`: the items of a qualified `vstd::prelude::verus!`, which the old scanner does not see (matrix);
  now hidden, by the projection's `visibleItems` (the hidden total is frozen, so a regression cannot move items there
  unnoticed);
- `space_comma.rs`: the id the old scanner swallows after an entry ending in white space before its comma (matrix);
  now counted as swallowed, with the same text check as Phase 3's comparison;
- `markers_app.rs`: the mutations changed the entry outside the markers, which a user-modifiable file's comparison
  does not read; the mutated entry is now one the comparison reads.

With these three changes (2026-12-24), `RustReporterParityTest` passes 3 of 3: the replay, 1,319 inputs, 1,226
compared, 0 failures; `gumboParity`'s totals are the frozen ones (12,542 owners, 12,414 calibrated, 128 skewed, 1
collapsed, 429 hidden, 225 externs, 343 pairs, 47 attribute-form only, 1 unrecognized marker, 1 swallowed id); the
damaged baselines fail; the index mutations ran on the fixtures with calibrated pairs (the replay now fails unless
they ran on `lf.rs` and `markers_app.rs`) and each was detected; every tampering, each dropped function included, was
detected. Only the test changed, so the other classes and MicrokitTests keep their step 5 results. Logs: review archive
`phase9-rust/p9b-Parity1.log` (before the three changes), `Parity2.log`, `Parity3.log`.
