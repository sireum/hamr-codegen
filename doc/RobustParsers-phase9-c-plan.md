# Robust Parsers: Phase 9, the C switch-over (plan)

Status (2026-12-24): DC4–DC7 decided by the owner (each the recommended option); steps 1–3 done; the owner signed
off on the baseline and the recorded run (step 4); step 5 (the switch) done; the Codex review (p9c, step 6) done, its 2
findings fixed and verified; uncommitted, awaiting the owner's commit approval. Requirements: `RobustParsers-requirements.md`
§8 (steps 4 and 8), §10 (criterion 5), §11 (Phase 9). The C consumer's projection, guarded lookups, selector, and
parity test were delivered in Phase 4 (`RobustParsers-phase4-plan.md`, matrix C1–C4, DC1–DC3). The MSD and Rust
switch-overs (`RobustParsers-phase9-msd-plan.md`, `RobustParsers-phase9-rust-plan.md`) set the pattern followed here,
the Rust review (p9b) included: a check of the old reader is re-pointed to the frozen values, not dropped.

This plan covers only the C reader of the Microkit reporter: `Parsers.parseC`, which reads `components/T/src/T.c` for
each thread `T`. The AADL consumer keeps its selector and old reader.

## Starting point

- **The old reader:** `CParser` (310 lines, a narrow scanner of that file), producing `CContainers.CFile`: before the
  first `#define`, `volatile <type> <name>;` and the queue variable after each; after it, `bool` and `void` functions
  and `bool` globals; everything else skipped character by character. On an error it reports and halts, so it either
  gives a file or fails.
- **The new reader:** the C index (`CSyntax`) and `CLegacyProjection`, which projects it onto the same `CFile` by the
  matrix (C1, C2: equal names; DC1 (a): the old extents computed from the index; C3: the rest built, never read; C4:
  what the old scanner misses is recorded).
- **The selector (DC3):** `Parsers_Ext.parseC` reads `org.sireum.hamr.codegen.parsers.c` or `HAMR_C_PARSER`, `legacy`
  (the default) or `robust`; the robust path (`parseCRobust`) adds the note "C sources were read with the robust
  parser".
- **The consumer:** `MicrokitReporterPlugin` looks up `get_p`/`put_p` and `p_queue_n` through the guarded lookups
  (`ReportLookup`, Phase 4 step 0) with either reader.
- **Parity (criterion 5), today:** `CReporterParityTest` runs both readers live:
  - the corpus: every `.c` under the test resources (symlinks not followed, so not the INSPECTA checkout): 2,169
    files, 1,043 distinct contents (4.0 MB);
  - each old item matched to the projection's (by position, then by name in order); equal positions, the old scanner's
    false positives and position errors each checked against what explains it, and the projection's extra items (C4);
  - 8 differential fixtures, each with exactly its categories, and 5 negatives that tamper the projection.
- **Other users of the old reader:**
  - `CParserCorpusTest`: (a) a check that every function and variable the old scanner records in a component file
    (`components/T/src/T.c`) is found by the index's lookups (`functionDefinition`, `global`); (b) a timing of the old
    scanner against the new parser.
  - `CParserSpikeTest`: (a) Phase 0's comparison of the old scanner's names with the spike's top-level scan
    (`CTopLevel`), every difference classified from the text alone (`CMask`); (b) a timing of the old scanner.

  Nothing outside the reporter and these tests. `CContainers` stays (the projection produces it); `ParsingUtil` stays
  (the AADL old reader uses it).
- **End to end (Phase 4):** MicrokitTests passed with each reader; of the 61 reports, 41 were identical and 20 differed
  only by the reader's note. The reports have no expected copies, so switching
  the default changes no golden file.

## Decisions for the owner

- **DC4. The baseline.** As DS1/DR1: a self-contained baseline in the test resources (`c-baseline/`: `manifest.tsv`,
  `inputs/<id>.c.txt`, `old-values.txt`, `approved.md`, `.gitattributes`), of Phase 4's parity corpus and the 8
  fixtures, deduplicated by content; per input the old scanner's complete `CFile` (every item and field, every
  position) or its failure, and every category of Phase 4's comparison with its count. Alternatives: (b) also the C
  files under `results/` (git-ignored, regenerated; Phase 4's parity never used them). **Recommendation: (a).**
  **Decided (owner, 2026-12-24): (a).**
- **DC5. The selector.** As DS2/DR2: (a) deleted with the old reader (`cParserProperty`, `HAMR_C_PARSER`, `cParser`,
  `parseCRobust` becomes `parseC`); a leftover setting is ignored. **Recommendation: (a).** **Decided (owner,
  2026-12-24): (a).**
- **DC6. The note.** As DS3/DR3: (a) dropped (one reader, nothing to tell apart). **Recommendation: (a).** **Decided
  (owner, 2026-12-24): (a).**
- **DC7. The tests.**
  - `CReporterParityTest` becomes the replay: each frozen `CFile` read back and compared with the projection by Phase
    4's comparison, unchanged; exactly the approved categories per input; the fixtures and the 5 tampering negatives
    against their frozen values; the completeness checks and the damaged-baseline negatives of the MSD and Rust
    replays; the projection's linearity test unchanged.
  - The two independent checks of the old scanner's names, `CParserCorpusTest`'s component-file lookups and
    `CParserSpikeTest`'s comparison with the spike scan, are kept and read the frozen files instead (as the Rust GUMBO
    parity after p9b): (a). Or (b) drop them, as the spike comparison checks only the Phase 0 scan.
  - The old scanner's timings are dropped, their last numbers recorded here.

  **Recommendation: (a).** **Decided (owner, 2026-12-24): (a).**

## Steps

0. This plan; the owner's decisions.
1. **Baseline generator** (test-only, while the old reader exists), as for Rust: list the parity corpus and the
   fixtures, deduplicate, place each copy under its file name, run the old scanner on the copy and check it against the
   original, write the DC4 files. Every category must be `=` or `~`; anything else stops the generation.
2. **Replay test:** read each frozen `CFile` back, project the input, run Phase 4's comparison; exactly the approved
   categories per input; the completeness checks, the tamperings, and the damaged baselines. Run beside the live
   parity test: both must pass.
3. **The recorded run** for C: `CParserUnitTest`, `CParserCorpusTest` (with sDDF and Microkit), `CParserSpikeTest`,
   `CParserRecoveryTest`, `CReporterParityTest` with the replay, MicrokitTests with each reader, and the reports
   compared (only the note may differ, as in Phase 4: 20 of 61 reports differed by it, nothing else).
4. **Owner sign-off** on the baseline and the recorded run.
5. **The switch:** `parseC` uses the robust reader (DC5, DC6); delete `CParser.scala`; the tests as DC7 says;
   MicrokitTests passes, its reports equal the robust-reader run's of step 3 without the note.
6. Codex review of steps 1–5, the fixes, and the commit (with the owner's approval).

## Progress

### Steps 1–2: the baseline and its replay (2026-12-24, uncommitted)

- **The generator** is a test of `CReporterParityTest`, active only with `HAMR_C_BASELINE_OUT=<new dir>`. It lists
  Phase 4's parity corpus, the 8 fixtures, and the 4 inputs of the tampering negatives (so that their old values are
  frozen too), deduplicates them by text, and writes each input under its file name in a fresh directory. It then runs
  the old scanner on that copy, and checks:
  - the copy reads as the original does (every record, positions with their uri included);
  - the serialized `CFile` reads back to the same records;
  - every category of Phase 4's comparison is `=` or `~`.
- **The serialization** writes the old `CFile` completely, one record per item in its order: a function's name, return
  type, and position; a variable's name, type, `volatile`, and position. The comparison (`compareWith`) takes the old
  file as an argument now, so the replay runs Phase 4's comparison unchanged.
- **The baseline** (`jvm/src/test/resources/c-baseline/`, 7.4 MB; format and provenance in its `approved.md`):
  - 1,055 distinct inputs for 2,181 labels (2,169 resources, 8 fixtures, 4 negatives' inputs);
  - the old scanner read 1,040 (2,808 records: 1,683 functions, 1,125 variables) and rejected 15;
  - every category is recorded with its count, the equal ones included;
  - the allowed categories are those of Phase 4's matrix (table in `approved.md`);
  - its `.gitattributes` stores the inputs byte for byte (the CRLF fixture).
- **The replay** (`replay`, as for MSD and Rust): the manifest and the old values must both be there and agree on ids,
  file names, and outcomes, with the frozen counts (1,055 inputs, 1,040 read, 2,808 records). Then:
  - every input's hash is checked, and each frozen record must be written back to the same line;
  - an input the old scanner read gives exactly its approved categories with their counts;
  - one it rejected is projected without an exception;
  - the tamperings of each fixture's and each negative input's projection change the categories: each item dropped in
    turn, the first item renamed, its position moved.

  The test replays six damaged copies of the baseline, each of which must fail.
- **The replay found a gap in Phase 4's comparison**, as the Rust replay did in Phase 3's: a function or variable only
  the projection records (C4) was counted, never checked, so renaming or moving one went unnoticed (`proto_drop.c`:
  `other`, which the old scanner reads into `helper`'s prototype). Such an item is now checked on its own: a function
  definition or file-scope variable of its name whose declaration it starts in, before the name, ending at the body's
  `}` (a function) or at the `;` or just after the name (a variable), with lines and columns agreeing with its offsets.
  No corpus input is affected (every frozen count unchanged).
- **Results:** `CReporterParityTest` 6 of 6. The replay: 1,055 inputs, 1,040 compared, 0 failures. The live parity:
  2,169 files, 2,148 compared (the old scanner rejects 21), no failure category.

### Step 3: the recorded run (2026-12-24)

Each class ran in its own clone of one compiled core (`out/p9c-core`), with its own temp folder and log (`-Xmx6g`).
`testmodes` was empty and `HAMR_REGEN_EXPECTED` unset. Revisions: codegen `3d707c26`, test `b660fc76`, with steps 1–2
uncommitted. Logs and reports: review archive `phase9-c/`.

| Criterion | Result |
|---|---|
| 1 No crash, recovery fuzz | `CParserRecoveryTest` 6 of 6: 1,200 mutations of 60 files, no crash, nothing lossy |
| 2 Coverage | `CParserCorpusTest` 8 of 8: test resources 4,714 files, no error file; bundles 3,479 entries, none; `results/` 14,295 files, none; sDDF and Microkit 6,903 files, none but the 4 known defect files of Phase 4 |
| 2 Oracle (DC2) | the clang oracle rerun (Phase 4's tools, `phase9-c/oracle/`): 11,617 files, 3,552 compared in full and 8,065 for recall; the same 40 categories as Phase 4's recorded run and no new one; the 133 resource files added since are all recall-only (7,932 → 8,065 files), and the counts grow in the equal categories, in `clang: invalid declaration` and `clang: unnamed` (not compared), and in one allowed category, `recall-only: another kind where clang lacked a macro (Param)` (2 → 7); its self-test passes |
| 3 Recovery | inside the envelope 300 cases, outside it 60 files, grids 362 cases, no failure |
| 5 Parity | the replay against the frozen baseline (steps 1–2) and the live parity, both passing; component files: the 2,636 names the old scanner records in 214 files all in the index |
| 6 Round trip, 7 Positions | `CParserSpikeTest` 6 of 6 (resources 4,796 files and sDDF/Microkit 4,897, no lexer error; the old scanner against the spike scan, 3,598 files, every difference classified); `CParserUnitTest` 49 of 49 |
| 9 Speed | resources (4,714 files) 3.8 s; the 3,530 files the old scanner accepts: new 2.6 s, old 0.76 s; the largest file (`arm_neon.h`, 31,900 lines) 324 ms; a generated 10,043-line file under the one-second target |
| End to end | MicrokitTests 39 of 39 (4 ignored) with each reader |

**The reports.** The 136 report files each run regenerated are identical but for 20 reports, which differ only by the
robust reader's note (nothing else, as in Phase 4).

**Two test fixes, for inputs another session added** (not the switch-over; the parser is unchanged since Phase 4):
- `CParserRecoveryTest` (outside the envelope) deleted the `}` of the middle function of each sampled file. A ROS 2
  `hamr_codec.c` (expected trees, test `96df3059`) put a function of an `#elif` branch there: a `}` deleted inside a
  branch unbalances only that branch, which the parser reads with the source around it and reports as a region, the
  damage ending at `#endif` (§6.2, as designed). The victim is now chosen among unconditional functions.
- `CParserCorpusTest` read the RapidCheck sources that the ROS 2 strict builds fetch into `results/…/build/…/_deps/`
  (C++ despite `.h`: 545 files with errors). `_deps/` is now left out with that reason, as C++ headers already were
  (585 files).

Both classes pass after the fixes (the second runs above).

### Step 4: sign-off (2026-12-24)

The owner signed off on the baseline and the step 3 recorded run, with the two test fixes, and with the spike
comparison narrowed to the baseline's inputs (the `.c` files of the test resources; the `.h` files it also read before
are not in the baseline).

### Step 5: the switch (2026-12-24, uncommitted)

- **`Parsers_Ext.parseC`** is the robust reader: the C index projected by `CLegacyProjection`, syntax errors passed on
  as warnings and the recovered index used; only a file that cannot be read gives none. The selector
  (`cParserProperty`, `HAMR_C_PARSER`, `cParser`) and the report's note are deleted (DC5, DC6); a leftover setting is
  ignored. `parseCRobust` is gone (it is `parseC` now). `tryParse` stays for the AADL old reader.
- **`CParser.scala` is deleted** (310 lines). `CContainers` stays (the projection produces it).
- **`CReporterParityTest`** (DC7) keeps the replay (the baseline must exist), the fixtures and the five tampering
  negatives, now against their frozen old values, and the projection's linearity test. The generator, the live
  comparison, and the corpus walk are removed; the version with them is in the review archive
  (`phase9-c/CReporterParityTest-with-generator.scala`), with the old scanner and `Parsers_Ext` before the switch. The
  baseline's helpers (its line formats, reading the old values, `frozenOpt`) are in the companion object
  `CReporterParityTest`, which the next two tests use.
- **The two independent checks of the old scanner's names** (DC7 (a)) read the frozen files:
  - `CParserCorpusTest`: the baseline's inputs labelled as component files (`components/T/src/T.c`; 184 distinct, 181
    read by the old scanner): each of the 2,521 names the old scanner recorded is found by the index's lookups. It
    walks the baseline, not today's resources, so new files do not change what it checks.
  - `CParserSpikeTest`: the baseline's inputs found in the test resources (1,043; 1,028 read by the old scanner): every
    name the old scanner recorded that the spike scan does not find is classified from the text (31: parameters,
    names inside braces, a directive, empty names). The parity test's fixtures are left out: they are differential
    cases for the projection, and `attr_arg.c` (`ATTR(void) void f(void) {}`, Codex p4c) is one the text classifier
    was never meant for.
- **The old scanner's timings** are dropped; its last numbers (step 3): 0.76 s against 2.6 s for the new parser on the
  3,530 files it accepted; 1,112 ms over the spike test's 4,796 resource files.
- **`microkit/CParserTest`** (from before the robust parsers; my search of the parsers' tests missed it, the compile
  found it): the bool data-port bridge now goes through `Parsers.parseC`, with the same assertions; the parse failure
  test is now the robust reader's behaviour: a syntax error is a warning and the functions around it are still found,
  and an unreadable file gives none and a warning (3 tests).
- **Docs:** the requirements' status, the Phase 4 plan (status, DC3).

**The runs** (one compile into `out/p9c-core`, each class in its own clone, temp folder, and log, `-Xmx6g`; `testmodes`
empty, `HAMR_REGEN_EXPECTED` unset; logs in the review archive, `phase9-c/step5/`):

| Class | Result |
|---|---|
| `CReporterParityTest` | 4 of 4: the replay, 1,055 inputs, 1,040 compared (2,808 records), 0 failures; the six damaged baselines fail; the fixtures; the negatives |
| `CParserUnitTest` | 49 of 49 |
| `CParserRecoveryTest` | 6 of 6 |
| `CParserCorpusTest` | 8 of 8: no error file in resources, bundles, `results/`, or sDDF/Microkit (but Phase 4's 4 known defect files); the component check above |
| `CParserSpikeTest` | 6 of 6 (after limiting the comparison to the resource inputs, above) |
| `microkit/CParserTest` | 3 of 3 |
| MicrokitTests | 39 of 39 (4 ignored), with a leftover `HAMR_C_PARSER=legacy` |

**The reports.** The 136 report files MicrokitTests regenerated equal step 3's robust-reader reports, except that 20
reports lack the reader's note (180 lines removed, none added). The leftover setting was ignored.

## Codex review of steps 1–5 (p9c)

Codex reviewed the switch-over on 2026-12-24: no P1, 2 P2, both in the C4 check the replay had added
(`codex-p9c-review.md` in the archive). It found no defect in the baseline (every input hash, and every resource label
against its original, rechecked), the switch in `parseC`, the old scanner's dependents (none left), the re-pointed
checks, the rewritten `microkit/CParserTest`, the two test fixes, or the report comparisons (reproduced). It qualified
one sentence of step 3: the oracle's counts did not grow only in the equal categories (corrected above). The frozen
values need no regeneration.

- **P2 #1: a C4 item could be replaced by a duplicate.** Each item only the projection records needed a declaration of
  its name to exist, but did not use it up: `[a, b]` tampered to `[a, a]` passed, hiding `b`.
- **P2 #2: a C4 item's position was accepted anywhere in its declaration's prefix**, mid-token included, and a
  variable's end at either of its two possible ends. The "position moved" tampering changed only the offset, so the
  line and column check caught it, not the extent rule.

**The fix:** the test now computes, from the index's tokens and text and without the projection's code, the items the
projection must give by DC1's rules (`legacyItems`: the `#define` the old scanner recognizes, its keyword match, each
function's and variable's legacy start and end), each function definition and file-scope variable in order, once. The
projection's items must equal that list exactly (names and positions; C3's fields are not compared). This makes the
match one to one, complete, in order, and exact. New tamperings: the first and the last item started at their next
token with the offset, length, line, and column updated together, and the second and the last item replaced by a copy
of the first.

**Results:** `CReporterParityTest` 4 of 4: the replay, 1,055 inputs, 0 failures, so the restated rules agree with the
projection on every input; every tampering, the new ones included, is detected; the frozen categories and counts are
unchanged. Only the test changed, so the other classes and MicrokitTests keep their step 5 results. Log: review
archive `phase9-c/p9c/CParity1.log`.

