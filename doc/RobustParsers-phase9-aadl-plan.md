# Robust Parsers: Phase 9, the AADL switch-over (plan)

Status (2026-12-24): DA6–DA9 decided by the owner (each the recommended option); steps 1–3 done; the owner signed
off on the baseline and the recorded run (step 4); step 5 (the switch) done; the Codex review (p9d, step 6) done, its 2
findings fixed and verified; uncommitted, awaiting the owner's commit approval. Requirements: `RobustParsers-requirements.md`
§8 (steps 4 and 8), §10 (criterion 5), §11 (Phase 9). The AADL consumer's projection, guarded lookups, selector, and
parity test were delivered in Phase 5 (`RobustParsers-phase5-plan.md`, matrix A1–A6, DA1–DA4). The MSD, Rust, and C
switch-overs (`RobustParsers-phase9-msd-plan.md`, `-rust-plan.md`, `-c-plan.md`) set the pattern followed here, their
reviews included (p9b, p9c: the replay must check what only the new reader gives on its own, one to one and exactly).

This is the last consumer: after it, every old reader of the reporter is deleted.

## Starting point

- **The old reader:** `ReportUtil.parseAadl` (a line scanner, about 100 lines, with `ParsingUtil.getNameH`), producing
  `Map[String, ModelPackageReport]`. It walks every `.aadl` file under the model directory (symbolic links not followed)
  and reads lower-case `system`, `thread`, and `data` classifiers at the start of a line, their begin one line before
  the header, their end the first line containing `end <name>`, and the subclause `annex GUMBO` to the next line
  containing `**};`; a library annex to its `**}`. It halts on a second package in a file or a second GUMBO subclause in
  a classifier; `Parsers_Ext.tryParse` then gives an empty model and a warning.
- **The new reader:** the AADL/GUMBO index (`AadlSyntax`) of each file and `AadlLegacyProjection`, which projects them
  onto `ModelReport` by the matrix (DA1 (b): a classifier begins on its header's own line; DA2 (b): a subclause named
  `GUMBO` in any case, ending at its own `**};`; A2: the classifiers the old scanner does not read; packages and
  classifiers declared twice reported as ambiguous).
- **The selector (DA4):** `Parsers_Ext.parseAadlModel` reads `org.sireum.hamr.codegen.parsers.aadl` or
  `HAMR_AADL_PARSER`, `legacy` (the default) or `robust`; the robust path (`parseAadlModelRobust`) adds the note "AADL
  models were read with the robust parser".
- **The consumer:** `MicrokitReporterPlugin` (the system report's README links) through the guarded lookups
  (`ReportLookup.aadlPackage`, `aadlClassifier`, `aadlSubclause`).
- **Parity (criterion 5), today:** `AadlReporterParityTest` runs both readers live:
  - the corpus: every model directory two levels under `resources/models` (122, of which 10 in the INSPECTA-models
    checkout there), with their 335 `.aadl` files: 76 distinct model inputs, 279 distinct files (2.0 MB);
  - per package and classifier: the old position against the projection's (DA1), each GUMBO subclause (DA2), the
    classifiers only one side has, the ambiguities, each allowed category confirmed by the source's tokens;
  - 11 differential fixtures (model directories), each with exactly its categories; negatives that tamper the
    projection; a qualified-package lookup test; the selector test.
- **Other users of the old reader:** `AadlParserCorpusTest` times the old scanner against the new parser on the model
  directories it reads. Nothing else; after the switch, `ParsingUtil` (only `parseAadl` uses it, since the C switch-over)
  and `Parsers_Ext.tryParse` (only the AADL old path) have no user either.
- **The INSPECTA-models checkout** (`resources/models/INSPECTA-models`, git-ignored there, its own repository, at
  `c2e54413`): 10 of the 122 model directories.
- **End to end (Phase 5):** MicrokitTests passed with each reader; the 18 READMEs differed only in 130 classifier links
  one line later (DA1), and 12 GUMBO links (DA2); the reports have no expected copies, so switching the default changes
  no golden file.

## Decisions for the owner

- **DA6. The baseline.** As DS1/DR1/DC4: a self-contained baseline in the test resources (`aadl-baseline/`:
  `manifest.tsv`, `files/<sha>.aadl.txt` (each distinct file once), `old-values.txt`, `approved.md`, `.gitattributes`),
  of Phase 5's parity corpus and the fixtures; an input is a model directory: its `.aadl` files with their relative
  paths. Per input the old scanner's complete result (every package, classifier, subclause, library annex, in their
  order, every position) or its halt, and every category of Phase 5's comparison with its count. Options:
  - (a) all 122 model directories, the INSPECTA-models ones included (their `.aadl` files copied into the test
    repository as frozen inputs, from that checkout's revision);
  - (b) only the 112 the test repository tracks, so that the baseline holds nothing from another repository.

  **Recommendation: (a)**, the corpus Phase 5's parity used, if copying the INSPECTA-models `.aadl` files into the test
  repository is acceptable; else (b). **Decided (owner, 2026-12-24): (a).**
- **DA7. The selector.** As DS2/DR2/DC5: (a) deleted with the old reader (`aadlParserProperty`, `HAMR_AADL_PARSER`,
  `aadlParser`; `parseAadlModelRobust` becomes `parseAadlModel`); a leftover setting is ignored. `ReportUtil.parseAadl`,
  `ParsingUtil`, and `tryParse` go too. **Recommendation: (a).** **Decided (owner, 2026-12-24): (a).**
- **DA8. The note.** As before: (a) dropped. **Recommendation: (a).** **Decided (owner, 2026-12-24): (a).**
- **DA9. The tests.** `AadlReporterParityTest` becomes the replay: each frozen result read back and compared with the
  projection by Phase 5's comparison, unchanged; exactly the approved categories per input; the fixtures and the
  negatives against their frozen values; the completeness checks and the damaged-baseline negatives of the earlier
  replays; and, as after p9b and p9c, a check of what only the projection gives on its own (each classifier and
  subclause the old scanner does not read, at the extent the source gives, one to one). The qualified-package test
  stays; the selector test becomes a test of the one reader (two packages in a file read, a syntax error a warning and
  the classifier uncertain, a leftover setting ignored). `AadlParserCorpusTest` drops the old scanner's timing (its
  last numbers recorded here). **Recommendation: (a)**, as described. **Decided (owner, 2026-12-24): (a).**

## Steps

0. This plan; the owner's decisions.
1. **Baseline generator** (test-only, while the old reader exists): list the parity corpus and the fixtures,
   deduplicate the model directories by their files (relative paths and contents), place each copy as replay places it,
   run the old scanner on the copy and check it against the original, write the DA6 files. Every category must be `=`
   or `~`; anything else stops the generation.
2. **Replay test:** read each frozen result back, project the input, run Phase 5's comparison; exactly the approved
   categories per input; the completeness checks, the tamperings, the damaged baselines. Run beside the live parity
   test: both must pass.
3. **The recorded run** for AADL: `AadlParserUnitTest`, `AadlParserCorpusTest`, `AadlParserRecoveryTest`,
   `AadlReporterParityTest` with the replay, the OSATE oracle rerun (Phase 5's tools, as the clang oracle was for C),
   MicrokitTests with each reader, and the reports compared (only DA1 classifier lines, DA2 subclauses, and the note may
   differ, as in Phase 5).
4. **Owner sign-off** on the baseline and the recorded run.
5. **The switch:** `parseAadlModel` uses the robust reader (DA7, DA8); delete `ReportUtil.parseAadl`, `ParsingUtil`,
   and `tryParse`; the tests as DA9 says; MicrokitTests passes, its reports equal the robust-reader run's of step 3
   without the note.
6. Codex review of steps 1–5, the fixes, and the commit (with the owner's approval).

## Progress

### Steps 1–2: the baseline and its replay (2026-12-24, uncommitted)

- **The generator** is a test of `AadlReporterParityTest`, active only with `HAMR_AADL_BASELINE_OUT=<new dir>`. It
  lists Phase 5's parity corpus (the 122 model directories) and the 10 fixtures, deduplicates them by their files
  (relative paths and texts), and writes each input's files under their relative paths in a fresh directory. It then
  runs the old scanner on that copy, and checks:
  - the copy reads as the original does (every record, positions with their uri included);
  - the serialized result reads back to the same records;
  - every category of Phase 5's comparison is `=` or `~`.
- **The serialization** writes the old result completely, in the maps' order: each package, its library annexes, its
  classifiers with their positions and subclauses (and the robust-only fields, empty for the old scanner). The
  comparison (`compareWith`) takes the old result as an argument now, so the replay runs Phase 5's comparison
  unchanged.
- **The baseline** (`jvm/src/test/resources/aadl-baseline/`, 2.7 MB; format and provenance in its `approved.md`):
  - 86 distinct inputs for 132 labels (122 model directories, 10 fixtures), holding 289 distinct files, each stored
    once (`files/`), with each input's files and paths in `models.tsv`;
  - the old scanner read 85 (2,251 record lines: 236 packages, 1,679 classifiers, 65 GUMBO subclauses, 35 library
    annexes) and rejected 1 (the PCA pump model: a comment containing `package ` on a line, which the old scanner
    took for a second package declaration; Codex p9d corrected the cause first recorded here);
  - every category is recorded with its count, the equal ones included;
  - the allowed categories are those of Phase 5's matrix (table in `approved.md`);
  - its `.gitattributes` stores the files byte for byte (the CRLF fixture).
- **The replay** (`replay`): the manifest, the models, and the old values must all be there and agree on ids and
  outcomes, with the frozen counts (86 inputs, 85 read, 2,251 lines, 289 files). Then:
  - every file is checked against its id, and every input's files against the input's id;
  - each frozen record must be written back to the same line;
  - an input the old scanner read gives exactly its approved categories with their counts;
  - one it rejected is projected without an exception;
  - the tamperings of each fixture's projection change the categories: each package and each classifier dropped in
    turn, the first classifier renamed, its begin and its end moved a line, each GUMBO subclause dropped and moved a
    line, and a subclause given to another classifier.

  The test replays eight damaged copies of the baseline, each of which must fail (a model's file dropped among them).
- **The whole-projection check (DA9).** As the p9b and p9c reviews found for Rust and C, Phase 5's comparison did not
  check what only the projection gives on its own: a classifier the old scanner does not read (A2) could be dropped,
  or a subclause of a paired classifier the old scanner also lacked. The comparison now checks the projection against
  the source's tokens: every package and classifier the source declares is in it once (or ambiguous when declared more
  than once), and every classifier it has is where the source has it, with as many GUMBO subclauses as the source has,
  each where the source has it. No corpus input is affected (every frozen count unchanged); the tamperings that drop
  an A2 classifier are caught only by it.
- **Results:** `AadlReporterParityTest` 8 of 8. The replay: 86 inputs, 85 compared, 0 failures. The live parity: 122
  model directories, 121 compared (the old scanner halts on 1), no failure category.

### Step 3: the recorded run (2026-12-24)

Each class ran in its own clone of one compiled core (`out/p9a-core`), with its own temp folder and log (`-Xmx6g`).
`testmodes` was empty and `HAMR_REGEN_EXPECTED` unset. Revisions: codegen `c646691c`, test `c114f687`, INSPECTA-models
`c2e54413`, with steps 1–2 uncommitted. Logs and reports: review archive `phase9-aadl/`.

| Criterion | Result |
|---|---|
| 1 No crash, recovery fuzz | `AadlParserRecoveryTest` 8 of 8: 1,200 mutations of 60 files, no crash, nothing lossy |
| 2 Coverage | `AadlParserCorpusTest` 5 of 5: test resources 335 files, no error file, nothing recovered or uncertain, 7.25% of tokens opaque (property values and non-GUMBO annex bodies); external (CASE, AGREE, gumbo- and gumbox-case-studies, HAMR-Examples, hamr-tutorials) 451 files, no error file but Phase 5's 5 known defect files (HAMR-Examples GUMBO in an older grammar) |
| 2, 4 Oracle (DA3) | the OSATE oracle rerun (Phase 5's tools, `phase9-aadl/oracle/`): test resources 335 files compared (Phase 5: 334); external 558 compared and 5 rejected by both (the OSATE examples and its plugins' `.aadl` entries included), as in Phase 5; agreement fixtures 42 compared and 196 rejected by both, every expectation met; 0 failures (misses, extras, mismatches) in each; the self-test catches every kind of wrong record |
| 3 Recovery | inside the envelope 360 cases, missing `end` 56, outside the envelope 120, grids 580, GUMBO grids 420, no failure; scaling linear |
| 5 Parity | the replay against the frozen baseline (steps 1–2) and the live parity, both passing |
| 6 Round trip, 7 Positions | `AadlParserUnitTest` 9 of 9 |
| 9 Speed | resources (335 files) 295 ms; the 121 models the old scanner reads (305 files, with reads and its walk): new 278 ms, old 3,002 ms; the largest file (816 lines) 6 ms; a generated 10,847-line file 106 ms |
| End to end | MicrokitTests 39 of 39 (4 ignored) with each reader |

**The reports.** Of the 136 report files each run regenerated, 100 are identical. The 18 JSON reports differ only by
the robust reader's note. The 18 READMEs differ only in 130 classifier links one line later (DA1: the header's own
line), with the same end; the GUMBO subclause links are unchanged. This is exactly Phase 5's result.

### Step 4: sign-off (2026-12-24)

The owner signed off on the baseline and the step 3 recorded run, and left the Codex review to the implementer's
judgement: it runs (step 6), as for the earlier consumers, whose reviews each found a gap in the replay.

### Step 5: the switch (2026-12-25, uncommitted)

- **`Parsers_Ext.parseAadlModel`** is the robust reader: every `.aadl` file's index, projected by
  `AadlLegacyProjection`; syntax errors passed on as warnings and the recovered indexes used; a file that cannot be
  read gives a warning and is left out. The selector (`aadlParserProperty`, `HAMR_AADL_PARSER`, `aadlParser`) and the
  report's note are deleted (DA7, DA8); a leftover setting is ignored. `parseAadlModelRobust` is gone (it is
  `parseAadlModel` now).
- **Deleted with the old reader:** `ReportUtil.parseAadl` and `buildPos` (only it used `buildPos`), `ParsingUtil.scala`
  (only `parseAadl` used it, since the C switch-over), and `Parsers_Ext.tryParse` (only the AADL old path used it). No
  old reader is left in the reporter. `ReportUtil`'s model types keep their fields; their Scaladoc no longer calls the
  ambiguity and uncertainty fields robust-only. `MicrokitReporterPlugin`'s comments no longer name the selector.
- **`AadlReporterParityTest`** (DA9) keeps the replay (the baseline must exist), the fixtures and the two groups of
  tampering negatives, now against their frozen old results, and the qualified-package lookups. The selector test is
  now a test of the one reader: a file with two packages, which the old scanner halted on, is read; a syntax error is
  a warning and the recovered classifier uncertain; no note, with a leftover `legacy` setting. The generator, the live
  comparison, and the model walk are removed; the version with them is in the review archive
  (`phase9-aadl/AadlReporterParityTest-with-generator.scala`), with the old scanner (`ReportUtil-before-switch.scala`,
  `ParsingUtil.scala`) and `Parsers_Ext` before the switch.
- **`AadlParserCorpusTest`** drops the old scanner's timing; its last numbers (step 3): 3,002 ms against 278 ms for the
  new parser on the 121 models it read.
- **Docs:** the requirements' status and progress (Phase 9 done for all four consumers), the Phase 5 plan (status,
  DA4), and the TODO entry on `parseAadl` (fixed).

**The runs** (one compile into `out/p9a-core`, then the Slang type check, well-typed; each class in its own clone, temp
folder, and log, `-Xmx6g`; `testmodes` empty, `HAMR_REGEN_EXPECTED` unset; logs in the review archive,
`phase9-aadl/step5/`):

| Class | Result |
|---|---|
| `AadlReporterParityTest` | 6 of 6: the replay, 86 inputs, 85 compared (2,251 lines, 289 files), 0 failures; the eight damaged baselines fail; the fixtures; the negatives; the lookups; the one reader |
| `AadlParserUnitTest` | 9 of 9 |
| `AadlParserRecoveryTest` | 8 of 8 |
| `AadlParserCorpusTest` | 5 of 5 |
| MicrokitTests | 39 of 39 (4 ignored), with a leftover `HAMR_AADL_PARSER=legacy` |

**The reports.** The 136 report files MicrokitTests regenerated equal step 3's robust-reader reports, except that the
18 JSON reports lack the reader's note (nothing added). The leftover setting was ignored.

## Codex review of steps 1–5 (p9d)

Codex reviewed the switch-over on 2026-12-25: no P1, 2 P2, both in the replay's coverage (`codex-p9d-review.md` in the
archive). It found no defect in the baseline (every file and input hash, and all 335 resource-file occurrences
against their originals, rechecked; the walk and copy preserve the inputs and their order), the switch in
`parseAadlModel`, the deleted code's dependents (none left), the one-reader test, or the report and oracle evidence
(reproduced). It corrected the cause of the one rejection: the PCA pump model's comment containing `package `, not a
file with two packages (corrected in `approved.md` and above). The frozen values need no regeneration.

- **P2 #1: a classifier's position was not bound to its own package.** The source checks accepted a position at any
  declaration of the classifier's name, so `P::d` given `Q::d`'s position passed (the corpus has `GS::Radio` and
  `MC::Radio`).
- **P2 #2: the input the old scanner rejected (the 30-file PCA model) skipped the whole-projection check**: the replay
  only projected it, so a projection that dropped its packages passed.

**The fix:** the source check is its own model now (`SrcModel`, from the files' tokens, independently of the
projection): each package declaration, and within each package's own extent (to its `end <name> ;`, the last before
the next package, since a classifier may share the package's name, as Isolette's `isolette` does), its classifiers,
each with its file, header line, end line, and GUMBO subclauses. The projection must agree with it package by package:
the packages and their ambiguities, the classifiers and theirs, and each classifier at its own declaration with its
subclauses. The replay runs it on every input, the rejected one included, whose tamperings (237: each package and
classifier dropped, renamed, moved, its subclauses dropped, moved, or given to another, a classifier moved to a
same-named one of another package) must each be caught. On the inputs the old scanner read, a classifier moved to a
same-named classifier of another package must change the categories (5 inputs have such a pair; the first pair of
each is checked, as each check projects the model again). The replay fails if these negatives did not run.

**Results:** `AadlReporterParityTest` 6 of 6: the replay, 86 inputs, 0 failures; every negative detected; the frozen
categories and counts unchanged. Only the test changed, so the other classes and MicrokitTests keep their step 5
results. Logs: review archive `phase9-aadl/p9d/`.

