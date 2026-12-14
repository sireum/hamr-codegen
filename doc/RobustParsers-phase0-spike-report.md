# Robust Parsers — Phase 0 Spike Report (Rust/Verus, in progress)

Status: Rust/Verus item layer and C feasibility samples done (2026-12-14); Codex review pending. Implementer: Claude; reviewer: Codex (review pending).
Requirements: `RobustParsers-requirements.md` §11, Phase 0. Pins: `RobustParsers-phase0-inventory.md`.

## What exists

Slang (`// #Sireum`), module `hamr-codegen-shared`, package `org.sireum.hamr.codegen.common.parsers`:

| File | Content |
|---|---|
| `SourceText.scala` | `Span` (code-point offset + length), `SourceText` (decoded text, line-start table, span → `FlatPos` in O(log n)), `Trivia`/`TriviaKind` |
| `rust/RustLexer.scala` | Lossless Rust 2021 lexer: raw identifiers, lifetimes vs char literals, all literal forms and suffixes (including Verus `int`/`nat`/`real`), raw strings with any number of `#`, nested and doc comments, shebang, longest-match punctuation. Never halts; unterminated literals/comments and unknown characters are diagnosed and kept. Linear, using the runtime's growable `Buffer`. |
| `rust/RustIndex.scala` | Spike index model: items (one datatype for all kinds), params, fields, clauses and entries, GUMBO ids (with `synthetic`), markers (keyword and positional), placeholders, GUMBOX/contracts.rs doc ids; `allItems`, `functions`, `fnsByPath`, `gumboClauses`. |
| `c/CLexer.scala` | C feasibility sample: lossless C17 lexer (line splices removed logically with physical spans; directive lines, `_Pragma(…)`, comments as trivia; digraphs; literal prefixes) and `CTopLevel.scan`, a top-level declaration scan (function definitions/prototypes and objects; `extern "C" {` transparent). Typedef/macro handling of §6.2 is Phase 4. |
| `rust/RustItemParser.scala` | Linear delimiter pre-pass tolerant of missing/mismatched delimiters; item-level parser (fn, struct/enum/union with fields, impl with trait/self text, trait, mod, use, extern crate/blocks, const/static including Verus `ensures`-block bodies, type, macro_rules, macro calls as opaque token trees, broadcast group/use, assume_specification); `verus!` parsed transparently in Verus mode; Verus signature specs (macro form) and `#[verus_spec(…)]` clause lists (attribute form, named and single-token typed returns) through one clause scanner; GUMBO comment attachment (leading, else inside the entry), synthetic ids over following entries, marker regions per entry; GUMBOX/contracts.rs doc ids; error recovery to the next item boundary. Function bodies are token trees (Phase 1). |

Tests (plain Scala, `hamr-codegen` module, `org.sireum.hamr.codegen.test.parsers`):
`RustParserSpikeTest` (whole corpus), `RustParserUnitTest` (8 inline-source cases), and
`CParserSpikeTest` (C corpus). All 15 tests pass (run with `--out out-parsers`, since other
sessions compile into the shared `out`).

## Results (Rust/Verus)

Corpus: every `.rs` file under `jvm/src/test/resources` and `jvm/src/test/results`, found by a
direct walk (skipping `target`, `out`, `build`, `.git`, symlinks): **6,826 files, 27.9 MB,
3,484,306 tokens**.

- **No crash; exact round trip** on all 6,826 files (tokens plus trivia cover every character,
  in order, with no gap or overlap). **0 files with lexer errors.**
- **Parse errors: 0 files.** (A first run had 10, all one cause: a `{` body after a clause ending
  with the Verus postfix view `x@`, e.g. `ensures res == value@ {`, was read as an operand. Fixed.)
- **GUMBO parity with the current `RustParser`** (per function name and clause kind, the set of
  GUMBO ids; legacy rule: in `*_app.rs` only clauses inside markers): 6,395 files compared (the old
  parser fails or errors on 431), **0 files where the new parser misses an id the old one finds**,
  32 files where the new parser finds more (final run: unchanged). All 32 are `#[verus_spec(…)]` attribute-form contracts,
  which the old parser does not parse (requirements §1): an intended behavioral correction for the
  compatibility matrix (§8 step 2).
- Two bugs found by parity and fixed: an empty clause (only a placeholder comment) before the body
  swallowed the body and the next function; and a GUMBO id comment inside an entry expression
  (bridge `*_api.rs`) was missed.
- **Doc ids** over 266 GUMBOX and contracts.rs files: GUMBOX `Case/guarantee` 516,
  `Compute/assumes` 197, `Compute/guarantee` 419, `I-Assm/assume` 76, `I-Guar/guarantee` 62,
  `Initialize/guarantee` 197; contracts.rs `compute case` 288, `compute guarantee` 158,
  `compute assume` 64, `initialize guarantee` 116, `integration assume` 23,
  `integration guarantee` 23.

## Results (C feasibility samples)

- Corpus: on-disk `.c`/`.h` under the test resources (4,662 files, 1.17M tokens; the
  expected-result bundles are not extracted yet) and the sDDF and Microkit checkouts (4,897 files,
  4.76M tokens). **No crash, exact round trip, 0 files with lexer errors** on all 9,559.
- Top-level scan vs the current `CParser` (3,483 files it accepts; it fails on 1,179): 288 names it
  reports that the scan does not. Every sampled one is a false positive of the current parser: an
  empty method name and function-local variables reported as globals (`printf.c`), a typedef
  (`hamr_ScheduleUserPartitions`), and a struct member (`is_user_partition`). A first run missed
  474 more because `extern "C" {` swallowed whole headers; fixed (the block is transparent).
- Timing: lex + scan over all 9,559 files (58 MB, including reads) median 5.1–6.8 s; the current
  parser over the 4,662 resource files median 1.1–1.2 s (not comparable sets). Largest file
  `insn-flags.h` (20,460 lines): median 127–167 ms.

## Timings (Rust)

Machine: Apple M3 Max; OpenJDK 25.0.5.1; Sireum v4.20261210.faab5932 (dev). Method: two warm-up
rounds, then five timed rounds; median, min, max.

| Measure | New (lex + parse + index) | Old `RustParser` |
|---|---|---|
| Whole corpus, 6,826 files, 27.9 MB, including file reads | median 3.33–3.52 s (min 3.31, max 3.53) | median 10.0–10.7 s (min 9.96, max 10.9) |
| Largest file (1,792 lines, 145 KB), no I/O, 9 runs | median 12.2–14.2 ms | — |

Both runs' figures are shown as ranges. The largest-file figure extrapolates to well under the
one-second target for a 10k-line file (§4); the scaling series over increasing sizes and lookup
latency (§4) are still to do.

## Gaps and remaining Phase 0 work

- Legacy *positions* are not yet compared (parity above is on ids only); the compatibility matrix
  and the differential position tests come in Phase 3.
- Not yet parsed: `#[verus_spec]` on loops, calls, and locals (inside bodies: Phase 1);
  `#[cfg_attr(…, verus_spec(…))]`; `proof!`/`proof_decl!`/`proof_with!` (bodies); fn-level `with`
  and atomic specs are skipped as token trees.
- Opaque: 1,592 macro invocations (ordinary macro calls at item level), counted separately (§10).
- C: classify all 288 scan-vs-old differences (sampled ones are old-parser false positives);
  extract the bundled expected outputs into the C corpus; the scaling series.
- Effort: the item-level Rust/Verus layer took well under the spike budget; the 6–10 person-month
  estimate for the full specification is unchanged until Phase 1 measures full-body parsing.
