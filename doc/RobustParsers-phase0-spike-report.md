# Robust Parsers — Phase 0 Spike Report (Rust/Verus, in progress)

Status: Phase 0 complete (2026-12-14); Claude-subagent review applied (see *Review*); Codex review pending. Implementer: Claude; reviewer: Codex (review pending).
Requirements: `RobustParsers-requirements.md` §11, Phase 0. Pins: `RobustParsers-phase0-inventory.md`.

## What exists

Slang (`// #Sireum`), module `hamr-codegen-shared`, package `org.sireum.hamr.codegen.common.parsers`:

| File | Content |
|---|---|
| `SourceText.scala` | `Span` (code-point offset + length), `SourceText` (decoded text, line-start table, span → `FlatPos` in O(log n)), `Trivia`/`TriviaKind`, `Region`/`RegionKind` (opaque, recovered, uncertain spans), `ParserLimits` (nesting limit 128, stack search bound 256) |
| `rust/RustLexer.scala` | Lossless Rust 2021 lexer: raw identifiers, lifetimes vs char literals, all literal forms and suffixes (including Verus `int`/`nat`/`real`), raw strings with any number of `#`, nested and doc comments, shebang, longest-match punctuation. Never halts; unterminated literals/comments and unknown characters are diagnosed and kept. Linear, using the runtime's growable `Buffer`. |
| `rust/RustIndex.scala` | Spike index model: items (one datatype for all kinds), params, fields, clauses and entries, GUMBO ids (with `synthetic`), markers (keyword and positional), placeholders, GUMBOX/contracts.rs doc ids; `allItems`, `functions`, `fnsByPath`, `gumboClauses`. |
| `c/CLexer.scala` | C feasibility sample: lossless C17 lexer (line splices removed logically with physical spans; directive lines, `_Pragma(…)`, comments as trivia; digraphs; literal prefixes) and `CTopLevel.scan`, a top-level declaration scan (function definitions/prototypes and objects; `extern "C" {` transparent). Typedef/macro handling of §6.2 is Phase 4. |
| `rust/RustItemParser.scala` | Linear delimiter pre-pass tolerant of missing/mismatched delimiters; item-level parser (fn, struct/enum/union with fields, impl with trait/self text, trait, mod, use, extern crate/blocks, const/static including Verus `ensures`-block bodies, type, macro_rules, macro calls as opaque token trees, broadcast group/use, assume_specification); `verus!` parsed transparently in Verus mode; Verus signature specs (macro form) and `#[verus_spec(…)]` clause lists (attribute form, named and single-token typed returns) through one clause scanner; GUMBO comment attachment (leading, else inside the entry), synthetic ids over following entries, marker regions per entry; GUMBOX/contracts.rs doc ids; error recovery to the next item boundary. Function bodies are token trees (Phase 1). |

Tests (plain Scala, `hamr-codegen` module, `org.sireum.hamr.codegen.test.parsers`):
`RustParserSpikeTest` (whole corpus), `RustParserUnitTest` (8 inline-source cases), and
`CParserSpikeTest` (C corpus), with `ParserCorpus` extracting the expected-result bundles. All 25 tests pass (run with `--out out-parsers`, since other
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
- **Bundled generated Rust** (expected-result bundles, §10 corpus construction): 2,151 entries,
  1,153,841 tokens, round trip exact, 0 lexer or parse errors.
- **Verus at the pin** (`git archive d17fbd0 source/vstd examples`, 288 `.rs` files, run with
  `-Dverus.corpus=<dir>`): lossless on all 288; 274 (95%) with no item-level error. The 14 others
  are Verus constructs the spike does not handle yet, all in the Phase 0 grammar inventory and
  scheduled for Phase 2: atomic-spec signatures (`atomically (…) { … }` with its clauses,
  `examples/atomic_increment.rs`, `logatom.rs`, `helping.rs`), `global` layout items (`const.rs`),
  `assume_specification` with generic parameters before `[` (8 `vstd/std_specs` and resource files,
  `bytes.rs`), and a bullet `&&&` at item level in a macro-form spec (`syntax.rs`).
- **Doc ids** over 266 GUMBOX and contracts.rs files: GUMBOX `Case/guarantee` 516,
  `Compute/assumes` 197, `Compute/guarantee` 419, `I-Assm/assume` 76, `I-Guar/guarantee` 62,
  `Initialize/guarantee` 197; contracts.rs `compute case` 288, `compute guarantee` 158,
  `compute assume` 64, `initialize guarantee` 116, `integration assume` 23,
  `integration guarantee` 23.

## Results (C feasibility samples)

- Corpus: on-disk `.c`/`.h` under the test resources (4,662 files, 1.17M tokens), the sDDF and
  Microkit checkouts (4,897 files, 4.76M tokens), and the generated C in the expected-result
  bundles (3,479 entries). **No crash, exact round trip, 0 lexer errors** on all of them.
- Top-level scan vs the current `CParser` (3,483 files it accepts; it fails on 1,179): 287 names it
  reports that the scan does not, **every one classified as a false positive of the current parser**:
  function parameters 114, function-local variables and struct members 130, empty names 39,
  typedef names 3, a name inside a multi-line `#define` 1. Two scan fixes came from this
  comparison: `extern "C" {` swallowed whole headers (now transparent), and a bare macro
  invocation without `;` (`ROUND_TRIP_CHECK(…)`, §6.2 macros as syntax) hid the next function.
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

Linear in the input: every pass is O(n) except bounded searches (delimiter and marker stacks at
most `maxSearch` = 256 deep; item nesting at most `maxNesting` = 128). Ranges cover several runs.
**Scaling** (largest file repeated, parse + index, no I/O): 1,793 lines
12.6 ms; 3,586 lines 26.7 ms; 7,172 lines 54.1 ms; 14,344 lines 111 ms; 28,688 lines 226 ms, a
steady 7.0–7.9 µs per line, so linear and well under the one-second target for 10k lines (§4).
**Lookups** on a built index (118 functions): `fnsByPath` 163 ns per call (a memoized map, built
once), `gumboClauses` 320 ns per call.

## Gaps and remaining Phase 0 work

- Legacy *positions* are not yet compared (parity above is on ids only); the compatibility matrix
  and the differential position tests come in Phase 3.
- Not yet parsed: `#[verus_spec]` on loops, calls, and locals (inside bodies: Phase 1);
  `#[cfg_attr(…, verus_spec(…))]`; `proof!`/`proof_decl!`/`proof_with!` (bodies). Prover `by(…)`
  and atomic specs are skipped as token trees; fn-level `with` goes through the entry scanner as a
  `with` clause (its erased parameters are not yet indexed as parameter-like artifacts).
- Shared base, status: spans, source text, Rust trivia, regions, and limits are shared; the C
  sample still has its own trivia types, marker scanning is Rust-only, and there is no shared
  syntax-tree type yet (the item index is the only tree). Phase 1 makes these shared before the
  Rust body parser and before Phase 4, so every tier uses one trivia, marker, and tree model.
- Known gaps from the review, left for Phase 1/2 (with fixtures then): a body after a clause
  ending in `>` or a `matches` struct pattern (macro form) is misread; a tuple-pattern named
  return in `#[verus_spec]` drops its clauses; list building with `:+` in item loops is quadratic in
  the item count (not the input size), and `markerAt` is O(entries × markers).
- Opaque: 1,592 macro invocations (ordinary macro calls at item level), counted separately (§10).
- C scaling series (only the largest-file time is recorded) and position comparison are left to
  Phase 4.
- Effort (revised, as the exit criterion asks): the spike's item level, lexers, index, and corpus
  tooling took about a day of implementer time, well under the 1–2 week budget, and showed no
  feasibility risk in Slang (linear lexing, recovery, 3× faster than the old scanner). The large
  remaining costs are unchanged in kind: full Rust bodies/expressions/patterns with recovery
  (Phase 1), the Verus inventory's 106 productions (Phase 2), C typedef/conditional handling
  (Phase 4), and the structural tier. Revised estimate: 4–7 person-months for the full
  specification (down from 6–10), to be re-checked after Phase 1.

## Review (Claude subagent, 2026-12-14)

An independent read-only review (`claude-review-phase0.md`, archived with the briefs) found 4 P1,
6 P2, and 11 P3 issues. Fixed: an unclosed `{` was silent (now reported, its region marked
uncertain, later items flagged `uncertain`); an unbalanced `(` in `#[verus_spec]` ran past the
attribute; indented GUMBO description lines were read as ids or markers (now, as in the legacy
parser, ids and markers have at most one space after `//`); the C scan could index −1 on `= x;`;
no nesting limit (now 128, reported, opaque beyond); quadratic stack searches for unmatched closers
and END markers (bounded); `struct S<T> where T: Fn(u8) {…}` read as a tuple struct; doc comments
after an attribute missed; string literals in C directive lines; byte-order marks; named arguments
for calls with more than three arguments. Tests now assert 0 corpus parse errors, exact GUMBO id
multiplicity per function and clause kind, and lossless trivia attachment (not only coverage).
The C "old false positive" categories are a heuristic classification (brace depth, directive
lines, parameter position from the new lexer), checked by hand on samples. Inventory rows: `ghost`
in `atomic_with_ghost!` and `on`/`is` in `struct_with_invariants!` are effectively optional at
the pin (corrected).
