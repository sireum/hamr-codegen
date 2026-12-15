# Robust Parsers — Phase 1 Plan (Rust full)

Status: exit criteria met (2026-12-14); Codex review pending. Implementer: Claude; reviewer: Codex (review pending).
Requirements: `RobustParsers-requirements.md` §4, §5.1, §5.2, §5.5, §10 (criteria 1, 3, 6), §11
Phase 1. Builds on the Phase 0 spike (`RobustParsers-phase0-spike-report.md`).

## Exit criterion (§11)

Criteria 1 (no crash, including a seeded fuzz test of at least 1,000 mutations per run), 3
(recovery, within and outside the envelope), and 6 (lossless round trip) for Rust, with function
bodies, statements, expressions, patterns, and types fully parsed.

## Design decisions

1. **One shared model for every tier** (review P2, done first). Trivia kinds (C directives,
   pragmas, splices join `TriviaKind`), comment-borne metadata (markers, placeholders, edit-policy
   headers) scanned by one shared function over line-comment bodies, `Region`, `ParserLimits`, and
   one syntax-tree type live in `common.parsers`.
2. **Syntax tree.** Untyped, compact: `SyntaxNode(kind, span, firstToken, endToken, children)`.
   Tokens are not copied into the tree: a node covers the token index range
   `[firstToken, endToken)` and lists only child nodes. `kind` is a per-language `@enum`. The
   typed index (§5.5) is built from the tree; the item index of Phase 0 becomes a view of it.
3. **Bodies.** A recursive-descent statement parser and a Pratt expression parser with Rust
   precedence and associativity, the no-struct-literal restriction in `if`/`while`/`match`/`for`
   heads, closures, ranges, `?`, casts, method calls and turbofish, labels, `let … else`, and
   macro invocations as token trees. Patterns and types get their own parsers. Generic closers
   split `>>`, `>=`, `>>=` (§5.1).
4. **Verus inside bodies.** Phase 1 recombines adjacent punctuation into the Verus operators of
   §5.1 in Verus mode and parses the common forms (`proof { … }`, `assert(e) by …`, quantifiers,
   `x@`); the rest of the inventory is Phase 2. Anything unparsed becomes an `Opaque` or
   `Recovered` region, never an exact declaration.
5. **Bindings and scopes.** `Scope(id, kind, span, parent)` per function, closure, block, match
   arm, and loop; `Binding(name, nameSpan, patternSpan, scope, kind, mutable, mode)` for
   parameters, `let`, closure parameters, `if let`/`while let`/`for`, and match-arm patterns,
   including destructuring and shadowing. Lookups: `parameters(fn)`, `locals(fn)`,
   `bindings(scope, name)`, `symbolAt(offset)`.
6. **Recovery.** Statement-level resynchronization at `;` and `}` of the current block;
   expression-level at the nearest enclosing delimiter; every loop advances or consumes a finite
   budget; expression and pattern nesting share `ParserLimits.maxNesting`.
7. **Fuzz and recovery tests** (criteria 1, 3): seeded mutations of corpus files (truncation,
   byte deletion, insertion of `{`, `}`, `(`, `/*`, `"`, garbage), at least 1,000 per run; checks:
   no exception, lossless, diagnostics present when the source changed syntax, and for
   in-envelope edits every other item intact with shifted spans.

## Steps

1. Shared model: trivia kinds, metadata scan, `SyntaxNode` (+ C lexer on shared trivia).
2. Types and patterns.
3. Expressions (Pratt) and statements; block bodies; item index re-derived from the tree.
4. Bindings and scopes; lookups.
5. Recovery hardening; fuzz and recovery tests; corpus run (0 body errors on HAMR-generated Rust
   is the goal; Verus-only body constructs not yet handled are reported as opaque, not errors).
6. Report; Codex review.

## Results (2026-12-14)

Code: `common/parsers/CommentMeta.scala` (shared markers, placeholders, edit-policy headers,
`SyntaxNode[K]`), shared `TriviaKind` (C directives, pragmas, splices), `CMeta` for C, and
`rust/RustBodyParser.scala` (bodies, Pratt expressions with Verus operator recombination,
patterns, types as nodes, scopes, bindings). `RustItemParser.parseFn` parses every body and the
items nested in it; `RustIndex` adds `parameters`, `locals`, `bindings(scope, name)`, `allScopes`,
`allBindings`, and `symbolAt`. Body diagnostics are returned as data and reported by the item
parser (a reporter stored in a second `@record` would be deep-copied and lose its messages).

Exit criteria, all passing (`RustParserRecoveryTest`, `RustParserSpikeTest`, `RustParserUnitTest`):
- **1, no crash:** seeded fuzz, 1,200 mutations of 60 corpus files (truncations, deletions, and
  insertions of delimiters, comment/string openers, NUL, BOM, non-ASCII, Verus operators):
  0 exceptions, 0 lossless failures, about 4 s.
- **3, recovery:** inside the envelope (garbage inserted into one function body, 60 files): every
  other top-level function keeps its name, positions shift by exactly the inserted length, an
  equal-length edit shifts nothing, and none is marked uncertain. Outside the envelope (an
  unterminated `/*`, a deleted body `}`; 60 files): a diagnostic, lossless, items before the damage
  unchanged, and no later function reported as exact.
- **6, round trip:** lossless with exact trivia attachment on all 6,826 corpus files and 2,151
  bundled entries.

Corpus with full body parsing: **0 errors** on all 6,826 `.rs` files and the 2,151 bundled
generated files (two Verus postfix `->field` uses were the only gap found, fixed). GUMBO parity is
unchanged (0 missed, multiplicity exact). Timing: corpus 3.8 s vs the old scanner's 9.7 s;
scaling 7.5–9.8 µs per line up to 28,688 lines. Unit tests pin parameters (including tuple
destructuring), shadowed `let`s, struct-pattern fields, `let … else`, `if let`/`while let`/`for`/
closure/match-arm bindings (with `|` alternatives), labels, nested items, match-arm scopes via
`symbolAt`, turbofish `>>`, and Verus body forms (`let ghost`, `proof { … }`, quantifiers,
`for x in it: …` with invariants, `is`, `->`, `&&&`).

Verus at the pin (`vstd` + `examples`, 288 files): lossless on all; files with errors rise from
14 (item level) to 86 with bodies parsed (102 before two Rust fixes: Verus loop specs before a `loop` body, inner attributes `#![…]` in expressions), all Verus body syntax scheduled for Phase 2 against the
inventory: `assert(…) by …`, `assert forall … implies … by`, `broadcast use` as a statement,
`atomically` call sites and signatures, `=~~=`/`!~~=`, `global` items, generic
`assume_specification`. These are recovered regions with diagnostics, never exact declarations.

Not yet in Phase 1 (moved to Phase 2/3 as planned): typed per-kind index API replacing the single
`RustItem` datatype; type structure beyond a token-range node.

