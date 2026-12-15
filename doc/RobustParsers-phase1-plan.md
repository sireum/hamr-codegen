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


## Codex review p1 fixes (2026-12-15)

Codex reviewed everything since its Phase 0 review (`codex-p1-review.md` in the review archive):
1 P1, 13 P2, 3 P3; its p0 findings 1–7 were confirmed fixed. All 17 are fixed, each parser bug with
a regression test built from the review's minimal input (`RustParserUnitTest`).

- **Recursion budget (P1).** `ParserLimits` is now a per-parse value (`ParserLimits.default`,
  `RustItemParser.parseWith`). One budget covers item, block, expression, pattern, and type
  nesting, started at the enclosing item depth; `else if` chains, expression attributes, and `let`
  chains are iterative, and binding walks use explicit stacks. 5,000-deep patterns, blocks,
  `else if` chains, attributes, `&` types, and `&&` chains parse without stack overflow.
- **Recovery accounting.** Every skipped range in arrays, indexes, argument lists, struct literals
  and patterns, pattern lists, closure parameters, match arms, and parameters gets a diagnostic and
  a `Recovered` region. A function signature that reaches neither a body nor `;` resynchronizes at
  the next item boundary (`fn a() junk fn b() {}` keeps `b`). An unclosed opener's `Uncertain`
  region now ends with its enclosing group; an item is uncertain when it starts in such a region or
  its own extent runs into one (`struct S { x: u8` at EOF), while damage confined to a body leaves
  the declaration exact.
- **Generic closers.** The lexer emits `>` alone; `>=`, `>>`, `>>=` are recombined from adjacent
  tokens like the Verus operators, so `Vec<u8>=v` and `f::<u8>>1` keep their operators. `<<` opens
  two generic lists (`Option<<I as Iterator>::Item>`).
- **Types are parsed structurally** (prefixes, groups, `impl`/`dyn` bounds, fn pointers, paths with
  generic arguments and `Fn(…) -> T`), still kept as one `Type` node; `+` continues a type only
  where bounds are allowed, so `x as u8 + 1` is an addition. Return types use the same parser
  (Verus `-> tracked T` included).
- **Statement boundary rule** (syn `parse_with_earlier_boundary_rule`): a statement starting with a
  block-like expression ends at its block unless `.`, `?`, or Verus `->` continues it.
- **Operator restrictions** (syn `precedence.rs`): a range is never the left operand of another
  operator; `<==>` is non-associative, and so are comparisons in plain Rust (Verus allows chained
  comparisons).
- **Bindings from pattern structure.** `bindNode` walks pattern nodes: type annotations are never
  bindings, `mut` is the binding's own (not `&mut` or `ref mut`), `self` receivers bind as
  parameters, and parameters (now the whole parameter, type included) are parsed for bodyless
  functions too, in a function scope covering signature and body (`BodyResult.nodeOpt`).
- **Lookups.** `symbolAt` returns a `RustArtifact` (binding, clause entry, clause, parameter, field,
  or item) and the innermost scope (on equal spans the nested one); `bindings(scope, name)` is a
  memoized map; `RustIndex.tokens` keeps the token stream that syntax nodes index.
- **Clause entries** of list-shaped clauses (`requires`, `ensures`, `default_ensures`, `returns`,
  the loop invariants) end where expression parsing ends, so `p::<u8, u16>()` is one entry; clauses
  with their own grammar (`with`, `recommends … via`, `decreases … when … via`,
  `opens_invariants`, `no_unwind`) are still scanned (Phase 2). A failing entry is diagnosed and
  recovered with the spike's scanner.
- **Linear construction.** Statements, arguments, arms, items, entries, clauses, fields,
  attributes, regions, doc ids, scopes, and bindings accumulate in buffers; markers are looked up
  through a sorted index with parent links (`MarkerIndex`). A construction test parses N and 4N
  flat statements, `let`s, items, fields, markers, malformed lines, `&&` chains, and clause
  entries: every ratio is near 4.
- **Comment metadata.** Markers, placeholders, and headers are recognized only on whole lines and
  never from indented description lines; positional markers pair identical lines; headers must
  start with a known phrase. A GUMBO id inside an expression keeps its description lines.
- **C lexer.** A splice between tokens is leading trivia of the next token (only a splice inside a
  token stays in it); an unterminated `_Pragma(` is diagnosed and stops after its string operand.
- **Rust whitespace** is `Pattern_White_Space` (U+0085, U+200E, U+200F, U+2028, U+2029 included).
- **Tests.** The recovery test checks every declaration (nested ones included, kind, path, span,
  name) after garbage, a stray `)`, an unclosed `(` bounded by the body, 2,000-deep nesting, and a
  real equal-length edit (284 cases), plus regions staying in the damaged function; outside the
  envelope it also requires the damaged function to be uncertain. GUMBO parity compares ordered id
  sequences per owner (matched by name and source order) and, where the legacy position is
  calibrated, id and clause-end positions (658 pairs); it counts the legacy gaps it skips:
  attribute-form clauses (78), markers other than `BEGIN MARKER …` (1), and owners whose legacy
  positions drift (TODO.md). (Its "same-named methods" exemption was too broad; see the p2 fixes.) Doc ids must
  exist in every doc-commented GUMBOX/contracts file and name an existing owner. C lexer errors
  must be zero, and every legacy C difference must be classified.
- **Docs.** The Verus inventory's `struct_with_invariants!` row now records the `with (…)` names
  bound in the predicate and the bare-identifier restriction; the Phase 0 report's test count is
  corrected (25).

Results: all 42 parser tests pass. Corpus 6,826 files and 2,151 bundles with 0 errors; Verus at the pin
82 of 288 files with errors (mostly Phase 2 syntax; some were `const exec fn` and `!is`, found later: `assert … by`, `assert forall`, `broadcast use`,
`atomically`, `=~~=`, `global`, atomic signatures), down from 86.

## Codex review p2 fixes (2026-12-15)

Codex re-reviewed the p1 fixes (`codex-p2-review.md`): the original examples are repaired; 7 P2 and
2 P3 remained or were introduced by the fixes. All nine are fixed, each with a regression test.

- **Item recovery** (incomplete: see the next section, which replaced it). A damaged item no longer
  swallows a plain `fn` after it, even with nothing between them (`fn a() fn b() {}`). The same gap existed for `use`, `mod`, `type`, `struct`, `trait`, `impl`,
  `const`, and `static`: their header and tail scans now stop at an unmistakable item start
  (`isStrongItemStart`), and a missing `{` or `;` or name is diagnosed with a recovered region.
- **Verus types.** `proof_fn<G>[options](…) -> T` types, and `tracked` return modes at every level
  (`returnTypeEnd`, shared by signatures, fn pointers, `Fn(…)` sugar, and closures); a missing type
  after `->` is diagnosed.
- **Match arms** use the same earlier-boundary entry point as statements (`boundaryExpr`).
- **Clause entries.** A block after a comma is an entry when a comma follows it, else the body.
- **Lookup maps** are chained hash indexes built in place (`ChainIndex`). The review pointed at
  repeated names; distinct names were quadratic too, because the persistent library maps copy their
  table on every insertion.
- **C `_Pragma`** is parsed as `_Pragma ( string )` with any trivia and splices between and inside
  its parts; a malformed one ends after its last well-formed part.
- **One nesting budget** continues through items nested in bodies, and return-type nesting regions
  reach the index.
- **Parity oracles.** GUMBO owners are matched inside their enclosing declaration, in source order;
  one to one; the 790 containers inside modules and function bodies, which the legacy scanner does
  not index, are counted, and its reading of `extern "C" fn f() {` and `extern crate c;` as extern
  blocks (1,008) is modelled explicitly. No same-named methods collapse in the corpus: the 6 names
  exempted before were not collapses (e.g. a module function sharing a top-level name). Doc ids
  (2,139) equal an independent text oracle, owner included. C differences are classified by an
  independent character mask instead of the new lexer.

Results: all 47 parser tests pass. Corpus 6,826 files and 2,151 bundles with 0 errors; parity 51,120
functions matched, 0 failures; fuzz 1,200 mutations, 0 crashes; lookup-map construction 4N/N ratios
3.1–5.4; Verus at the pin unchanged at 82 of 288 files with errors (mostly Phase 2 syntax).

## Claude review of the p2 fixes (2026-12-15)

A fresh Claude reviewer, able to run inputs through the compiled parser, found 3 P1, 7 P2, and 4 P3
(`claude-review-p2-fixes.md` in the review archive). Its main point: three rounds had found the same
class of defect because every scan decided for itself where an item or a generic list ends. Those
scans are gone:

- **`RustStream`** is one read-only token view with precomputed delimiter matches and *angle*
  matches (`matchAngles`, one linear pass; a list never spans a `;` or a block, and `{` after `<`,
  `,`, `=` is a const argument). It holds the only definition of where an item starts
  (`beginsItem`), attributes, visibility, and qualifiers included, and of which words are reserved.
- **`RustBodyParser.itemHead`** parses the header of every item kind by its grammar (types, bounds,
  where clauses, clause entries, and constant initializers with the real type and expression
  parsers) and determines the item's extent. The item parser and function bodies both use it, so
  nested items end where top-level ones do. A missing part is diagnosed and recovered, and the item
  is meant to end at its own terminator or at the next item, whichever comes first (the next section
  lists where it did not yet).
- Reserved words are no longer accepted as types, paths, or patterns, and an error node does not
  consume a separator or an item keyword.
- An unclosed generic list is always diagnosed, recovers after its first argument, and does not merge
  the parameters or fields after it. Member types of structs, unions, and enums are checked.
- Valid syntax that was misread: `const exec fn` and `const proof fn`, braces in generic lists,
  spec keywords as path segments, `!is`/`!has`, `proof_fn` closures, `for<'a>` closures, half-open
  patterns, attributed match arms, inner attributes in `match` bodies and before nested items,
  `S { a, .. } = x`, generic `assume_specification` with its clauses, `broadcast use` statements.
- Tests: the deletion grid is permanent (28 items with each token deleted, before 20 kinds of next
  item, at the top level, in an impl, and in a body: 14,880 cases, next item always intact; it only
  deletes, and never a delimiter); calibration of legacy positions uses the text, not the new parser's span; parity
  exclusions are bounded; doc-id owners are compared by position; `CMask` knows `(*name)`
  declarators and conditional branches.

Results: all 51 parser tests pass. Corpus and bundles 0 errors; parity 51,120 functions, 0 failures.
Verus at the pin: 70 of 288 files with errors, all from `assert … by`, `assert forall`,
`atomically`, `=~~=`, `global`, and atomic signatures. On 4,000 other files (cargo
registry, Verus sources) the only remaining errors outside Verus syntax are nightly-only Rust
(`gen`/`try` blocks, default field values) and `box` patterns, which §5.1 requires (fixed next).

## Claude review of the header rewrite (2026-12-15)

A second fresh reviewer compared the rewrite with real `syn` and `verus_syn` on about 62,000 files and
ran about 2.8 million damaged inputs (`claude-review-header-rewrite.md`; its tools are in
`review3-tools/` in the review archive). On valid files, about 3.3 million items had no wrong name,
kind, end, return type, header, or field list. It found 5 P1, 9 P2, and 6 P3, mostly in recovery that
the deletion grid cannot see. All 20 are fixed:

- **Certainty.** A stray closer makes what precedes it in its group uncertain (an opener may be missing
  there, or an earlier closer may have ended the wrong group); before, only unclosed openers did.
- **Item starts** are computed once per token (`RustStream.itemStarts`). `impl` counts after any token
  except where a type may start, and an item start is never taken as a name, path segment, operand,
  field, or pattern (`pub fn` before `proof fn next`); attributes stay with the next item.
- **Unclosed groups.** An unclosed `(` or `[` stops at the next item, an unclosed parameter list at the
  rest of its header, and an unclosed member list at the next item, so the items after it are indexed,
  as uncertain. Generic lists never pair across an item start.
- **Constants own their initializers.** Items, scopes, and bindings in `const _: () = { … };` are
  indexed; they were lost without a diagnostic.
- **Smaller recovery:** a missing closure `|` ends the parameters at what cannot be one; statement
  recovery stops at `let`; a missing comma between two `name: T` members keeps both; at most
  `ParserLimits.maxReported` errors per file go to the reporter (it copies its list per report), and
  all are counted.
- **Valid syntax:** item macros with a leading `::`; `m! { … }` as a whole statement; `if let` guards;
  closure heads in any legal combination (`for<'a> async move`, `move proof_fn[…]`), closure and loop
  contracts parsed as clauses in expression context, and a block body after `->` or a contract; bullet
  lists as one `BulletList` node; `box` patterns; `pub (crate::A, u8)` in tuple structs; `args: ...`;
  `Self` patterns; attributed, `ref`, and `name @ pattern` parameters in `RustParam`.
- **Tests:** the edit grid inserts, deletes, and replaces tokens, delimiters included, at every
  position of 28 kinds of item before 21 kinds of next item in three contexts: 539,280 cases. The next
  item is either exactly what it was (458,598) or inside an uncertain region with a diagnostic
  (80,682); none is wrong but exact. The grid found a crash and two pairing errors in these fixes
  while they were written.

Results: all 56 parser tests pass. Corpus and bundles 0 errors; parity 51,120 functions, 0 failures;
Verus at the pin unchanged at 70 of 288 files with errors (Phase 2 syntax). Against `syn` and
`verus_syn` on the reviewer's five lists (62,578 files; those either parser rejects are skipped):
3,328,721 items, none missing, with no difference in names, ends, parameters, or return types. The 783
items we find and its dump does not are all inside constant initializers, which the dump skips.

## Claude review of the committed state (2026-12-15)

A third fresh reviewer took commits `323930e0` and `ac761781` and looked where the earlier reviews had
not: scopes and bindings, clause lists, lookups, tree shapes, growth, and the Phase 2 plan
(`claude-review-phase1-checkpoint.md`, tools in `review4-tools/`). Its own resolver over `syn` agreed with
our scopes and bindings on every corpus file. It found 3 P1, 7 P2, and 8 P3, all in recovery or in
silence about damage, except one misread valid form (`let tracked (a, b) = …`). Fixed:

- **Clause lists.** An entry that does not parse resumes after what was parsed of it (repeating
  `loop invariant` took exponential time). A stray `,`, `;`, or closer is skipped, and a misspelled or
  missing first keyword loses only the entries before the next one, with a diagnostic. A GUMBO id
  comment starts an entry, so a missing comma, or a bracket left open before it, keeps both ids. It does
  not split where an operator joins the parts: those are one entry, and an id that labels nothing gives
  a warning.
- **Unclosed groups** end at a `;` or `let` statement as well as at an item, also struct literals; an
  `impl Trait` type in one is told apart from the next item.
- **Inside closed groups** the contents of generic lists, tuple, array, and function types, qualified
  paths, `use` groups, and discriminants are now checked, and a parameter without a type, an empty list
  element, and a missing `;` after `m!(…)` are diagnosed.
- **Member lists** split before any member that follows without a comma, also after a receiver or a `;`.
- **Smaller:** lexer errors are capped like parser errors; `symbolAt` gives an item its own scopes only;
  `t.0(x)` calls a field; only loops take a contract after their condition; descriptions are the indented
  lines after an id; `*/` is not part of a doc id; `path::verus! { … }` is transparent.
- **Tests:** a contract grid (4,798 one-token edits in both forms; no id lost silently), scopes of every
  binding construct, growth on 6,000 repeated motifs, damage inside groups, and unclosed statements.

The stack margin (the last P3) is now a test: 36 constructs, nested 400 deep and closed, reach the nesting
limit and fit the JVM's default 1 MB thread stack.

Results: all 65 parser tests pass; corpus and bundles 0 errors, parity 51,120 functions with 0 failures,
Verus at the pin unchanged at 70 of 288 files. Against `syn` and `verus_syn` on the same 62,578 files:
no file they accept gained an error, and no item is missing. Bindings and scopes equal the reviewer's
resolver except for `matches` bindings (Phase 2), nightly `box` patterns, and where the scope of a
bodyless function ends; the 395 wrong modes are gone. Of one-token edits that `syn` rejects, we accept
111 without a diagnostic in plain Rust (of 16,751 edits; 1,040 before) and 1,221 in Verus (of 23,540;
2,274 before), mostly in clauses that are only scanned until Phase 2. The corpus parses in 5.4 s (old
parser 10.0 s).

## Codex review p3 (2026-12-15)

Codex reviewed everything since its p2 review, the uncommitted work included (`codex-p3-review.md`, on the
state saved in `codex-p3-snapshot/`): 0 P1, 8 P2, 2 P3. Each was checked by running it. All are fixed except
one example that is valid: `fn f() -> A + {}` (a trailing `+` ends a bound list; `syn` and `verus_syn`
accept it).

- **Linear time.** Looking for the next member after damage no longer rescans prefixes (`mut mut …` was
  quadratic). Label warnings are capped like errors, and descriptions are collected in a buffer.
- **Verus types.** `spec_fn(x: u8)` and `FnSpec(x: u8)` may name their parameters and need parentheses; a
  `proof_fn` type with both a type argument and options is diagnosed. A Phase 1 test had required that
  invalid form.
- **`path::verus! { … }`** is transparent in function bodies too.
- **Labels.** Every GUMBO id comment that ends up without an entry of its own gets a warning, also one that
  directly precedes another label. Among 7,246 real files, four have such labels.
- **Missing parts** that were accepted: the path of `use` (also in a group), the name of `extern crate`, and
  the type of a `const` parameter.
- **Tests.** The edit grid compares whole item records (types, names, positions, fields) and requires that a
  changed item is uncertain; until now that claim was stronger than the test. The contract grid compares
  owner, clause, label, text, position, marker, and number of entries. New: growth of time for eight shapes,
  nesting that really reaches the limit, and the C classifier's own test, which now knows `int (f)(void)`.

Results: all 66 parser tests pass; corpus, bundles, parity, and the Verus corpus as before. Against `syn` and
`verus_syn` on the 62,578 files, again no file they accept gained an error and no item is missing.
