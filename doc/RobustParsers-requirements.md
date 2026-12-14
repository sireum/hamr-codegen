# Robust Parsers for HAMR Inputs and Outputs — Requirements

Status: requirements, not started (revised 2026-12-14 after four Codex review rounds; scope widened the same day to a parser family, with further languages listed as future work in §12). Audience: an implementing agent (Codex) and its reviewer.

## 1. Background

HAMR codegen reads models and writes code, build files, and configuration in many
languages, and users edit much of what it writes. Tools that link models to code (the
Microkit reporter, attestation, and future checks of user edits) need to locate artifacts in
all of these files. This document specifies a family of parsers for the languages in the
table below, built on one shared architecture (§4). Codegen also writes other languages
(Slang/Scala, shell and `.cmd` scripts, INI, Java properties, Device Tree, DOT, SMT-LIB,
C2PO); those are potential future work (§12), not part of this specification.

| Tier | Languages | Section |
|---|---|---|
| Full | Rust + Verus, C | §5, §6 |
| Structural | AADL (with GUMBO), C++, Python, XML, JSON, TOML, CMake, Makefile, ROS 2 `.msg`, CAmkES ADL | §7 |
| Adapter | SysML v2 (with GUMBO), via the existing hamr/sysml front end | §7.11 |

A *full* parser parses every construct of its language, including function bodies and
expressions. A *structural* parser builds the same lossless token stream, recovery, and
positions, but its tree and index cover declarations and structure only; bodies and
expressions may stay balanced token trees (§4, *Tiers*). The *adapter* indexes the AST that
hamr/sysml already produces instead of parsing.

The Rust and C parsers replace existing scanners. HAMR's Microkit reporter
(`MicrokitReporterPlugin`) locates artifacts in generated and user-edited code: Rust
functions, impls, traits, structs, fields and constants; the GUMBO
contract clauses inside Verus `requires`/`ensures`; marker regions; and C functions and
shared-memory variables. It does this with two hand-written character scanners in
`jvm/src/main/scala/org/sireum/hamr/codegen/microkit/plugins/reporting/`:

| File | Size | Produces |
|---|---|---|
| `RustParser.scala` | ~1,000 lines | `RustContainers.RustFile` |
| `CParser.scala` | ~300 lines | `CContainers.CFile` |
| `Parsers_Ext.scala` | | `Parsers.parseRust` / `Parsers.parseC` entry points (`tryParse` wraps them) |

These scanners match keywords character by character and balance braces. Syntax they were
not written for either makes them fail or is silently skipped character by character, so
an artifact can go missing without a diagnostic. That is a problem for the
user-modifiable files (`*_app.rs`, user C), where the syntax is open-ended. They also do
not parse `#[verus_spec(…)]` contracts at all (`RustParser` starts contract parsing only
after it reaches `fn`).

Two other ad hoc readers exist: `ReportUtil.parseAadl` scans `.aadl` files line by line for
packages, components, and GUMBO annex positions (and asserts on surprises), and
`MSDParser` reads the Microkit system description XML through the JDK SAX parser. §7
replaces both.

**Goal:** provide more robust, very fast replacements for the C and Rust parsers codegen
currently uses, and structural parsers for every other language in the table. The new
implementations need not be based on the existing scanners.
They must recover from malformed or unfamiliar source and expose exact source locations
for generated artifacts and user edits: functions, structs and their impl blocks, methods,
fields, parameters, local variables, contract clauses, and marker regions.

Typical queries include "where is GUMBO guarantee `latch` in `d1p_dst_app.rs`?", "where is
method `timeTriggered` of `impl d1p_dst`?", "which impl blocks syntactically name this
struct?", and "where is local variable `x` declared in this function/block?" Rust artifact
and GUMBO lookup must work for **both `verus! { ... }` macro syntax and
`#[verus_spec(...)]` attribute syntax**, including files mixing the two.

The symbol table is a source artifact index. Locating declarations and syntactically
matching a struct to impl self-type text do not require semantic name or trait resolution.
Robustness, lookup accuracy, and speed are the priorities; recovery must never fabricate
an exact declaration location from an opaque or ambiguous region.

**Scope is deliberate.** Full body/expression/pattern parsing, the local-binding index,
broad C11/C17 + GCC coverage, the `vstd` coverage target, and structural parsers for
languages no tool reads yet go beyond what `MicrokitReporterPlugin` consumes today. That is a product decision: the result is meant
to be a general HAMR source index, not only a reporter back end. Do not trim scope to the
reporter's current lookups.

## 2. Hard constraints

1. **No new external dependencies.** Use only what Sireum already ships. That rules out
   tree-sitter, Eclipse CDT, the ANTLR4 tool, syn/rust-analyzer (Rust programs), and any new
   ivy dependency. Do not use the ANTLR4 or ANTLR3 runtimes either: the parsers must be
   plain Slang. The one exception is the SysML adapter (§7.11), which reuses the existing
   hamr/sysml front end (itself built on the ANTLR4 runtime Sireum already ships) rather
   than adding a parser. The JDK XML parsers (SAX/DOM/StAX) are not used either: the XML
   parser must be lossless and platform-neutral.
2. **Hand-written recursive descent in Slang** (`// #Sireum` files), with Pratt (precedence
   climbing) parsing for expressions. Do not use Sireum's LL(k) parser generator: it has no
   error recovery and its fixed-k prediction cannot handle Rust. Line-oriented formats
   (`.msg`, Makefile) may use a hand-written line/token scanner in place of recursive
   descent where that is simpler, under the same §4 rules.
3. **Location:** module `hamr-codegen-shared`
   (`shared/src/main/scala/org/sireum/hamr/codegen/...`), so the parsers are
   platform-neutral. Suggested packages: `...codegen.common.parsers.<language>` (`rust`, `c`,
   `cpp`, `aadl`, `python`, `xml`, `json`, `toml`, `cmake`, `make`, `rosmsg`, `camkes`,
   `sysml`), with the shared token/trivia/tree/diagnostic infrastructure in
   `...codegen.common.parsers`. The lexers, parsers, trees, and symbol tables live
   there. The adapters to the legacy `RustContainers`/`CContainers`, `ReportUtil.parseAadl`
   results, and `MSDContainers` (§8) stay in the `hamr-codegen` JVM module next to those
   containers, which depends on the shared module.
4. **Positions** use `org.sireum.message.Position` / `FlatPos`, as the current containers do
   (1-based line/column, 0-based offset, length; `uriOpt` set from the file path relative to
   the root dir the caller passes, as today).
5. **Diagnostics** go through `org.sireum.message.Reporter`. A syntax error is reported but
   never fatal: the parse always returns a tree and a symbol table.

## 3. Non-goals

- Type checking, type inference, trait resolution, borrow checking.
- Name resolution across `use`/paths (a possible later phase, not part of this work).
- Macro expansion. `macro_rules!` definitions and ordinary macro invocations are kept
  as token trees. The known Verus syntax containers listed in §5.3 are parsed internally
  without executing or expanding macros.
- C preprocessing. No `#include` expansion and no macro expansion (see §6); the same holds
  for C++ (§7.2) and CAmkES (§7.10).
- Evaluation of any language: no Python execution or import resolution, no CMake or make
  variable expansion, no XML DTD/entity expansion beyond predefined and character
  references, no AADL property evaluation or instantiation, no TOML/JSON schema checks.
- Full grammars for the structural tier (§4, *Tiers*). In particular, no full C++ parse:
  templates, overload resolution, and expression syntax are out of scope.
- Pretty-printing or rewriting source.

## 4. Shared architecture (all parsers)

- **Tiers.** Everything in this section applies to every parser in §5–§7, except where a
  rule names a tier. A full parser (§5, §6) parses every construct of its language. A
  structural parser (§7) must parse the structure its section lists (declarations, their
  names, members, and nesting) and may keep everything else (function bodies, expressions,
  initializers, recipe and command arguments) as balanced token trees, recorded as
  *opaque* spans in the coverage counts (§10, criterion 2). Opaque spans still use the
  language's real lexer, so comments, strings, and delimiters inside them are handled
  correctly and declarations are never invented from them. A structural section that says
  a construct is *indexed* means it must be parsed, not left opaque. Recovery, never-halt,
  lossless round trip, positions, declaration identity, and performance apply to every
  tier.

- **Input and position contract.** The core parser accepts decoded Slang `String` source;
  offsets and lengths use the same character indexing as the existing reporting parsers,
  not UTF-8 byte offsets. Preserve the original source and map spans to it. File adapters
  decode UTF-8 without normalizing line endings; invalid encoding is an I/O diagnostic,
  not a syntax error. Byte-for-byte round trip applies to valid UTF-8 files; arbitrary
  decoded characters, including NUL, must still be accepted without crashing. Preserving
  undecodable original bytes is outside the core parser's contract.
- **Lossless lexer.** Every source character belongs to a token or to trivia. Trivia means
  whitespace, each language's comment forms (line and block comments, nested block comments
  in Rust, XML comments), and C/C++/CAmkES preprocessor lines. Python indentation is
  whitespace trivia; its INDENT/DEDENT tokens are synthetic (no source text). Each trivia
  item keeps its position and is attached as *leading trivia* to the next token. Comments
  must never be thrown away: GUMBO ids and markers live in them. `// BEGIN MARKER <id>` /
  `// END MARKER <id>` regions (§5.4) are recognized in every language that has comments,
  written in that language's comment syntax (`#`, `--`, `<!-- -->`, `/* */`); JSON has no
  comments and no markers. Phase 0 inventories the marker forms codegen emits per language. Attach trailing trivia
  to an explicit EOF token, including for empty or comment-only files. Splitting tokens
  for generic closers must preserve their original source slices without duplication.
  One exception to leading-trivia attachment: a C line splice *inside* a token (§6.1) stays
  in that token's physical source slice, and the token also carries its logical spelling
  with the splice removed. Concatenating physical slices and trivia reproduces the input.
- **Syntax tree.** A concrete syntax tree that carries positions, from which the symbol
  table is built. The tree can be untyped (kind + children + span); the symbol table is the
  typed API.
- **Error recovery** (a hard requirement):
  - At item level: when an item fails to parse, emit an `Error` node covering the skipped
    tokens, resynchronize at the next item-start keyword at the same brace depth or after
    the next balanced `}`/`;`, and continue.
  - Inside a function body or expression: same idea, at statement boundaries (`;`, `}`).
  - Track delimiter nesting over tokens, but allow missing/mismatched delimiters. Do not
    require globally balanced input before parsing. Use bounded recovery and synthetic
    missing delimiters where appropriate; synthetic tokens contribute no source text.
  - Every parse/recovery loop must advance the cursor, return, or consume a finite retry
    budget. Impose a documented, configurable nesting limit; exceeding it produces a
    diagnostic and a recovered region, never stack overflow or `halt`.
  - Errors are reported with positions. Items that parsed are fully present in the symbol
    table.
  - **Recovery envelope.** Recovery preserves an item only when an unambiguous
    synchronization boundary separates it from the damage: the damage is lexically
    closed (no unterminated string, char, raw string, or block comment runs past it) and
    the item starts at a recoverable item boundary at a determinable nesting depth. Damage
    that destroys those boundaries can change what later text *is*: after an inserted `/*`
    or unterminated string, later items are comment or literal content, and after a
    missing `}` a later `fn` may be nested or top-level. Outside the envelope, the parser
    must still terminate, keep the token stream lossless, report diagnostics, and mark the
    affected region and any declarations found in it as uncertain (for example, nesting
    depth unknown). It must not index text inside a comment or literal as declarations,
    and must not present an uncertain declaration as exact. Each recovery strategy states
    its envelope in its Scaladoc.
- **Never halt** on any decoded input, including garbage characters, unterminated strings
  and comments, and an empty file. Fuzz with random truncations of corpus files (§10).
- **Performance:** target linear lexing/parsing/index construction with bounded recovery,
  no repeated whole-file scans, and no unbounded speculative backtracking. Use source
  spans instead of repeatedly copying source substrings. Build declaration/name and
  scope indexes once; repeated name lookup must not reparse or scan the whole file.
  Target well under one second for a 10k-line generated file on the development machine
  after JVM warmup, including lexing, parsing, and index construction but excluding I/O.
  The spike must record reproducible timings, input bytes/tokens, machine/runtime,
  warmup, median/tail latency, and comparison with the existing scanners. Benchmark
  lookup latency and scaling over increasing file sizes as well as total parse time.
- **Declaration identity and scopes.** Give declarations stable identities within a parse
  (file, enclosing declaration/scope, source position), independent of display names.
  In the full tier, record parameter and local binding identifiers individually, including
  destructuring, their declaration/name spans and lexical scope. In the structural tier,
  record only the bindings the language's §7 section lists as indexed (e.g. C++ and Python
  parameters); bodies left opaque have no binding index. Preserve shadowed declarations and
  duplicate names. Queries return candidates in source order or an explicit ambiguity;
  never silently choose a same-named method, conditional definition, or local variable.
  An enclosing scope is a syntactic container, not a claim about resolved references or
  precise semantic visibility. Opaque macro-generated declarations remain unknown.

## 5. Rust + Verus parser

### 5.1 Lexer

- Pin the supported Rust toolchain version, edition(s), and Verus commit in the spike
  report and test corpus manifest. Rust 2021 is the initial edition target; explicitly
  inventory newer or unstable syntax required by that Verus revision. Subsequent version
  upgrades require an explicit corpus/coverage review rather than a moving "current" target.
- Rust 2021 tokens: identifiers (including raw `r#ident`), keywords, lifetimes
  (`'a` vs char literal `'a'`), integer/float literals with suffixes (`0i32`, `1u8`, `1.0f64`),
  char/byte/string/byte-string/C-string literals, raw strings `r#"…"#` with any number of `#`,
  nested `/* /* */ */` block comments, doc comments (`///`, `//!`, `/** */`), and every
  punctuation/operator token.
- Verus-only tokens: `==>`, `<==>`, `<==`, `&&&`, `|||`, `=~=`, `!~=`, `=~~=`, `!~~=`, `===`,
  `!==`, plus the contextual keywords below (lex as identifiers and recognize them in the
  parser).
- `>>` / `>=` / `>>=` must be splittable when closing generic argument lists.

### 5.2 Rust grammar coverage

All of stable Rust syntax at item level, including:
- `mod` (inline and `mod foo;`), `use` trees, `extern crate`, `extern "C" { … }` blocks.
- `fn` (`const`/`async`/`unsafe`/`extern "abi"`, generics, where clauses, `self` forms),
  `struct` (named, tuple, unit), `enum`, `union`, `trait` (supertraits, associated
  types/consts, default methods), `impl` (inherent, trait, generic, negative), `type`, `const`,
  `static`, `macro_rules!`.
- Outer and inner attributes on every construct that allows them (items, fields, variants,
  params, statements, expressions, match arms).
- Visibility: `pub`, `pub(crate)`, `pub(super)`, `pub(in path)`.
- Types: paths with generics, references, raw pointers, slices, arrays, tuples, `fn` pointers,
  `impl Trait`, `dyn Trait`, `!`, `_`, qualified paths `<T as Trait>::X`.
- Statements and expressions in full: `let`/`let … else`, blocks, `unsafe`/`const`/`async`
  blocks, closures, `if`/`if let` chains, `match` with guards, loops with labels,
  `break`/`continue` with labels and values, ranges, `?`, casts, method calls, turbofish,
  struct literals (with the no-struct-literal restriction in `if`/`while`/`match` heads),
  tuple/field access, indexing, macro invocations as token trees.
- Patterns: all forms, including `|` alternatives, ranges, `@` bindings, `ref`/`mut`, rest `..`.

Function bodies must be **fully parsed**, not skipped. When a body fails to parse, the
recovery of §4 still gives the function its full span.

### 5.3 Verus syntax

Verus code shows up in two forms, and both must be parsed:

**Grammar inventory (Phase 0 deliverable; the authority for Phase 2).** The lists in this
section are orientation, not the specification, and are not exhaustive. During the spike,
derive a checked inventory from `verus_syn` (`dependencies/syn`) and `builtin_macros` at the
pinned revision: every production Verus adds to or changes in Rust (items, signature and
loop specs, expressions, patterns, types, attribute and macro forms). For each one, record
its contexts and ordering, the source location that defines it, a fixture, and its
symbol-table consequence (which artifact, clause, or binding it creates, in which scope).
Where the guide and the implementation disagree, the implementation wins. Example: the
guide lists `#[trigger(n)]`, but the pinned macro rejects a non-empty outer `#[trigger]`
argument list (`builtin_macros/src/syntax.rs`). Phase 2 is reviewed against this inventory.

**(a) Macro form**, `verus! { … }`. Its body is parsed as items in *Verus mode*. At least:
- Function modes: `spec fn`, `spec(checked) fn`, `proof fn`, `exec fn`, `axiom fn`;
  openness `open`/`closed` and restricted `open(path)` (e.g. `open(crate)`); `uninterp`;
  `broadcast` (`broadcast proof fn`, `broadcast axiom fn`); `broadcast group`,
  `broadcast use`. Modes also qualify `const`/`static` items, and data modes qualify
  structs, enums, and fields.
- Other items: `assume_specification[…]`, and global layout/size declarations.
- Specifications are **context-specific**, not one uniform clause list. Most clauses
  (`requires`, `ensures`, `recommends`, `invariant`, …) are comma-separated expression lists,
  but the set of allowed clauses, their order, and some clause grammars differ by context:

  | Context | Pinned-revision notes (confirm in the inventory) |
  |---|---|
  | Function signature | Fixed order (`verus_syn` `SignatureSpec`): optional `by(prover)`, `with`, atomic spec (`atomically(…) { … }`), `requires`, `recommends` (optional `via`), `ensures`, `default_ensures`, `returns`, `decreases` (`when`, `via`), invariants, unwind. `opens_invariants` takes its own set grammar (`any`, `none`, lists, complements); `no_unwind` takes an optional `when e`, not a list. |
  | Closures, including proof closures | Closure contracts (`requires`/`ensures`) |
  | `while`, `loop`, `for` | Each loop kind has its own clause set (`invariant`, `invariant_except_break`, `ensures`, `decreases`, …); `for` may name its iterator. |
  | Loops in attribute form | `#[verus_spec(…)]` `LoopSpec`: optional iterator name, its own clause order |
  | Assertions | `assert(e) by …` with `requires`; `assert forall\|x\| … implies … by { … }` |
  | `const`/`static` | `ensures`, and `#[verus_spec]` on const/static items |

- Named and mode-qualified returns: `-> (r: T)`, `-> (tracked r: T)`.
- Modes on bindings: parameters take only `tracked` (Verus has no `ghost` parameter
  modifier; ghost inputs use the function's default spec/proof mode or `Ghost(…)`
  wrapper patterns). `let` bindings take `ghost` or `tracked`. `Ghost<T>`/`Tracked<T>` are
  ordinary types. Function-spec types: `spec_fn(…) -> …`, `proof_fn` (with its options),
  and the deprecated `FnSpec`.
- Expressions: the Verus operators of §5.1 with Verus precedence and associativity:
  `<==>` (non-associative) below `<==` (left-associative) below `==>` (right-associative)
  below `||`; the extended equalities at comparison level; `&&&`/`|||` as prefix bullet
  lists. Also `forall|x: T| e`, `exists|x| e`, `choose|x| e`; `x@` view; postfix `->field`;
  `x is Variant`, `isnt`, `has`, `hasnt`; `x matches pat` (including its binding
  continuation); `assert(e)`, `assert(e) by { … }`, `assert(e) by(solver)`, `assume(e)`;
  `proof { … }` blocks; `old(x)`, `final(x)`; triggers (`#[trigger]`, `#![trigger …]`,
  several root trigger groups, `#![auto]`, `#![all_triggers]`), including implicit
  quantifier contexts such as broadcast `ensures`; `int`/`nat` literals and casts.

**(b) Attribute form**, used by HAMR-generated code:

```rust
#[verus_spec(
  requires
    // BEGIN MARKER TIME TRIGGERED REQUIRES
    // assume AADL_Requirement
    //   All outgoing event ports must be empty
    old(api).ack.is_none(),
    // END MARKER TIME TRIGGERED REQUIRES
  ensures
    // BEGIN MARKER TIME TRIGGERED ENSURES
    // guarantee latch
    //   record what arrives
    final(api).val.is_some() ==>
      (final(self).latest == final(api).val.unwrap()),
    // END MARKER TIME TRIGGERED ENSURES
)]
pub fn timeTriggered<API: d1p_dst_Full_Api>(&mut self, api: &mut d1p_dst_Application_Api<API>) { … }
```

- Re-parse the token tree inside `#[verus_spec(…)]` with the grammar for the decorated
  owner, reusing the clause parsers of form (a). Each owner has its own grammar and
  ownership rule:
  - **Functions:** the signature spec (`SignatureSpecAttr`), including named returns
    `r =>` and typed returns (also closure return types). Function-level `with` takes typed
    arguments and `->` outputs. Index these erased inputs/outputs as parameter-like
    artifacts of the function, flagged as erased, with name and declaration spans.
  - **Calls, expressions, and locals:** `with` takes expressions, optional `=>` output
    patterns, `|=` follow values, or erased struct fields. The binding consequence depends
    on the owner (`builtin_macros/src/attr_rewrite.rs`, `rewrite_with_expr` callers):
    - on an initialized `let` (local owner), `=>` outputs introduce erased bindings in the
      enclosing scope, declared before the local; on a `let` without initializer it is an
      error;
    - on an expression owner, `=>` outputs assign **previously declared** ghost/tracked
      variables and introduce no binding; index them as uses, not declarations;
    - `|=` supplies a following value paired with the expression and introduces no binding.
    The same distinctions apply to `proof_with!`.
  - **Loops:** the attribute `LoopSpec` (see the table above).
  - **`const`/`static` items.**
- Proof macros have distinct scope rules; do not treat them all as nested blocks:
  - `proof! { … }`: a proof block; its bindings are scoped to it.
  - `proof_decl! { … }` (`builtin_macros/src/syntax.rs`): top-level `ghost`/`tracked`
    local declarations enter the **surrounding** scope; a top-level unannotated (exec)
    local is an error; macro statements are kept as macro statements; any other statement
    (assignments, assertions, `if`, …) is accepted and treated as a proof block of its own,
    so its inner bindings stay inside it.
  - `proof_with! { … }`: metadata (ghost arguments/outputs) for the **following**
    statement or expression, which is its owner; it is not a proof-statement body.
- Record `#[verus_verify]` and `#[verifier::…]` (e.g. `external_body`, `opaque`,
  `external`) as attributes of their owner. Add any further syntax containers the
  inventory finds. Unknown attributes and unrelated macros stay as token trees with
  explicit opaque status.
- Both forms must produce **the same symbol-table structure** for clauses and artifact
  lookup, while retaining source-form metadata. This is required for macro-only,
  attribute-only, and mixed files; neither form is a fallback or optional feature.

### 5.4 Comment-borne HAMR metadata

These line-comment shapes must be recognized. The current parser recognizes them only in
the contexts where it calls `RustParser.consumeWhiteSpaceAndCommentsH(F)`; it does not trim
ids and does not record descriptions. The new parser recognizes them everywhere (below):

| Comment | Meaning |
|---|---|
| `// BEGIN MARKER <id>` / `// END MARKER <id>` | marker region `<id>` (the rest of the line, trimmed) |
| `// guarantee <id>` | GUMBO guarantee clause `<id>` |
| `// assume <id>` | GUMBO assume clause `<id>` |
| `// case <id>` | GUMBO case clause `<id>` |

Indented `//   description` lines that follow belong to the same clause as free text.

Attachment rules:
- A GUMBO-id comment attaches to **the next clause expression** in the enclosing
  `requires`/`ensures` list. That clause's span is the expression's span, without the
  trailing comma. Keep both spans (`idPos`, `exprPos`) so the reporter can choose. The
  native index uses correct spans.
- **Today's legacy clause `Position`** (`RustParser.scala`: `GumboId` construction in
  `consumeWhiteSpaceAndCommentsH`, `GumboClause` construction in the contract loop) is
  defective, and the compatibility matrix (§8) decides which defects the legacy projection
  reproduces. **The authority for legacy positions is the old scanner itself**, not this
  prose: while both parsers exist, parity tests run the old and new parsers on the same
  fixtures and compare (§10, criterion 5); after the old scanner is deleted, its frozen
  oracle results take its place (§8 step 8). The summary below is orientation only:
  - *id comment:* the scanner has already advanced past `//` when it captures the begin
    column and offset, so they point just after `//` (normally at the following space).
    With `s` the first slash's offset and `f` the LF's offset: begin column = the first
    slash's column + 2; `offset` = `f - 1` (the `\r` in a CRLF file, which the extracted
    id text also keeps, untrimmed); `length` = `f - (s + 2) - 1`.
  - *clause end:* the end trackers are initialized before scanning. After the id comment
    and following whitespace/comments, the scanner advances until the next `,`, `/`,
    `ensures`, or `{` at **any** nesting depth (it does not track parentheses), except
    that an `if … { … } else { … }` is consumed whole without updating the trackers.
    `consumeIfElseBlock()` skips whitespace before it returns false, after the loop's stop
    check, so a delimiter reached across whitespace can be consumed without a check
    (`a , b,` can end at `b`). The end line/column are the last non-whitespace character
    the trackers saw. For `p(1, 2)` the end is `1`, and a `/` division operator ends the
    clause early.
  - *clause span:* begin line/column from the id comment; end line/column as above;
    `offset` = the id's `offset`; `length` = end offset minus that offset, **without** + 1,
    so the offset/length slice excludes the end character.
  - In user-modifiable files a clause is recorded only inside a marker region.
  Pin this with differential fixtures: LF and CRLF, nested commas, division, whole
  `if/else`, whitespace before a delimiter, and a clause outside a marker in a
  user-modifiable file.
- A clause with no preceding GUMBO comment is still recorded, with `gumboId = None()`.
- Marker regions pair BEGIN/END with the same id. Record the region's span and the
  enclosing symbol (struct, fn, clause list). Report a warning (not an error) for an
  unmatched or mis-nested marker.
- Recognize these comments anywhere: in field lists, struct literals, clause lists, bodies.

**GUMBOX doc-comment ids.** Generated `*_GUMBOX.rs` files carry GUMBO ids differently: in a
`/** … */` doc comment on an ordinary `bool` function, as a line `* assume <id>`,
`* assumes <id>`, or `* guarantee <id>` (other lines are free text, `@param` tags, and a
title such as `I-Assm: …` or `Compute Entrypoint Contract`). There is no clause list and
no marker region, and the same id may label several functions (for example, an integration
constraint and its `_Guard_` wrapper both carry `assume integrationArrayInt32_EventDataPort`).
Index these as `GumboDocId(kind, id, idPos, ownerFn)` entries, separate from Verus clause
entries; a lookup by id returns all owning functions in source order. Inventory the exact
shapes over the corpus in Phase 0 (including any `case`/`guarantees` forms).

### 5.5 Rust symbol table

A typed `@datatype` model, roughly:

- `RustFile(items, errors)`, each item having a qualified path (module nesting, including
  `verus!` blocks, which are transparent) and positions for the **whole item**, the **name
  identifier**, and, where present, the **body** and **signature**.
- Items: `Module`, `Use`, `Fn`, `Struct` (fields with visibility, `ghost`/`tracked`, position),
  `Enum` (variants), `Union`, `Trait` (methods, associated types/consts), `Impl` (self type as
  path text, generics, optional trait path, methods/consts/types), `Const`, `Static`,
  `TypeAlias`, `ExternBlock` (fns, statics), `MacroRules`, `MacroCall`, `Error`.
- `Fn`: name, visibility, qualifiers (`const`/`unsafe`/`async`/`extern`), Verus mode
  (`spec`/`spec(checked)`/`proof`/`exec`/`axiom`/plain), openness (`open`, `closed`,
  `open(path)`), `uninterp`/`broadcast`, generic params (text + position), params
  (pattern text, type text, `tracked`), erased `with` inputs/outputs, return type text
  (with named/`tracked` return), attributes, clauses.
- `Clause`: kind (`requires`/`ensures`/`recommends`/`decreases`/`invariant`/…), the owner
  (fn, closure, loop, assertion, const/static), the form it came from (macro or attribute),
  and its entries. List-shaped clauses have entries; clauses with their own grammar
  (`opens_invariants`, `no_unwind when`, `decreases … when … via`) keep their parts with
  spans. Each entry has an expression span, an optional
  `GumboId(kind = Assume|Guarantee|Case, id, idPos, description)`, and its enclosing marker
  id, if any.
- `GumboDocId` entries for GUMBOX doc comments (§5.4).
- `Marker(id, beginPos, endPos, regionPos)`.
- Parameters and local bindings: identifier, pattern/declaration/name spans, enclosing
  function/closure/block scope, mutability, and ghost/tracked annotations. Include bindings
  in `let`, closure/function parameters, `if let`, `while let`, `for`, and match patterns,
  plus Verus bindings: `with` outputs, `matches` bindings, quantifier binders, and
  `proof_decl!` declarations (which belong to the surrounding scope, §5.3).
- Lookups (memoized where possible), at least:
  - `functions`, `structs`, `traits`, `impls` (top-level and qualified);
  - `getImpl(selfType, traitOpt, genericOpt)`, `implMethod(selfType, method)`,
    `traitMethod(trait, method)`;
  - `fnByPath(path)`;
  - `fields(owner)`, `field(owner, name)`, `implsForType(selfTypeText)`;
  - `parameters(functionId)`, `locals(functionId)`, `bindings(scopeId, name)`;
  - `gumboClause(fnPath, id)` → entry;
  - `gumboDocOwners(id)` → GUMBOX functions carrying doc-comment id `id`, in source order;
  - `marker(id)` → regions;
  - `symbolAt(offset)` → innermost recorded artifact/clause containing an offset;
  - `allSymbols` → flat list of (qualified name, kind, name pos, item pos), for
    declaration-location queries, including fields, parameters, and locals. These are
    source declaration lookups, not semantic go-to-definition for identifier uses.

Impl/type matching is syntactic and documented (including whitespace normalization);
aliases, imports, and generic equivalence are not resolved. Preserve distinct impls and
same-named methods, with candidate/ambiguity behavior as specified in §4.

## 6. C parser

### 6.1 Lexer
- C11/C17 tokens, including universal character names, all literal forms with suffixes and
  prefixes (`u8"…"`, `L'x'`), and digraphs.
- **Lexical translation vs. preprocessing.** Macro expansion and `#include` are out of
  scope (§3), but translation phases 1–2 are not: a backslash-newline splice is removed
  before tokens and comments are recognized, so it can split an identifier, a literal, or a
  comment delimiter. Recognize tokens and comments on the logical (spliced) text, but keep
  original-source spans: a splice between tokens is ordinary leading trivia; a splice
  inside a token or comment stays in that token's or comment's physical slice, which also
  records its logical spelling (§4). Lookups by name use the logical spelling.
- Trigraphs (`??=` etc.): do not replace them (as GCC does in its default GNU modes; C23
  removed trigraphs), but report a warning where one occurs outside a comment. State this
  dialect choice in the parser's Scaladoc.
- **Preprocessor directive lines** (`#include`, `#define` spanning continuations, `#if`/
  `#ifdef`/`#elif`/`#else`/`#endif`, `#pragma`, `#error`) become trivia, with their text
  and position. Directives are not expanded. Record `#include` targets and `#define` names
  (object-like and function-like) in the symbol table as `Include`/`Macro`.
- `_Pragma("…")` is an operator, not a directive line: consume only the
  `_Pragma ( string-literal )` invocation as trivia. Tokens before and after it on the same
  line are parsed normally.

### 6.2 Grammar coverage
- All C11/C17 declarations: storage classes, qualifiers, `_Alignas`, `_Atomic`,
  `_Static_assert`, `_Thread_local`, `_Noreturn`, `_Generic`, struct/union/enum with
  bitfields, anonymous members, designated initializers, compound literals, function
  pointers and abstract declarators, K&R-free function definitions, variadics.
- Full statement and expression grammar.
- GCC/Clang extensions seen in seL4/Microkit/sDDF code: `__attribute__((…))` anywhere it may
  appear, `__asm__`/`asm` (including `volatile`/`goto` and operand lists),
  `__typeof__`/`typeof`, statement expressions `({ … })`, `__extension__`,
  `__builtin_*` calls, `__restrict`, `__inline`, `_Bool`, case ranges `case 1 ... 5:`,
  empty structs, zero-length arrays, labels as values (`&&label`, `goto *p`).
- **Typedef ambiguity** (`T * x;`, `(T)(x)`): keep a scoped typedef-name table that the
  parser updates while it parses and consults when it needs to decide. Pre-seed it with
  the standard typedefs (`size_t`, `uintN_t`, `intN_t`, `uintptr_t`, `bool`, …) and with any
  `typedef` found earlier in the same file. When a name is still ambiguous (it comes from an
  unseen header), assume a type when the token after it can only start a declarator, and
  record the guess in the table. Distinguish guessed names from explicit typedefs;
  ordinary declarations can shadow typedef names, and branch-local guesses must not leak
  into sibling conditional branches.
- **Macros used as syntax**, which an unpreprocessed parse will meet: an identifier call in
  declaration-specifier position (`DECLARE_X(name);`), macros standing in for
  qualifiers/attributes (`MY_INLINE static int f(…)`), and a bare macro statement without `;`.
  Handle these heuristically and recover where needed. Extract declarations that remain
  syntactically identifiable; mark guesses and opaque/skipped spans explicitly. Declaration
  extraction from arbitrary macro expansions cannot be guaranteed without preprocessing.
- **Conditional compilation:** retain directive groups and branch boundaries. Parse each
  independently parseable branch with isolated typedef state, tag declarations with its
  enclosing condition text (including preceding alternatives for `#elif`/`#else`), and
  preserve duplicate declarations. Do not concatenate mutually exclusive branch tokens.
  For branches that split declarations or share unmatched delimiters with surrounding
  source, use bounded best-effort recovery, preserve uncertain/skipped regions and their
  conditions, and report coverage limitations. Extraction is guaranteed only for
  supported, syntactically identifiable declarations in independently parseable branches,
  under a sufficient type environment (below); not for arbitrary cross-branch syntax or
  declarations produced by syntax macros (see above). Do not explore every combination of
  nested conditionals or claim a selected active configuration.
- **Joining typedef state after a conditional group.** After `#endif`, a name's
  classification is the conservative join over the group's branches, including the
  implicit "no branch taken" path when there is no `#else`. A name that is a typedef in
  every path stays a typedef. A name that is a typedef in some paths and an ordinary
  identifier (or undeclared) in others becomes **conditionally ambiguous**, carrying each
  branch's condition. A later construct whose parse depends on a conditionally ambiguous
  name (e.g. `T * x;`, `(T)(x)`) is recorded as an ambiguous node with both readings when
  both parse, each tagged with the conditions that select it; its declarations are
  indexed as conditional candidates, never as exact unconditional ones. Guessed names
  (unseen headers) join the same way but stay marked as guesses. Nested groups join
  innermost first; no configuration enumeration.

### 6.3 C symbol table
- `CFile(items, includes, macros, errors)`.
- Items: `Function` (definition vs prototype, name, return type text, params, storage
  class, attributes, name pos, signature pos, body pos), `Global` (name, type text,
  qualifiers including `volatile`/`const`, storage class, initializer present, positions),
  `Struct`/`Union`/`Enum` (tag, members/enumerators with positions), `Typedef`, `Error`.
- Index struct/union fields, function parameters, and local declarations (including `for`
  declarations) with individual identifier and declaration spans, enclosing lexical scope,
  and conditional provenance. Preserve multiple declarators and shadowed names.
- Lookups: `function(name)`, `global(name)`, `typedef(name)`, `struct(tag)`,
  `fields(owner)`, `field(owner, name)`, `parameters(functionId)`, `locals(functionId)`,
  `bindings(scopeId, name)`, `symbolAt(offset)`, `allSymbols`. Duplicate/conditional
  candidates follow §4; unique convenience lookups must expose ambiguity explicitly.
- The same marker comments as Rust (`// BEGIN MARKER` / `// END MARKER`, also in `/* */`
  form) are recognized and recorded.

## 7. Structural parsers

Each parser below follows §4 (structural tier). For each language: pin the language
version in the Phase 0 corpus manifest, parse and index the constructs listed, keep the rest
as opaque balanced token trees, record markers in that language's comment syntax, and give
`symbolAt(offset)` and `allSymbols` lookups in addition to those listed. Where the language
allows duplicates or overloads, lookups return all candidates in source order (§4).
Phase 0 inventories which constructs codegen actually emits per language and confirms that
every listed construct is needed or cheap.

### 7.1 AADL with GUMBO

- **Language:** the AADL v2 core language accepted by the OSATE release HAMR's
  osate-plugin pins (AS5506C/D). Keywords and identifiers are **case-insensitive**: lookups
  compare case-insensitively and keep the original spelling and span. `--` line comments;
  string literals; qualified names `A::B::C`; implementation names `T.i`.
- **Indexed:**
  - packages (`public`/`private` sections, `with`, `renames`) and property sets (property
    definitions, property types, property constants, by name);
  - component types and implementations of every category, including the multi-word ones
    (`thread group`, `subprogram group`, `virtual bus`, `virtual processor`), `extends`,
    and prototypes;
  - feature group types (`feature group T … end T;`): name and item spans, members (same
    shapes as features, including nested feature groups), `extends`, and `inverse of`;
  - features (ports with direction, kind, and classifier text; data/bus/subprogram access;
    parameters; feature groups), subcomponents, connections (kind, source and destination
    text, `->`/`<->`), flows, modes, calls;
  - property associations (`=>`, `+=>`, `constant`, `applies to`, `in modes`): property name
    and owner indexed, value kept as an opaque span;
  - annex subclauses and libraries `annex Name {** … **};`: name, owner, span, and body span.
    Bodies of annexes other than GUMBO stay opaque.
- **GUMBO** (annex subclauses and libraries named `GUMBO`; grammar: `Gumbo.xtext` in the
  osate-plugin repo at the pinned revision): parse the section structure (`state`,
  `functions`, `invariants`, `integration`, `initialize`, `compute`, `monitor`, compositions)
  and index every clause. Every named clause records its kind, id and id span, the
  optional descriptor string span (descriptors may span several lines with `|` margins),
  its owner (section, handler, component), and a kind-specific payload (`Gumbo.xtext`; AIR
  keeps the same distinctions in `GumboAST.scala`):
  - `inv`, `assume`, `guarantee` (named): one predicate expression span;
  - `case`: an optional anonymous assume expression span and a required anonymous
    guarantee expression span;
  - `infoflow`: the `from` and `to` endpoint lists, each endpoint with its span;
  - `handle <port>`: not a clause with an expression, but an owner: the port name and its
    span, its optional `modifies`, and the clauses it contains.
  Also index
  state variable declarations and `functions` names. Expressions stay opaque balanced token
  trees. GUMBO keywords are **contextual inside the annex only**: they must never become
  reserved words in AADL outside it, or in identifiers (an earlier GUMBO grammar change made
  the keyword `on` break case-insensitive AADL identifiers).
- **Lookups:** `package(name)`, `component(qualifiedName)`, `implementation(name)`,
  `features(classifier)`, `feature(classifier, name)`, `featureGroupType(qualifiedName)`
  (members, inverse and extends text), `subcomponents(impl)`,
  `connections(impl)`, `properties(owner)`, `annex(owner, annexName)`,
  `gumboClause(owner, id)` → candidates.
- **Replaces** `ReportUtil.parseAadl` (§8).

### 7.2 C++ (ROS 2)

- **Language:** C++17 as used by the ROS 2 distributions codegen targets, on top of the C
  lexer of §6.1 extended with C++17 tokens (`::`, raw strings `R"d(…)d"`, digit
  separators, user-defined literals, `[[attributes]]`). Newer tokens are accepted only
  where Phase 0 lists them as supported extensions (e.g. C++20 `<=>`). Preprocessor
  handling, conditional-compilation tagging, and markers as in §6.
- **Raw strings are an exception to §6.1 line splicing.** Inside a raw string literal the
  phase 1–2 transformations are reverted (C++17 [lex.pptoken]): a backslash-newline is
  literal content, not a splice. The lexer recognizes the closing `)d"` on the physical
  text, so a prospective delimiter split by a backslash-newline does not close the
  literal, and declaration-looking text inside the literal is never indexed.
- **Indexed:** namespaces (nested `a::b`, anonymous, `inline`), `using` declarations and
  aliases, `extern "C"` blocks, classes/structs/unions and enums (including `enum class`)
  with base-clause text, access sections, data members, member functions (declarations and
  in-class definitions, constructors, destructors, operators, `virtual`/`override`/`static`/
  `const`), out-of-class member definitions (`R C::m(…) { … }`), free functions, function
  parameters (name and type text), and template headers (parameter list as text).
- **Opaque:** function bodies, initializers, default arguments, template arguments.
  Template angle brackets are matched heuristically, with `>>` splitting as in §5.1; where
  a declaration-vs-expression decision is ambiguous, record the guess (as in §6.2).
- **Lookups:** `namespace(path)`, `class(qualifiedName)`, `members(class)`,
  `methods(class, name)` → all overloads, `function(qualifiedName)` → all overloads,
  `definition(declarationId)` → the matching out-of-class definition by syntactic
  qualified name and parameter text.

### 7.3 Python

- **Language:** Python 3 at the versions of the ROS 2 distributions codegen targets (pin
  in Phase 0; 3.12 brings PEP 701 f-strings with nested same-quote strings). Lexer:
  INDENT/DEDENT from indentation, implicit line joining inside brackets, backslash
  continuation, all string prefixes, triple-quoted strings, f-strings with nested
  expressions, numeric literals with `_`, `#` comments. Inconsistent indentation and
  tab/space mixing are diagnostics with recovery, never a halt.
- **Indexed:** imports (`import a.b as c`, `from .x import y as z`), classes (base and
  keyword-argument text, decorators), functions and methods including `async def`
  (decorators, parameters with `/`, `*`, `*args`, `**kwargs`, annotation and default text,
  return annotation text), docstrings, module- and class-level assignments and annotated
  assignments, and instance attributes assigned as `self.<name> = …` inside methods (owner
  = the method). Statement structure is parsed (compound statements, nesting by
  indentation, `match`); expressions stay opaque.
- **Lookups:** `classes`, `class(name)`, `methods(class)`, `method(class, name)`,
  `function(path)`, `attributes(class)`, `imports`.

### 7.4 XML

- **Language:** XML 1.0 (fifth edition): XML declaration, comments, processing
  instructions, CDATA, DOCTYPE (internal subset kept opaque), elements, attributes in
  either quote style, character and predefined entity references (decoded in a logical
  value, physical text kept). No DTD or external entity processing. Namespace prefixes are
  recorded and resolved syntactically against in-scope `xmlns` declarations.
- **Files:** Microkit system descriptions (`.system`), `microkit.schedule.xml`, ROS 2
  `package.xml` and `*.launch.xml`, and any other XML codegen emits.
- **Recovery:** a mismatched end tag closes up to the nearest matching open element (with a
  diagnostic) or is kept as an error node; unclosed elements close at EOF; a bare `<` or `&`
  in text and unquoted attribute values are diagnosed and recovered.
- **Indexed:** the element tree (name span, start-tag and end-tag spans, content span),
  every attribute (name span, value span, logical value), and text/CDATA spans.
- **Lookups:** `elements(name)`, `children(element, name)`, `attribute(element, name)`,
  and a small syntactic path query (`system/protection_domain[@name='x']/map`) returning
  candidates.
- **Replaces** `MSDParser`'s JDK SAX parsing (§8).

### 7.5 JSON

- **Language:** RFC 8259. A caller-selected JSONC mode also accepts `//` and `/* */`
  comments and trailing commas (for editor configuration files such as `.vscode/*.json`);
  in strict mode these are diagnosed and recovered. The runtime's `org.sireum.Json.Parser`
  stops at the first error and records no spans, so it does not meet §4; reuse its pieces
  only if they fit.
- **Indexed:** every value with its span; object members with key span and value span;
  duplicate keys are preserved as candidates.
- **Lookups:** JSON Pointer (`/a/0/b`) → candidates; `members(object)`.

### 7.6 TOML

- **Language:** TOML 1.0: `[table]` and `[[array.of.tables]]` headers, bare/quoted/dotted
  keys, inline tables, multi-line arrays, basic/literal/multi-line strings, integers in
  every base, floats including `inf`/`nan`, date-times, `#` comments. Redefinitions and
  other semantic errors are diagnosed but the entries are kept.
- **Indexed:** every key path with key span, value span, and the header that opened its
  table.
- **Lookups:** `value(path)`, `table(path)`, and Cargo helpers: dependency entries of
  `[dependencies]`, `[dev-dependencies]`, `[build-dependencies]`,
  `[target.'cfg(…)'.dependencies]`, `[workspace.dependencies]`, and `[patch.*]`, each with
  name and the spans of its version/path/git/features values.

### 7.7 CMake

- **Language:** the CMake language as of a pinned base version (Phase 0 picks it; codegen
  currently declares minimums of 3.8 and 3.8.2), plus newer syntax only where Phase 0
  lists it as a supported extension (e.g. `block`/`endblock`, CMake 3.25). Command
  invocations `name(args)` (names case-insensitive), bracket, quoted, and
  unquoted arguments, nested parentheses in arguments, `#` and bracket comments
  `#[[ … ]]`, and variable references (`${x}`, `$ENV{x}`, generator expressions `$<…>`)
  kept as text with spans. No evaluation.
- **Indexed:** every command invocation (name span, argument spans), block structure
  (`if`/`elseif`/`else`/`endif`, `foreach`, `while`, and `block` if supported) with
  conditions as text, and
  `function`/`macro` definitions (name, parameters).
- **Lookups:** `commands(name)`, and syntactic conveniences keyed by a literal first
  argument: targets (`add_executable`, `add_library`, `add_custom_target`), `target_*`
  calls per target, `project`, `find_package`, `set` variable names, and `ament_*` calls.
  A non-literal first argument is recorded as such, never matched.

### 7.8 Makefile

- **Language:** GNU make syntax: logical lines with backslash continuation, `#`
  comments (but not inside recipe lines, which are shell text), rules (`:`, `::`,
  order-only `|`, pattern and static-pattern rules, target-specific variables), recipe
  lines (tab or `.RECIPEPREFIX`), variable assignments (`=`, `:=`, `::=`, `:::=`, `?=`,
  `+=`, `!=`, with `override`/`export`/`unexport`/`private`), `define … endef`,
  conditionals (`ifeq`, `ifneq`, `ifdef`, `ifndef`, `else`, `endif`), `include`/`-include`/
  `sinclude`, `vpath`. References `$(x)`, `${x}`, `$x` are kept as text. No expansion.
- **Conditionals:** keep both branches and tag declarations with their condition text,
  as for C (§6.2).
- **Recipe prefix.** Whether a line is a recipe depends on the current recipe prefix
  (tab, or the value of `.RECIPEPREFIX`). Track it per assignment operator (GNU make
  `variable.c`):
  - `=`, `:=`, `::=`, `:::=` with a value containing no reference replace the prefix with
    a known value;
  - `?=` changes it only if `.RECIPEPREFIX` is undefined: known-undefined → known value;
    known-defined → unchanged; definedness unknown → unknown;
  - `+=` appends to the existing value, and only the first character counts as the prefix:
    a known non-empty prefix stays unchanged; a known-undefined one acts as `=`; a
    defined-but-empty or unknown one → unknown;
  - `!=` (shell output) and any value containing a reference (e.g. `$(shell …)`) → unknown,
    without executing anything;
  - conditional branches that leave different states join after `endif` as in §6.2.
  While the prefix is unknown, lines whose classification depends on it (rule vs. recipe
  text) are recorded as uncertain, or opaque, until a safe synchronization point: a
  replacing assignment (first bullet) with a known value, or the end of the file. They
  never yield exact rules.
- **Indexed:** rules (target text, prerequisite text, recipe span), variables (name,
  operator, value span, conditions), includes. A target or variable name that contains a
  reference is recorded as non-literal, since its meaning depends on expansion.
- **Lookups:** `rules(target)`, `variable(name)` → candidates, `includes`.

### 7.9 ROS 2 interface files

- **Language:** the ROS 2 interface definition format for `.msg` (and `.srv`/`.action`
  with `---` section separators, if codegen emits them): field lines `type name [default]`,
  constant lines `TYPE NAME=value`, array types `T[]`, `T[N]`, `T[<=N]`, bounded strings
  `string<=N`/`wstring<=N`, package-qualified types `pkg/Type`, `#` comments (a comment on
  or above a field is its documentation).
- **Indexed:** fields and constants (type text, name, default/value span, section).
- **Lookups:** `fields(section)`, `field(name)`, `constants`.

### 7.10 CAmkES ADL

- **Language:** the CAmkES ADL accepted by the camkes-tool version HAMR targets (pin it
  in Phase 0), with the C lexer and preprocessor-line trivia of §6.1 and `import` lines.
- **Indexed:** `procedure` definitions (methods as text), `component` definitions and
  their interface declarations (`control`, `provides`, `uses`, `emits`, `consumes`,
  `dataport`, `attribute`, `has mutex|semaphore|binary_semaphore`, `include`),
  `connector` definitions, and `assembly` blocks: component instances, connections (type,
  name, `from`/`to` endpoint spans), groups, and `configuration` settings
  (`instance.attribute = value`, value as an opaque span).
- **Lookups:** `component(name)`, `instances`, `connections`, `configuration(instance)`.

### 7.11 SysML v2 adapter

- **Inputs:** the source text, its URI and the root dir (as in §2), and the
  `SysmlAst.TopUnit` that hamr/sysml's `SysMLParser.parse` produces from that text (the
  declarative AST HAMR already uses to build the instance model). No new SysML parser.
  `TopUnit` alone is not enough: it keeps no source text, and its positions are not exact.
- **Span normalization.** hamr/sysml's positions (`SysMLAstBuilder.toPosOpt` and the
  terminal-position helpers) use 0-based columns, and a rule context's length runs from
  its first token's start to its last token's *start*, excluding the last token. The
  adapter converts columns to 1-based and extends each span to the end of its last token,
  using a minimal SysML lexer over the source text (identifiers, literals, strings,
  comments, punctuation) that is used only to find token ends. Copying hamr/sysml's
  positions unchanged does not meet §2 or criterion 7.
- **Indexed:** packages, part/port/connection/attribute definitions and usages, and the
  GUMBO annex inside `language "GUMBO" /*{ … }*/`, with the same clause model and lookups
  as AADL GUMBO (§7.1). hamr/sysml keeps GUMBO ids and descriptors only as strings, without
  their positions, so the adapter re-scans each GUMBO annex text with the §7.1 GUMBO
  structure parser in its **SysML dialect**. That dialect uses `//` and `/* */` comments
  (which occur inside annexes in the test models) instead of AADL's `--`; Phase 0
  inventories any other differences against hamr/sysml's GUMBO grammar. The parser takes
  the host dialect as a parameter.
- **Acceptance of a file** means `SysMLParser.parse` returns a `TopUnit` *and* reports no
  errors: the AST builder can return a tree while forwarding builder errors. The front end
  also has halting paths, so the JVM call site wraps it as `tryParse` does today: a halt or
  exception becomes a diagnostic and no index.
- **Exemptions:** the adapter has no lossless token stream (comments and markers are
  available only where hamr/sysml or the GUMBO re-scan keeps them), and its recovery is
  whatever hamr/sysml provides. It is therefore exempt from criteria 1, 3, and 6 of §10;
  its limitations are documented. Criterion 2 is reported on the AST instead of token
  counts: files accepted, AST nodes indexed, GUMBO annexes re-scanned, nodes without
  positions. Improving hamr/sysml's recovery or positions is a separate task.
- **Performance:** criterion 9 applies to the adapter (normalization, re-scan, and index
  construction), measured separately from the hamr/sysml front end.

## 8. Integration

1. Add the new parsers next to the existing ones; do not delete the old ones until step 4.
2. Add adapters (in the JVM module, §2) that project the new symbol tables onto the
   existing `RustContainers.RustFile` / `CContainers.CFile`. The legacy projection is for
   compatibility only; the full recovered index stays available to callers beside it.
   Write a **compatibility matrix**, reviewed by the owner before Phase 3, that lists every
   value `MicrokitReporterPlugin` consumes and, for each, whether the projection must equal
   today's result or may differ, and why. It covers at least:
   - `structs` and `RustStruct.fields` (names and positions);
   - `getImpl`/`getImplH`, `functions`, `traits`, `methods`;
   - `externs` (including its cardinality, which the reporter asserts);
   - `RustFn.requires/ensures.gumboClauses` with `getAssumeClausePos`/`getGuaranteeClausePos`
     (clause ids, membership, and the legacy clause `Position`, §5.4);
   - `CFile.getMethgod`, `CFile.getField`;
   - for each collection: names, membership, cardinality, and iteration order.

   "Must equal" holds for every file the old parser handles. Allowed differences are
   reviewed **behavioral corrections**, not only more precise spans. For example, the new
   parser extracts `#[verus_spec(…)]` contracts that the old one ignores; artifacts the
   old scanner missed by skipping unfamiliar syntax may appear. Do not preserve an old
   omission or position bug just to pass parity, except where the matrix says the legacy
   projection reproduces it (e.g. the legacy clause `Position`). Update the reporter's
   expected outputs only after the owner has reviewed the diff.
3. **Reporter changes are allowed, guarded, and reviewed.** Today the reporter does unchecked
   lookups: for example `structs.get(threadid).get`, `getImpl(threadid).get`,
   `fields.get(s.name).get`, an assertion on the extern count, and the halting
   `getAssumeClausePos`/`getGuaranteeClausePos`/`getField`/`getMethgod`. Replace these with
   guarded lookups that follow a defined policy for missing and ambiguous artifacts:
   report a warning with the artifact and file, omit or mark that link in the report, and
   continue. The legacy name-keyed maps cannot hold several candidates. Where §4/§5.5
   return several candidates, the reporter uses the full index or reports the ambiguity;
   neither the adapter nor the reporter silently picks one, and neither manufactures an
   artifact to satisfy the old API.
4. Switch each consumer to the new parsers behind its **own selector**: one CLI/system
   property per consumer (Rust/C reporter `Parsers.parseRust`/`parseC`, AADL report, MSD),
   or one structured property with a per-consumer setting. Each defaults to the old reader.
   Once the owner signs off on a consumer, make the new parser its default and delete that
   consumer's old reader; the other consumers keep their own selectors and readers.
5. The new parser path must return recovered trees/indexes even when syntax diagnostics
   contain errors. Today's `tryParse` (`Parsers_Ext.scala`) catches non-fatal exceptions,
   discards the result when its local reporter has errors, and passes those errors on as
   warnings. Adapt or bypass that for the new parsers, distinguishing recovered syntax
   errors from I/O failures. Keep necessary I/O exception handling and the existing
   protection for the old parsers and MSD parser. Partial results are consumed only through
   the guarded lookups of step 3.
6. **AADL and XML consumers** follow the same steps with their own compatibility matrices:
   - `ReportUtil.parseAadl` (`Map[String, ModelPackageReport]`: packages, components, GUMBO
     annex positions per component, and `ModelPackageReport.libraryAnnexes`) is reproduced
     by an adapter over the §7.1 index, with today's line-based positions as the legacy
     values; its `assert`s become guarded lookups.
   - `Parsers.parseMSD` (`MSDParser`, producing `MSDContainers.system`) is reproduced by an
     adapter over the §7.4 index. Today's MSD positions carry line/column only: despite its
     counting reader, `MSDParser.buildPosition` sets offset and length to 0. The matrix
     records this, and whether the projection keeps the zeros or supplies real values.
   As with the Rust/C parsers, the old reader is the authority for legacy values while both
   exist. Each switches behind its own selector (step 4).
7. The other structural parsers and the SysML adapter have no consumer yet. They are
   delivered as indexes with tests; wiring them into the reporter, attestation, or other
   tools is separate work.
8. **Frozen oracle before deletion.** Deleting an old reader deletes the parity oracle. So
   before a consumer's old reader is deleted (step 4), persist its results for the parity
   corpus and every differential fixture: the old reader's revision, input file hashes, the
   compared fields (per the matrix), the old values, and the matrix-approved differences.
   The owner reviews this baseline. Switch-over requires that the baseline exists and that
   replaying it against the new parser's legacy projection passes. After deletion, parity
   (criterion 5) is regression against the frozen baseline. Regenerating the baseline is
   like regenerating golden files: only with the owner's explicit approval.

## 9. Slang coding rules (must follow)

The full rules are in the kekinian `CLAUDE.md`. The ones that matter most here:
- Every Slang file starts with `// #Sireum` and has `import org.sireum._` as the first import.
- Non-`@strictpure` methods use an explicit `return` on every path, including every `match`
  arm. `@strictpure` methods are single expressions (no `return`, `var`, loops or nested
  `def`s); prefer them where possible.
- No method overloading; no nested classes (put types at top level or in a top-level
  `object`).
- `@datatype` is immutable and `@record` is mutable; immutable types cannot hold mutable
  ones. The lexer/parser state can be a `@record` class or local `var`s with nested `def`s,
  but the resulting trees and symbol tables must be `@datatype`.
- Lambdas cannot capture `var`s; nested `def`s can mutate outer `var`s but cannot escape.
- `String` in Slang has no `+`; use `st"$a$b".render`. Read characters via
  `conversions.String.toCis(text)` and indexing (there is no `charAt`).
- `C` supports `<`/`<=` directly; convert with `c.toZ`.
- `Z` has no bitwise ops (use `U32` etc. if needed).
- Do not use `halt`, throwing assertions, or unchecked indexing/option extraction for
  input-dependent parser conditions, including hot loops. Report and recover instead.
- Calls with more than 3 arguments use named arguments.
- Keep Scaladoc in sync with any method you change.

## 10. Testing and acceptance

Test suites are plain Scala `TestSuite`s under `jvm/src/test/scala/...` (the
`hamr-codegen-test` submodule, `jvm/src/test`). Suggested suites: `RustParserTests`,
`VerusParserTests`, `CParserRobustTests`, and one `<Language>ParserTests` per §7 parser.
Criteria apply to every parser unless they name a language; §7.11 lists the SysML
adapter's exemptions.

**Corpus.** Run the parsers over:
- every `.rs` and `.c`/`.h` file under `jvm/src/test/resources` and under codegen output
  directories produced by the existing test suites;
- the INSPECTA models' generated crates;
- `vstd` sources and the Verus `examples/` directory, when a Verus checkout is available
  (skip with `cancel(...)` if not);
- sDDF and Microkit SDK headers/sources, when available (skip otherwise);
- for §7: every file of that language under `jvm/src/test/resources` and codegen output
  directories (AADL models, `.sysml` models, ROS 2 C++/Python packages, `.system`,
  `package.xml`, launch XML, `.json`, `Cargo.toml`, CMake files, Makefiles, `.msg`,
  `.camkes`), plus the INSPECTA models.

Local test runs may skip the external corpora (Verus, sDDF, Microkit), but phase exits that
cite criterion 2 and the switch-over require a **recorded corpus run** with those corpora
present. It produces a manifest: corpus revisions, included paths, file/token counts per
corpus, exclusions with reasons, unsupported constructs, and the criterion 2 numbers. A
skipped corpus never counts as passing.

**Acceptance criteria:**
1. **No crash.** No exception or `halt` on any corpus file, nor on random truncations,
   byte deletions and insertions of them (a seeded fuzz test, at least 1,000 mutations per
   run).
2. **Coverage.** 100% of HAMR-generated files of every language, and 100% of the AADL and
   SysML models in the test resources, parse with zero errors (SysML: hamr/sysml accepts
   them and the adapter indexes them). For structural parsers, opaque spans are allowed
   only where §4 *Tiers* and the language's §7 section allow them. ≥ 99% of
   `vstd` files and, separately, ≥ 99% of Verus `examples/` files parse with zero errors
   (two denominators, measured over the files of the pinned revision less documented
   exclusions); list the failures. Report parsed,
   opaque, recovered, and skipped spans separately, including token counts. Required
   grammar constructs may not be hidden as opaque regions to meet the zero-error target;
   ordinary macro token trees explicitly allowed by §3 are counted separately.
3. **Recovery.** Insert a syntax error into one item of a file. When the damage is within
   the recovery envelope (§4), every other item is still present in the symbol table with
   correct positions in the edited source. Equal-length edits preserve unaffected offsets;
   insertions/deletions shift subsequent spans by the corresponding source-length delta.
   Cover lexically closed damage inside an item, a missing or extra delimiter that the item
   boundary still bounds, and excessive nesting. For damage outside the envelope
   (unterminated comment/string, a missing `}` that makes later nesting undeterminable), the
   test asserts termination, lossless round trip, a diagnostic, items before the damage
   intact, and no later declaration reported as exact.
4. **GUMBO.**
   - *Verus contracts:* for every generated `*_app.rs` (and any other file with GUMBO
     comments in `requires`/`ensures`) in the test resources, each GUMBO id has exactly one
     clause entry in its function, its expression span matches the source, and it sits in
     the right marker region. This includes user-style edits: reordered clauses, extra
     comments, blank lines, clauses on one line, trailing commas.
   - *AADL and SysML GUMBO:* for every model in the test resources, each GUMBO clause id
     has exactly one clause entry per owner, with correct kind, id, and descriptor spans
     and the kind-specific payload of §7.1 (predicate span; case assume/guarantee spans;
     infoflow endpoints; handler port and contained clauses), and the result matches the GUMBO the instance model (AIR) records
     for that component.
   - *GUMBOX files:* for every generated `*_GUMBOX.rs`, each doc-comment id (§5.4) maps to
     all, and only, the functions whose doc comment carries it, with correct id and
     function spans; and the GUMBOX function name/position lookups the reporter uses give
     the expected results.
5. **Parity.** For the Rust, C, AADL, and MSD XML consumers (§8): for every file the old
   parser accepts (after its deletion: every file in the frozen baseline, §8 step 8), the legacy projection agrees with
   today's results as the reviewed compatibility matrix (§8) specifies; every allowed
   difference is listed there. Before switching the default, the reporter's existing tests
   pass, with any expected-output changes reviewed and approved by the owner.
6. **Round trip.** Concatenating all tokens' physical source slices and all trivia
   reproduces decoded input exactly, including EOF trivia, error regions, and C splices
   inside tokens (§4). Re-encoding valid UTF-8 files reproduces their
   bytes exactly, including BOM and original line endings. Test Unicode and NUL explicitly.
7. **Position spot checks.** Unit tests pin the name/item/body spans for a representative
   item of every indexed kind in every language. For the full tier this includes fields,
   parameters, locals, shadowing, destructuring, duplicate impl methods, and conditional C
   definitions; for the structural tier, only the bindings its §7 section indexes. C fixtures also
   cover typedef joins after `#endif` and a dependent ambiguous statement (§6.2), spliced
   identifiers and continued comments, and a declaration after `_Pragma(…)` on the same line.
   Structural fixtures also cover AADL case-insensitivity, feature group types with
   `inverse of`, multi-line GUMBO descriptors, and each GUMBO clause kind; C++ overloads,
   out-of-class definitions, and a raw string whose prospective delimiter is split by a
   backslash-newline; Python indentation errors and f-strings,
   XML mismatched end tags, JSON/TOML duplicate keys, Makefile/CMake conditionals,
   `.RECIPEPREFIX` set by each assignment operator (`=`, `?=` before and after a
   definition, `+=` onto a known prefix, `!=`, and a computed value) and branches that set
   different prefixes; and SysML span
   normalization (1-based columns, spans ending at the last token's end).
8. **Both Verus forms.** Paired macro/attribute fixtures and mixed files must provide
   equivalent artifact and GUMBO lookup results (allowing different source positions and
   source-form metadata), including loop contracts and proof-local bindings. Attribute-form
   fixtures also cover typed and closure named returns, function-level vs call-level `with`,
   erased struct fields, `proof_with!` attaching to the following statement, `proof_decl!`
   bindings in the surrounding scope, and `#[verus_spec]` on const/static items.
9. **Speed.** Record parse/index and repeated lookup benchmarks using the §4 protocol,
   demonstrate scaling, and report regressions against the spike baseline before sign-off.

**Verification commands** (from the kekinian root; module ids are in
`hamr/codegen/project.json`, where the Slang module is `hamr-codegen-shared` and the JVM/test
module is `hamr-codegen`):
- type check: `bin/sireum proyek tipe --slice hamr-codegen-shared .`
- compile: `bin/sireum proyek compile --slice hamr-codegen .`
- test: `bin/sireum proyek test --slice hamr-codegen --classes org.sireum.hamr.codegen.test.<Suite> .`

Replace `<Suite>` with an actual suite name. Positional arguments after the project
directory select root packages; use `--classes` for specific suites. In a standalone
hamr-codegen checkout, use `$SIREUM_HOME/bin/sireum` and add
`--project bin/project-standalone.cmd` before the project directory for each command,
as in the standalone build script. Do not use the kekinian-relative `bin/sireum` there.

Never regenerate or accept expected test outputs (golden files) without the owner's
explicit approval; report the diffs instead.

## 11. Phasing

| Phase | Deliverable | Exit criterion |
|---|---|---|
| 0. Spike (2–3 weeks) | Shared token/trivia/tree/diagnostic infrastructure designed for every tier (§4); Rust lexer + item-level parser (bodies initially token trees) + item index + clause parsing/comment attachment for both Verus forms; checked Verus grammar inventory (§5.3); GUMBOX doc-comment shape inventory (§5.4); per-language inventory of the constructs and marker forms codegen emits, with pinned language versions (§7); check of which GUMBO nodes hamr/sysml keeps with positions (§7.11); C feasibility samples and performance baseline | Every repo `.rs` file returns a tree/index without crashing; distinguish clean parses from recovered/opaque regions. On test resources, the legacy projection of GUMBO lookups matches the current parser on the fields the two can compare; every intentional difference (newly extracted `#[verus_spec]` contracts, native vs. legacy positions) is listed rather than counted as a failure. Final parity is governed by the reviewed matrix (§8). Report gaps, pinned versions, timings, and revised effort. The spike tests feasibility and revises the estimate; it does not claim broad syntax acceptance |
| 1. Rust full | Full bodies/expressions/patterns, error recovery, fuzz test | Criteria 1, 3, 6 for Rust |
| 2. Verus | Complete `verus!` mode, attribute form, proof containers, and Verus index fields, against the Phase 0 inventory | Criteria 2 (recorded corpus run), 4, 8 for Rust |
| 3. Rust integration | Compatibility matrix (owner-reviewed first), adapter, guarded reporter lookups, flag, parity test | Criteria 5 and 7 for Rust |
| 4. C | Lexer, parser, typedef table and conditional joins, macro heuristics, symbol table, adapter | Criteria 1–7 and 9 for C (criterion 2 from a recorded corpus run where sDDF/Microkit apply); documented conditional/macro limitations |
| 5. AADL + SysML | AADL/GUMBO parser (§7.1), SysML adapter (§7.11), `parseAadl` adapter and matrix | Criteria 1–7 and 9 for AADL; 2 (AST-based), 4, 7, 9 for the SysML adapter |
| 6. Data formats | XML (§7.4) with the `MSDParser` adapter and matrix, JSON, TOML, ROS 2 interface files | Criteria 1–3, 6, 7, 9 for each; criterion 5 for the MSD adapter |
| 7. Python + C++ | §7.3, §7.2 | Criteria 1–3, 6, 7, 9 for each |
| 8. Build + CAmkES | CMake, Makefile, CAmkES ADL (§7.7, §7.8, §7.10) | Criteria 1–3, 6, 7, 9 for each |
| 9. Switch-over | Per consumer (Rust/C reporter, AADL report, MSD), each through its own selector (§8 step 4): new parsers become that consumer's default and its old reader is deleted | For that consumer's parsers, all applicable criteria (criterion 2 from a recorded corpus run); its frozen oracle baseline persisted, owner-reviewed, and replaying cleanly (§8 step 8); then owner sign-off. A consumer may switch over before later phases finish |

Artifact lookups for locals become complete with full body parsing in Phase 1; Phase 2
extends them to Verus proof containers. Rust performance acceptance (criterion 9) is
reviewed during integration and before switch-over.

Phases 5–8 may run in parallel with each other once Phase 1 has fixed the shared
infrastructure.

Planning estimate: approximately 6–10 person-months for the Rust/Verus and C parsers, plus
roughly 3–5 person-months for the structural tier (C++ and Python the largest), assuming an
experienced compiler engineer and reuse of Sireum infrastructure. This is a
provisional estimate, to be revised after the spike; it is not the spike's duration, and
not a validated schedule.

Each phase is reviewed before the next one starts. Never create commits without asking
the owner first. Never push, including as part of an approved commit workflow. Never
regenerate or accept golden files without the owner's explicit approval.

## 12. Potential future work

Codegen also writes these languages. They are **not** part of this specification; each
would need its own tier decision and §7-style section before work starts:

| Language | Written by | Note |
|---|---|---|
| Slang/Scala, including build scripts | Arsit (JVM platform) | Likely an adapter over Sireum's own Slang front end, as for SysML |
| Shell scripts and polyglot `.cmd` scripts | Arsit run/build scripts; `.cmd` files are shell plus Slash/Scala | Needs a policy for the two embedded languages |
| INI-style `setup.cfg` | ROS 2 Python packages | |
| Java `.properties` | Arsit | |
| Device Tree source | Microkit MCS components | C preprocessor applies |
| DOT | ACT | Generated only |
| SMT-LIB | ACT proofs | Generated only |
| C2PO specifications and maps | R2U2 components | Generated only |

Also out of scope for now: auxiliary sources codegen copies in unchanged (for example the
user's own C libraries linked into Microkit components); the C and C++ parsers handle them
like any other file, but no index or acceptance target is set for them.
