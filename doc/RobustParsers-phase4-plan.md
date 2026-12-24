# Robust parsers, Phase 4: C (plan)

Status (2026-12-19): **plan reviewed; DC1–DC3 decided by the owner (the recommendations).** Implementation starts with step 0.
Since the Phase 9 switch-over (2026-12-24, `RobustParsers-phase9-c-plan.md`) the robust reader is the only one: the old
scanner (`CParser`), the selector (DC3), and the report's note are deleted, and the old scanner's results are frozen as
the parity baseline.

Requirements: `RobustParsers-requirements.md` §6 (C parser: lexer §6.1, grammar §6.2, symbol table §6.3), §4 (shared
architecture: recovery, certainty, never halt, linear time, limits, comment metadata), §8 (integration, guarded lookups,
selector, frozen oracle), §10 criteria 1–7 and 9 for C (criterion 2 from a recorded corpus run where sDDF/Microkit
apply), §11 ("documented conditional/macro limitations"). Inventory: `RobustParsers-phase0-languages-inventory.md`, *C*
(pin: C17 plus GNU extensions). Earlier phases: `RobustParsers-phase2-plan.md`, `RobustParsers-phase3-plan.md`.

## Starting point

- **Phase 0** left a C feasibility sample: `parsers/c/CLexer.scala` (lossless C17 lexer: splices removed logically with
  physical spans, directive lines and `_Pragma(…)` as trivia, digraphs, no trigraph replacement), a top-level scan in
  `CParserSpikeTest`, and its corpus: the C of the test resources (4,662 files), the sDDF and Microkit checkouts
  (`~/devel/git/sddf` at `2d68c4ac`, 554 files; `~/devel/git/microkit`, 7,332 files, not a git checkout), and the C of
  the expected-result bundles (3,479 entries). No crash, exact round trip, no lexer error on any of them. The top-level
  scan against the old parser: 287 names the old one reports and the scan does not, all false positives of the old one.
- **The consumer** is the Microkit reporter (Phase 3's file): for each thread `T` it reads `components/T/src/T.c` with
  `Parsers.parseC` and uses `CFile.getMethgod("get_p"/"put_p")` (`MicrokitReporterPlugin.scala:206`) and
  `CFile.getField("p_queue_n")` (`:213`), each for its position. The old `CParser` is a narrow scanner made for that
  file: before the first `#define` it records `volatile <type> <name>;` and the queue variable after it; after it, `bool`
  and `void` functions and `bool` globals; everything else is skipped character by character.
- **Owed by Phase 3:** its plan put the two C lookups under the guarded-lookup policy on the old reader (step 4); that
  was not done (they still halt when a name is missing). It is step 0 here.

## Compatibility matrix (C)

| # | Reporter use | Value | Rule | New source | Guard (today) |
|---|---|---|---|---|---|
| C1 | `cFile.getMethgod("get_p"/"put_p")` (`:206`) | the C interface function per port: name, position | Equal names for the functions the old scanner records (`bool`/`void` definitions after the first `#define`); position **DC1** | `function(name)`, definitions | `halt` |
| C2 | `cFile.getField("p_queue_n")` (`:213`) | the shared-memory variable per port: name, position | Equal names for the `volatile` globals before the first `#define` and the queue variable after each; position **DC1** | `global(name)` | `halt` |
| C3 | the rest of `CFile` (`CField.typ`, `isVolatile`, `CMethod.returnType`, `bool` globals) | built, never read | not compared | — | — |
| C4 | functions and globals the old scanner misses (other return types, other storage, after the first `#define` for globals) | not recorded | Corrected: recorded (the projection may give more than the old scanner; the reporter looks up by name) | full index | — |

## Decisions for the owner

- **DC1. C positions.** As D1 for Rust: (a) the old extents computed from the index (a function from its `bool`/`void`
  through its body, a variable from `volatile`/its type to its `;`), so the report changes only where the old scanner was
  wrong; or (b) native spans. **Recommendation: (a)**, as for Rust. **Decided (owner, 2026-12-19): (a).**
- **DC2. An independent oracle for C**, as syn/verus_syn were for Rust (Phase 2): clang's JSON AST
  (`clang -fsyntax-only -Xclang -ast-dump=json`, Homebrew clang 23 is installed) for files that compile with known
  include paths (sDDF, Microkit, the generated Microkit components), compared by source location on what both see:
  functions, globals, typedefs, tags, fields, parameters, locals, and their spans. clang preprocesses, so the comparison
  covers the branch clang takes in each conditional group, and declarations that macros produce are excluded.
  **Recommendation:** yes, as the check of declarations, scopes, and the typedef decisions; files clang rejects or that
  need unknown headers are counted, not compared. **Decided (owner, 2026-12-19): yes.**
- **DC3. The selector** follows D4: `org.sireum.hamr.codegen.parsers.c=legacy|robust`, with `HAMR_C_PARSER` as fallback,
  default `legacy`, read in `Parsers_Ext.parseC`; one note per run when robust. **Confirmed (owner, 2026-12-19).**
  **Deleted (Phase 9, 2026-12-24)** with the old reader and the note (`RobustParsers-phase9-c-plan.md`, DC5, DC6); a
  leftover setting is ignored.

## Steps

0. **Guard the C lookups (owed by Phase 3):** `getMethgod` and `getField` through `ReportLookup` on the old reader
   (missing: a warning and no link), with a test.
1. **Lexer to §6.1:** audit and complete the Phase 0 lexer: universal character names, every literal form with prefixes
   and suffixes, digraphs, trigraph warnings outside comments, splices inside tokens and comments (logical spelling,
   physical span), directive lines with their text (`#include` targets and `#define` names recorded), `_Pragma`. Round
   trip (criterion 6) on every corpus file, Unicode and NUL included.
2. **Conditional structure:** the directive tree (groups, branches, condition texts including the preceding
   alternatives for `#elif`/`#else`), branch regions, and the rules for branches that split declarations or share
   delimiters with the source around them (bounded recovery, uncertain regions with their conditions).
3. **Declarations and the typedef table:** all C17 declarations (§6.2 first two bullets) with a scoped typedef table
   (standard typedefs pre-seeded, earlier typedefs of the file, guesses for names from unseen headers, marked), each
   independently parseable branch parsed with isolated typedef state, the conservative join after `#endif` (conditionally
   ambiguous names; ambiguous nodes with both readings tagged with their conditions).
4. **Statements and expressions:** the full grammar, `_Generic`, `_Alignof`, `offsetof`, compound literals, designated
   initializers; the GCC/Clang extensions of §6.2 (`__attribute__`, `asm` with operands, `typeof`, statement expressions,
   `__extension__`, `__builtin_*`, case ranges, labels as values, …), the "policy, not corpus" ones with synthetic
   fixtures.
5. **Macros as syntax:** the heuristics of §6.2 (a call in specifier position, qualifier-like macros, a bare macro
   statement without `;`), with the named generated-code fixtures (`STACK_FRAME`, `SF`, `DeclNew*(x);`, `DEFINE_MODULE`);
   guesses and opaque spans marked.
6. **Symbol table (§6.3):** `CFile(items, includes, macros, errors)`; functions (definition or prototype, return type,
   parameters, storage, attributes, name/signature/body spans), globals, struct/union/enum with members, typedefs,
   errors; fields, parameters, and locals (with `for` declarations) with scopes and conditional provenance; the lookups
   (`function`, `global`, `typedef`, `struct`, `fields`, `field`, `parameters`, `locals`, `bindings`, `symbolAt`,
   `allSymbols`) with candidates and ambiguity as §4 and Phase 2 do; markers, placeholders, edit-policy headers.
7. **Recovery and limits (criteria 1, 3, 9):** no crash and no halt on any input; damage confined to the item or the
   branch; the deletion and edit grids and seeded fuzz as for Rust; nesting limits; linear time with the scaling test.
8. **Corpus and oracle (criterion 2, DC2):** the recorded run on the test resources, sDDF, Microkit, and the bundles:
   every file parses, unparsed regions recorded and counted; the clang comparison.
9. **Integration (criterion 5):** `CLegacyProjection` onto `CContainers.CFile` by the matrix, a parity test against the
   old `CParser` on the corpus with categories as in Phase 3, the selector (DC3), the robust path in `Parsers_Ext`.
10. **Position spot checks (criterion 7) for C:** every indexed kind, fields, parameters, locals, shadowing, conditional
    C definitions (duplicates in two branches), typedef joins after `#endif`, a dependent ambiguous statement, spliced
    identifiers and continued comments, a declaration after `_Pragma(…)` on the same line.
11. **Documentation of the limitations** (conditionals, macros) as §11 asks; reviews (Codex, or a fresh Claude) with the
    Phase 3 fixes in the first one; fixes; the recorded run; commit with the owner's approval.

Steps 1–6 are the parser; reviews come after step 6 and after step 10, as in Phase 2. Phase 4's size is close to Phase
2's.

Exit criterion (§11): criteria 1–7 and 9 for C, criterion 2 from the recorded corpus run, and the documented
conditional and macro limitations.

## Progress

- **Step 0 (2026-12-19):** `CFile.methods(name)`/`fields(name)` give the candidates; `ReportLookup.unique` links one
  and warns on none or several; both C lookups of the reporter go through it. Test in `RustReporterParityTest` (guard
  tests). MicrokitTests 39 pass; the 61 legacy report files are identical to before.
- **Step 1 (2026-12-19):** the lexer now takes universal character names in identifiers (the logical spelling has the
  characters they name, so `café` and `café` are one name; the physical span keeps the spelling) and warns about a
  trigraph outside a comment (not replaced; the dialect is in the Scaladoc). Already there from Phase 0 and now under
  fixtures (`CParserUnitTest`): splices inside identifiers, literals, and comment delimiters; prefixes and suffixes;
  digraphs; directives and `_Pragma` as trivia with tokens around them. Recording `#include` targets and `#define`
  names (§6.1, last bullets) is done with the directive structure in step 2. Corpus: 4,663 resource files, 4,897 sDDF
  and Microkit files, and 3,479 bundle entries lex without an error and round-trip exactly.
- **Steps 2–6, first pass (2026-12-19, uncommitted):** `CDirectives` (directive lines with names, targets, function-like
  macros; conditional groups with each branch's own and full condition, regions, and token ranges; errors for an
  unmatched or unterminated conditional), `CTypeNames` (the scoped typedef table, one undoable stack), `CIndex` (the
  §6.3 table: symbols with name, own, and whole-declaration spans, scopes, conditional provenance, `uncertain`,
  `guessed`, `ambiguous`; lookups by name and owner through `ChainIndex`, `symbolAt`/`scopeAt` through `SpanTree`),
  and `CSyntax` (the parser). How conditionals are read: at a list boundary (file, `extern "C"`, members, block,
  enumerators) each branch of a group is parsed on its own with the typedef state before the group, and the state after
  is the join of §6.2 (`CondTypedef` with its condition; a later `T * x;` gives an ambiguity with both readings). A
  group that is not parseable branch by branch (a construct runs past a branch, or a branch closes a brace it did not
  open), or one met inside a construct, falls back: the parser takes one branch with the source around it (at a
  boundary the first that parses without an error; else the first not literally `0`) and records the others as opaque
  regions with their conditions. A branch of `#if 0` or one that needs C++ (`__cplusplus`) is kept opaque when it does
  not parse. Macros as syntax (§6.2), each kept opaque or marked as a guess: qualifier and attribute macros before or
  after the type, after `*`, before a tag, and after a declarator (`__THROW`); a type-producing macro
  (`DL_IMPORT(T) x`); macro declarators (`EXFUN(f, (double))`, `__P((…))`); an object-like macro on its own line
  (`__BEGIN_DECLS`); macro invocations as declarations, members, enumerators, parameters, statement heads
  (`NETIF_FOREACH(n) { … }`), statements without `;`, leading arguments (`SF`, `CALLER (T) x`), blocks or statements
  as arguments, and between operands; a macro inside a string run. A guessed type name stays known after the scope
  where it was guessed. K&R definitions (not required, §6.2) are recovered: the declaration list types the parameters.
  Corpus (driver in the scratchpad, not yet a test): the 4,581 test-resource C files and 6,903 C files of sDDF,
  Microkit (its source, libvmm, seL4, the SDK's kernel build trees, newlib headers) parse with no error and no crash;
  excluded as not C: C++ headers (`/c++/`, GCC's `plugin/include`, googletest) and the seL4 build's `*_temp.c`
  preprocessor inputs (linker script, bitfield specs). Fixtures so far: lexer and directives (`CParserUnitTest`, 6).
  Still to do in these steps: fixtures for declarations, the join, ambiguity, scopes, and each macro form; the
  remaining checks against §6.2's list.
- **Fixtures and recorded corpus run (2026-12-19, uncommitted):** `CParserUnitTest` has 17 fixtures: lexer and
  directives; declarations and their spans (several declarators, tags, an anonymous member, bit fields, a function
  pointer, prototype and definition); parameters, locals, labels, scopes, shadowing, `bindings`, `symbolAt`; branches
  parsed on their own with duplicates and conditions, the join (typedef on every path; `CondTypedef` and the ambiguity
  with both readings); branch-local guesses; groups not parseable branch by branch (`extern "C"` split, a split `if`
  head); `#if 0` prose and C++ branches; the named generated-code macro fixtures (`STACK_FRAME`, `SF`, `DeclNew*`,
  `DEFINE_MODULE`); the macro forms from seL4, newlib, lwIP, and Python headers; the GNU/C11 constructs "policy, not
  corpus"; recovery; K&R. Fixing them: a declarator's symbol is created before its initializer (the name is in scope
  there; locals in a statement expression follow it in source order); an unnamed bit field is no member; a macro call
  alone on its line is a macro invocation, not an attribute of the next declaration; `f __P((…))` is a function.
  `CParserCorpusTest` (new): 4,584 resource files (10.8 MB) and 6,903 sDDF/Microkit files (130.7 MB) parse with no error
  and no crash (resources: 5,558 opaque and 3,802 uncertain regions, 0 ambiguities; sDDF/Microkit: 14,463 opaque, 7,635
  uncertain, 5,884 ambiguities; 3.5 s and 9.0 s in parallel); scaling x8 to x64 of one file: ratio 9.0 (linear 8).
  Runs per class in clones of one core (`out-parsers`): CParserCorpusTest 3/3, CParserSpikeTest 6/6, CParserUnitTest
  17/17; no tracked file changed by the runs.

## Codex review of steps 0–6 and the Phase 3 fixes (p4a)

Brief, snapshot, and review: `codex-p4a-*` in the review archive. 17 findings (2 P1, 15 P2), all fixed (2026-12-19), each
with a fixture in `CParserUnitTest` (now 31) or a check in `CParserCorpusTest`/`RustReporterParityTest`:

1. P1 An invalid universal character name crashed the lexer: now reported, its spelling kept.
2. P1 Recursion past the nesting limit (chained `sizeof`, prefix `++`, nested tags, nested groups): all bounded.
3. Looking past a macro call decided the next group: lookahead (`nextIdx`, `la`, `skipFrom`) decides nothing; optional
   tokens after a construct are peeked (`peekP`).
4. A declaration read across a fallback branch was presented as exact: tokens of such branches are counted as they are
   read, and a declaration, signature, or tag that read one is uncertain.
5. Ambiguities lost their condition (`T(T);`) or missed a reading: the condition is taken before the readings; `sizeof(T)`
   and `(T)(x)` record both readings, the cast's tried on its own.
6. A guess joined with an undeclared path lost its provenance: a `guessed` flag on each table entry, kept by the join,
   reported in `CTypeName`.
7. An enumerator of an enum in a member list was forgotten after the struct: a member list carries its names out.
8. A type on its own line was taken for a macro: more standard and POSIX typedefs, and a word not spelled like a macro
   is a macro only when the declaration it starts does not parse.
9. An enum bit field was taken for a macro before the tag: those rules need a type after `:`.
10. `_Atomic(…)` and `typeof(…)` operands were skipped: parsed.
11. Return types lost nested declarator layers: the function's own parameter list is left out of the declarator text.
12. Attributes of tags and parameters were dropped: kept.
13. Tag spans: `declSpan` is the specifier, `span` the whole declaration.
14. `extern int x = 1;` is a definition.
15. Quadratic work: the join is sparse (paths without an entry share one meaning), `tokBranch` is built in one sweep,
   the condition text of a long `#elif` chain names alternatives past 16 by count, the first undecided group per
   start token is tracked (`chainHead`), and fallback region reasons carry the group's own condition. The corpus test
   checks linear time in the branches of a group, the nesting of groups, and the length of an `#elif` chain.
16. (Phase 3) The projection's `visibleItems` was quadratic: braces matched once, hidden bodies merged and swept with the
   items.
17. (Phase 3) The parity test accepted wrong attribute-form clause ids: the projected ids and D2 positions are derived
   from the index and checked whatever the old scanner gives; an attribute-form fixture added.

Also from the review: `CMark`/`reset` now restore the limit, `cut`, depth, and the parser's flags; the branch-isolation
fixture now fails if a guess leaks; the corpus test checks that every function and variable the old scanner records in
a component's `T.c` (214 files, 2,636 names) is in the index.

Runs (per class, clones of one `out-parsers` core): CParserUnitTest 31/31, CParserCorpusTest 5/5 (both corpora with no
error; scaling ratios 9.4, 10.1, 9.6, and 7.8 against 8), CParserSpikeTest 6/6, RustReporterParityTest 3/3,
MicrokitTests 39/39 with the old Rust reader and 39/39 with the robust one, each reader's 61 reports identical to its
Phase 3 baseline; no tracked file changed by the runs.

## Step 7: recovery and limits (2026-12-19)

`CParserRecoveryTest` (new, 6 tests), as `RustParserRecoveryTest` for Rust:
- criterion 1: 1,200 seeded mutations (truncations, deletions, insertions of C-specific text: directives, splices, NUL,
  BOM, UCNs, digraphs, trigraphs, GNU forms) of 60 resource files: no crash, every one lossless;
- criterion 3 inside the envelope: garbage, a stray `)`, an unclosed `(`, 2,000-deep nesting, and an equal-length edit
  in one function's body (300 cases): every symbol outside the function kept exactly (shifted spans, not uncertain),
  the damage reported, its regions inside the function; damage in one branch of a group leaves the other branch;
- criterion 3 outside the envelope: an unterminated comment (later `*/` broken, C comments do not nest) and a deleted
  `}` in 60 files: termination, lossless tokens, a diagnostic, the symbols before the damage intact, none after it exact;
- grids: each of 181 tokens of a file with every kind of item deleted, or replaced by `@` (362 cases): lossless, and
  every top-level item outside the edited one (and the item or group after it) kept exactly, unless a brace was edited;
- criterion 6: round trip with Unicode, NUL, a BOM, CRLF, splices in tokens and comments, unterminated literals, EOF.

Found and fixed: `skipBalanced`/`skipFrom` counted all brackets alike, so skipping an unclosed `(` consumed the body's
`}` (now they match by kind and stop at a closer of an enclosing construct); `sync`, `addError`, `attrHere`, and an
enumerator's optional `,` decided a group right after an item (now they look without deciding). The envelope is in
`CSyntax`'s Scaladoc, with one documented limit: a missing `;` right before a conditional group reads into the group
(C lets a group continue a declaration), which joins the damage (fallback, uncertain).

Runs (clones of one `out-parsers` core, a temp folder each): CParserRecoveryTest 6/6, CParserCorpusTest 5/5,
CParserUnitTest 31/31; no tracked file changed by the runs.

## Step 8: corpus and clang oracle (2026-12-19)

The recorded corpus run is `CParserCorpusTest` (step 2 of this plan's progress, extended in the review fixes). The
oracle of DC2 (tools and the recorded run in the review archive, `phase4-tools/oracle/`): a libclang visitor (`cvisit.c`)
lists the declarations clang sees in a file's own text, with name offsets, extents, and definition status, leaving out
those from macro expansions; `oracle.py` compares them with the robust parser's symbols. Include paths: every header
directory under the file's project root, the Microkit 2.3.1 SDK, and sDDF; AArch64 freestanding for Microkit and sDDF
files. Two tiers: files clang compiles without an error are compared in full (recall of clang's declarations, precision
of the parser's unconditional symbols, definition status, end offsets); files with errors (missing headers, mostly ROS 2
and seL4 configurations) only for recall, over the declarations clang still makes valid.

Run of 2026-12-19 over 11,484 files (4,581 resource, 6,903 sDDF/Microkit): 3,552 compared in full, 7,932 recall-only;
about 508,700 declarations agree by kind, name, and name offset (93,849 functions, 128,513 variables, 193,250
parameters, 22,397 fields, 44,184 enumerators, 14,773 typedefs, 8,669 tags, 33 labels). Every difference is classified:
- conventions: libclang calls a local without initializer and a tentative definition no definition (C17 6.7p5,
  6.9.2 do); its extent stops before an `asm` label or attribute (macro) after a declarator;
- best effort: 594 declarations in a branch the parser skipped by fallback where clang took it; 12,705 of the parser's
  symbols in a conditional branch clang did not take;
- recall-only (clang without the definitions of macros or headers): macros clang read as declarations (1,760; the parser
  keeps them opaque), qualifier macros read as names (137), type names read as parameter names (220), another kind at
  the same place (136), `static_assert` without `<assert.h>` (2); these excusals are heuristic, as clang's own reading is
  unreliable there;
- two tags both declare at another mention; two tag mentions the parser took as declarations that a header declares.

The oracle found five parser bugs, fixed with fixtures in `CParserUnitTest` (now 34): a mention of an undeclared tag
declares it as an incomplete type (C17 6.7.2.3; recorded once per scope, branch-isolated, as a guess since a header may
declare it); `typedef T U MACRO("…");` took T for a macro; a lowercase macro call alone on its line at file scope
(`compile_assert(n, e)`) became an attribute of the next function; `* A B` took A for a qualifier macro when B is one
(`*rootSlot UNUSED`); two names before `)` or `,` in a parameter (`__order __unused`) took the first for a macro.

Runs (clones of one core, a temp folder each): CParserUnitTest 34/34, CParserCorpusTest 5/5, CParserRecoveryTest 6/6;
no tracked file changed by the runs.

## Step 9: integration (2026-12-19)

- `CLegacyProjection` (reporting package): the robust index onto `CContainers.CFile`: every file-scope function
  definition (C1) and variable (C2) in source order, more than the old scanner records (C4); positions are the old
  scanner's extents (DC1): a function from its `bool`/`void` (else its first type word) to its body's `}`, a `volatile`
  or `bool` variable from that word to its `;` (end line and column the delimiter's, length before it), another variable
  from its first type word to just after its name.
- The selector (DC3): `org.sireum.hamr.codegen.parsers.c=legacy|robust`, else `HAMR_C_PARSER`, default `legacy`, an
  unknown value a warning and the old reader; the robust path (`Parsers_Ext.parseCRobust`) passes syntax errors on as
  warnings, gives none only for a file it cannot read, and notes the reader once per run.
- `CReporterParityTest` (new): the old scanner against the projection on every resource C file it accepts (2,094 of
  2,113), items matched by name in two passes (equal positions first): 2,148 functions and 1,128 variables equal; the
  rest in categories of the old scanner's own errors (matrix notes): a name it took from a parameter (114), a function
  body (115), a struct member (9), a directive (1), or none (38); a prototype read through the next body (53); a
  prototype read through its definition's body (1); and 10,280 functions and variables it does not record (C4).
  Differential fixtures (LF, CRLF, a prototype, other return types) each give exactly their categories.
- End to end: MicrokitTests 39/39 with the old C reader (its 61 reports identical to the Phase 3 baseline) and 39/39
  with the robust one (`HAMR_C_PARSER=robust`): 41 reports identical, 20 differ only by the reader's note in the tool
  report's warnings; no C position changed. No tracked file changed by the runs.

## Step 10: position spot checks, criterion 7 (2026-12-19)

`CParserUnitTest` (now 35) pins, in one fixture of 39 lines, 41 facts with their spans (line, column, and text): the
name, extent (`declSpan`), whole declaration, signature, and body of an item of every indexed kind (a function
definition and a prototype, globals with several declarators, a typedef, struct, union, and enum tags, enumerators,
fields, parameters in prototype scope, locals with shadowing in a block and a `for`, a label, an uncertain global and an
error item after damage), conditional definitions (a typedef on both paths, a prototype on one, each with its
condition), a typedef join after `#endif` (a typedef on every path; one on some paths only) and the statement depending
on it with both readings, a spliced identifier (physical span, logical name), a block comment closed across a splice and
a line comment continued by one, a declaration after `_Pragma(…)` on the same line, and the comment metadata (an
edit-policy header, keyword and positional marker pairs, a placeholder). Earlier fixtures pin the rest of criterion 7's
C list (scopes and `bindings`, `symbolAt`, duplicates under conditions). Run: CParserUnitTest 35/35 (clone of one core,
own temp folder); no tracked file changed.

## Codex review of steps 7–10 (p4b)

Brief, snapshot, and review: `codex-p4b-*` in the review archive. 11 findings (10 P2, 1 P3), all fixed (2026-12-20):

1. A qualified return type (`volatile void *f`) moved the C1 start to `volatile`: a method starts at the first `bool` or
   `void` of its declaration whatever comes before it. The parity test's prototype categories now need the particular
   occurrence: the old item starts at a prototype's own `bool`/`void`, the projection starts where the old scanner starts
   the definition (computed from the tokens), and no `{` lies between them; a negative test feeds the old wrong start
   and a dropped function back and expects a difference.
2. A `bool` queue variable after a `volatile` one ended at `;`: the projection follows the old scanner's phases (before
   the first `#define`, only a `volatile` variable ends at `;`; after it, a `bool` one).
3. Tags were joined by union: they are joined per path like typedef names (`CondTypedef` for a tag declared on some
   paths), and a later mention declares the tag again unless its own condition implies the declaration's (a syntactic
   check of conjuncts, with De Morgan for `!(a || b)`).
4. A definition's parameter-list tags were forgotten in its body: the prototype scope's tags are replayed into the body.
5. Three name heuristics picked a macro the file defines as the declared name: an unknown name the file defines is read
   by its definition first (`macroRoleOf`: nothing, qualifiers, storage classes or attributes; a type; `, …`; an alias
   of a type), with prefix and suffix fixtures for each rule. Only definitions before the use and not in another branch
   of a group around it apply (`#ifdef MCS` `void point(void) {…}` `#else` `#define point()`).
6. The standalone-call rule detached prefix attributes (`align(16)` on its own line): not for a macro the file defines
   as an attribute or a type.
7. The oracle's excusals did not check their explanations: the visitor now reports each variable's storage class and
   initializer and the tags headers declare; a definition convention needs those facts, an end after clang's needs the
   whole gap to be attributes or asm labels ending exactly at the robust end, a skipped branch needs the branch not to
   be a list of items, a tag at another mention needs that mention earlier, conditional (or invalid for clang) and in
   the same kind of scope, and a guessed tag mention needs a header that declares the tag. `oracle.py selftest` feeds
   wrong records to each check.
8. The projection was quadratic for `int a0, …, aN;`: the name-only start reads the declaration's first words only;
   `CReporterParityTest` times it (x8 input: x2.5 to x7.2 time).
9. The conditional recovery fixture's `@` is lexer trivia: it uses `int a1 = ;`, requires a `CParser` diagnostic, the
   damaged declaration uncertain, both branches still read on their own, and everything else exact.
10. The grids excused too much: the next item only when the edited token can join items (`;`, `,`, a bracket), typedef
   users only when the edit lost that typedef (by identifier tokens), and every other item, expected or not, compared.
11. An explicit `struct S;` was marked guessed: no longer.

The stricter oracle exposed what its broad skipped-branch excusal had hidden: at a boundary, a group whose branch had a
parse error fell back to taking no branch, so an include-guarded header with one unparsed declaration lost all its
symbols without a diagnostic (281 files, 1.2 million characters of the corpus). The fallback now takes no branch only
when every branch may hold no C (`#if 0`, C++); otherwise the default branch is read and its errors reported. The
errors this surfaced were fixed: an attribute macro with literal arguments inside a nested declarator
(`(LIBXML_ATTR_ALLOC_SIZE(1) *f)`), a `for` declaration whose type is a typedef on some paths only, and macros the file
defines as nothing or `, …` after an expression (lwIP's `WRITE_DELAYED`). What remains are real syntax errors in lwIP
code no configuration compiles (`ipv6cp.c`'s `PPP_OPTIONS` prototypes, `lwip_check.h`'s missing `;`), which
`CParserCorpusTest` lists as known defects and requires on exactly their lines. Skipped text fell to 213,000 characters
(no region over 2,000), and the corpus gained about 4,100 symbols (1,221 functions). A recovery case the sample now
reaches was also fixed: a stray `)` or `]` in a block is reported and skipped, not taken for the block's end.

Oracle (11,484 files; recorded in the archive's `phase4-tools/oracle/recorded-run.*`): 3,552 compared in full; every
remaining category carries checked evidence, with 7 `extern`-through-a-header-macro definitions (`XMLPUBVAR`) as a
documented limit; 431 more variables, 31 parameters, and 10 functions agree than in the step 8 run.

Runs (clones of one core, own temp folders): CParserUnitTest 45/45, CParserCorpusTest 5/5 (scaling 8.5, 9.8, 8.9, 8.8
run alone; 16.4 for nesting when four classes ran together under load 50), CParserRecoveryTest 6/6 (inside the
envelope 300 cases, outside 60 files, grids 362 cases, no failure), CReporterParityTest 4/4, MicrokitTests with the
robust C reader 39/39 (4 ignored), its 61 reports as in step 9 (41 identical to the old reader's, 20 differing only by
the parser note). No tracked file changed by the runs.

## Step 11: limitations and the recorded run (2026-12-20)

### Limitations: conditional compilation

What the parser does not do, and how each case shows in the index (`CSyntax`'s Scaladoc states the same envelope):

- **No configuration.** Conditions are kept as text, never evaluated (only a literal `#if 0` is known false), and no
  combination of nested groups is enumerated. Each symbol carries its innermost branch (`cond`), and
  `CDirectives.conditionOf` gives the full condition.
- **Branch by branch only where it fits.** A group is read branch by branch only at a list boundary (file, `extern "C"`,
  members, block, enumerators), and only when each branch is a whole list of items. Otherwise one branch is read with the
  source around it, and what was read across it is `uncertain`; the other branches are opaque regions with their
  conditions. The recorded run has 2,394 such skipped branches: 2,206 in sDDF/Microkit, 182 in `results/`, 6 in the
  resources. No branch at all is taken only when every branch may hold no C (`#if 0`, `#ifdef __cplusplus`); a C branch
  with an error is read and its errors are reported.
- **Joins are conservative.** Typedef names and tags are joined per path after `#endif`. A name that is a typedef on some
  paths only is `CondTypedef`, and a construct depending on it is recorded with both readings. A tag declared on some
  paths only is declared again at a later mention. Whether one condition implies another is decided syntactically,
  over the conditions' preprocessing tokens (conjuncts at the top level, with `||` binding weaker than `&&`, De Morgan
  for `!(a || b)`, and `defined X` as `defined(X)`), and claimed only when it holds. So a mention under an equivalent
  condition written differently declares the tag again: a guessed, redundant declaration, never a missing one. An include guard is a group like any other, so a
  typedef inside one is `CondTypedef` with `!defined(G)` after it.
- **Damage before a group.** A construct damaged at its end (a missing `;`) right before a group can read into the
  group (C lets a group continue a declaration); the group then joins the damage and is read with fallback, uncertain.

### Limitations: macros

- **Nothing is expanded.** A declaration a macro produces (`DECLARE_X(name);`, `LIST_HEAD(h, e) head;`) is an opaque
  invocation; the names inside it are not indexed. The manifest counts these regions by kind (`macro invocation used
  as a declaration`: 9,476 in sDDF/Microkit, and so on).
- **What decides a macro's role.** An unknown name the file itself defines is read by its definition: expanding to
  nothing, to qualifiers, storage classes or attributes, to a type, to `, …`, or to the name of a type. What applies at
  a use: the `#define`s and `#undef`s before it, the last one on every path to the use deciding and later ones in groups
  the use is not in adding their roles; not those in another branch of a group around the use, nor those in an `#if 0`
  branch. A name defined as another resolves through the same rules at the use. A function-like macro applies only
  when called (and then also where the file declares the name); an object-like one never takes the parentheses after
  it. Otherwise its spelling (all capitals) and position decide, by the §6.2 heuristics; the symbols that depend on
  such a reading are marked `guessed`. Conditions are not evaluated here either: a definition on some paths only is
  taken as possible.
- **Headers are not read.** A macro defined in a header the file includes is judged by spelling and position. So
  `extern` hidden in such a macro (libxml's `XMLPUBVAR`) is not seen, and the declaration is taken as a definition
  (7 in the oracle run). Unknown type names are guessed as types where only a declarator can follow them, also
  marked `guessed`.
- **Function-like macros.** These are only an attribute (`__attribute__` and the like) or opaque: one producing
  parameters (`MCS_COND(…)`), a declarator (`EXFUN(f, (double))`), or statements passed as arguments is an opaque
  region with its reason.
- **K&R definitions** (not required by §6.2) are recovered: the declaration list types the parameters.

### The recorded run

Runs per class in clones of one compiled core, each with its own temp folder (`--java -Xmx6g`), on an Apple M3 Max
under other sessions' load (load average 12 to 50). Corpora: the test resources at test-submodule revision `f64abea0`
(the tree also held another session's uncommitted gumboc files); sDDF at `2d68c4acbd7f`; the Microkit install tree
under `~/devel/git/microkit` (the SDK, libvmm, seL4, the kernel build trees, the toolchain headers; not a git checkout).

| Criterion | Result |
|---|---|
| 1 No crash | Every corpus file parses without a crash; the seeded fuzz runs 1,200 mutations of 60 files with no crash and nothing lossy (`CParserRecoveryTest`) |
| 2 Coverage | Test resources: 4,592 files, 1,195,850 tokens, 0 errors; 0.47% of tokens opaque, 0.98% uncertain, nothing recovered. Bundles: 3,479 entries, 833,831 tokens, 0 errors; 0.88% opaque. `results/`: 16,597 files, 4,487,366 tokens, 0 errors; 0.84% opaque; 374 rosidl FastRTPS headers left out as C++. sDDF/Microkit: 6,903 files, 14,893,697 tokens; 0.88% opaque, 118 tokens recovered. Errors only in the 4 known lwIP defect files, on exactly their lines; 776 C++ headers and 198 seL4 preprocessor inputs left out. Opaque regions by reason: the manifest lines of `CParserCorpusTest` |
| 2 Oracle (DC2) | 11,484 files against libclang: 3,552 compared in full and 7,932 for recall; every remaining category carries checked evidence (archive `phase4-tools/oracle/recorded-run.*`, `oracle.py selftest`) |
| 3 Recovery | Inside the envelope: 300 cases with 0 failures. Outside it: 60 files with 0 failures. Grids: 362 cases with 0 failures. The conditional case damages one branch and leaves the rest exact |
| 4 GUMBO | Not applicable: C carries no GUMBO ids (§6.3) |
| 5 Parity | 2,098 files the old scanner accepts: 2,175 methods and 1,128 fields at equal positions; every other difference in a category of the matrix; 61 Microkit reports as in step 9 (MicrokitTests 39/39 with the robust reader) |
| 6 Round trip | Every resource, sDDF/Microkit, and bundle file round-trips exactly (`CParserSpikeTest`; Unicode, NUL, and physical slices in `CParserRecoveryTest`) |
| 7 Positions | `CParserUnitTest` 45 fixtures, the criterion 7 fixture of step 10 among them |
| 9 Speed | Below |

**Speed (criterion 9).** Two warm-up rounds, then five timed ones, on one thread, including file reads.

| Measure | Result |
|---|---|
| Test resources (4,592 files, 10.9 MB) | New parser 3.7–4.3 s (medians of two runs); the spike's lex and top-level scan 1.75–2.2 s |
| The 3,423 files the old scanner accepts | New parser 2.5–3.1 s; old scanner 0.74–0.89 s |
| Largest file (`arm_neon.h`, 31,900 lines, no I/O) | 339–391 ms |
| `insn-flags.h` (the spike's largest file, 20,460 lines) | About 470 ms; the spike's scan 127–181 ms |
| Generated 10,043-line file (copies of a Microkit component) | 95–102 ms, against the one-second target |
| Lookups on a built index (314 symbols) | `function` 258 ns, `global` 370 ns, `symbolAt` 432 ns, `bindings` 281 ns, `fields` 213 ns per call |
| Scaling (×8 input, linear 8) | Branches 8.8, nesting 9.0, `#elif` chain 8.9, file size 7.9 |

The new parser does more than either comparison point: the spike only scanned top-level declarations, and the old
scanner only matches `bool`, `void`, and `volatile`. It is about 2–3 times the spike's time per byte, and linear. The
nesting ratio reached 16.4 once, when four classes ran together under load 50; run alone it was 9.0–9.8.

Runs (`p4/runs8`): CParserUnitTest 45/45, CParserCorpusTest 8/8, CParserRecoveryTest 6/6, CReporterParityTest 4/4,
CParserSpikeTest 6/6, MicrokitTests with the robust C reader 39/39. No tracked file was changed by the runs.

Phase 4's exit criterion (§11) is met: criteria 1–3, 5–7, and 9 for C (4 does not apply), criterion 2 from this
recorded run, and the conditional and macro limitations above. A last review of the p4b fixes and this step comes
before closing.

## Codex review of the p4b fixes and step 11 (p4c)

Brief, snapshot, and review: `codex-p4c-*` in the review archive. 13 findings (11 P2, 2 P3), all fixed (2026-12-20):

1. `condImplies` claimed false implications (`A || B && C` implied `C`; deleting spaces made `defined X` into
   `definedX`): conditions are normalized over their preprocessing tokens, `||` is split before `&&`, `defined X` is
   `defined(X)`, and a target is implied only when it, or one of its disjuncts with all its conjuncts, is among the
   implied conjuncts. Step 11's claim (redundant, never missing, declarations) now holds.
2. Macro roles ignored `#undef`, applied `#if 0` definitions, and resolved aliases with later definitions: the
   directives of a name are walked back from the use to the last one on every path to it, `#undef` included, `#if 0`
   branches skipped, and an alias resolved the same way at the use.
3. A declaration of the name hid a called function-like macro (`int align;` … `align(16) void f(void)`): no longer.
4. An empty object-like macro took the parentheses after it (`g E((…))`): only a function-like macro takes arguments,
   at every site that skips them.
5. Quadratic paths: repeated identical definitions are kept once and a lookup stops at the last decisive directive;
   enclosing parentheses of a condition are stripped in one pass; the projection scans a declaration's prefix once for
   all its declarators. Tests: 5,000 repeated definitions, 20,000 nested parentheses, and the projection with a prefix
   as long as its variables (x8 input: x5.5 to x8.9 time).
6. The projection started at a `void` inside `ATTR(void)`: a `bool`, `void`, or `volatile` counts only as the old
   scanner matches it (whitespace before it, whitespace or a comment after it). Fixture `attr_arg.c`.
7. Parity excused a missing definition after its own prototype, and a projected end past the body: the prototype
   category needs every definition of the name projected, and the literal-brace categories need the projection to end
   at the definition's own `}`. Negative tests for both.
8. The oracle's tag excusals did not prove their cases: the conditional-mention excusal is gone (only a mention clang
   marks invalid remains); a guessed tag a header declares is excused only when no earlier robust declaration of it is
   in a scope around it (the dumper now gives each symbol's scope and the scopes around it); the hidden-`extern` limit
   needs no `extern` written and a macro-cased word the file neither typedefs nor defines; an attribute suffix must
   end on a token boundary. `selftest` now requires p4b 3's and p4b 4's wrong results to fail.
9. The grids excused the next item for punctuation inside an item: only a `;` or a bracket at the item's own level
   excuses it.
10. Bundle entries were labelled by the bundle's file name alone: by its path under `expected/`, labels checked
   unique, and the texts passed in order.
11. The corpus test counted parser errors only: lexer and directive errors count too (still none outside the known
   defects).
12. Token categories overlapped: each token is in one (recovered, else opaque, else uncertain, else parsed); bytes are
   UTF-8 bytes.
13. The manifest named no inputs: each corpus writes an inventory (every input with its SHA-256 and counts, every file
   left out with its reason) whose digest the log prints; the recorded inventories are in the archive's
   `phase4-tools/corpus-inventory/`. The Microkit install tree and `results/` have no revision; the inventory's hashes
   pin them.

Recorded run after the fixes (clones of one core, own temp folders; `p4/runs9`): CParserUnitTest 48/48,
CParserRecoveryTest 6/6 (fuzz 1,200, inside 300, outside 60, grids 362, no failure), CReporterParityTest 4/4
(2,175 methods and 1,128 fields equal), CParserSpikeTest 6/6, CParserCorpusTest 8/8, MicrokitTests with the robust C
reader 39/39 (4 ignored; reports as in step 9). The corpus symbols are those of the run before the fixes, file for
file. Manifest (disjoint categories): resources 4,592 files, 1,195,944 tokens, 98.54% parsed, 0.98% uncertain, 0.47%
opaque, inventory sha256 `3d1d2baa…`; bundles 3,479 entries, 833,831 tokens, 98.08% parsed, 1.05% uncertain, 0.88%
opaque, `ffb12981…`; `results/` 16,597 files, 4,487,366 tokens, 98.19% parsed, `1dfa9a6c…`; sDDF/Microkit 6,903 files,
14,893,697 tokens, 98.16% parsed, 0.96% uncertain, 0.88% opaque, 118 recovered, `e130d789…`. Oracle with the stricter
excusals: every category as before, all with their evidence (archive `phase4-tools/oracle/recorded-run.*`). The
benchmark ran under load 27 (resources 5.8 s, old scanner's files 3.7 s against 1.3 s, a 10,043-line file 107 ms,
lookups 0.1–0.6 µs); the step 11 numbers above are from a quieter machine. No tracked file was changed by the runs.

## Codex verification of the p4c fixes (p4d) and closing

A narrow pass (`codex-p4d-*` in the review archive) over the 13 p4c fixes: 6, 10, 11, and 12 fixed in general; 10
findings (8 P2, 2 P3) on the others, two of them regressions of the fixes. All fixed (2026-12-20):

1. A top-level `?:` or `,` makes a condition one opaque conjunct, and such a target is implied only as a whole
   (`A ? B : C && D` implies no `D`).
2. A directive replaced, on every path through it, by a later one is dropped from a role (`#undef` and a new
   definition inside a branch).
3. After `*`, a called function-like attribute macro is read as one though the file declares the name.
4. An object-like macro the file defines as nothing or an attribute, between a declarator's name and its suffix, is
   skipped there (`int f E(int x);` declares `f` with `x`); the trailing-macro rule takes arguments only for a
   function-like macro.
5. Linear macro lookups: `#if 0` directives are left out when the table is built; a declared name not followed by
   `(` needs no lookup; a lookup looks at most 256 directives back (an undecided longer history gives no role) and its
   result is kept per name for the same last directive and branch. The table itself is now built in linear time (a
   counting sort over interned names: Slang's `HashMap` copies its bucket array on each insertion, which made the
   earlier table quadratic in the number of `#define`s), and the prototype-scope tags are indexed by scope id.
6. The oracle excuses no attribute suffix across a line splice.
7. The oracle's header-tag rule is disqualified only by an earlier unconditional declaration (a guessed tag after one
   on some paths only is right on the others).
8. The grids excuse the next item only for a `;` at the item's own level or a closer (a lost opener leaves a stray
   closer, which recovery skips).
9. The parity test applies its scanner categories only to a projected position whose lines and columns are those of
   its offsets in the file.
10. The corpus test always writes its inventories (by default to the git-ignored `results/ccorpus-inventory`).

Runs (clones of one core, own temp folders; `p4/runs10`): CParserUnitTest 49/49, CParserRecoveryTest 6/6,
CReporterParityTest 4/4, CParserSpikeTest 6/6, CParserCorpusTest 8/8 (the four inventories' digests as in the p4c
run), MicrokitTests with the robust C reader 39/39 (reports as in step 9). The corpus symbols and the oracle's counts
are those of the p4c run; serial parse time over the 11,484 files is unchanged. No tracked file was changed by the
runs.

**Phase 4 is closed** (2026-12-20): every step, three Codex reviews (p4a, p4b, p4c) and the verification pass (p4d)
with all their findings fixed, the documented conditional and macro limitations, and the recorded run of step 11 as
amended by the p4c and p4d sections. The default C reader stays the old scanner until Phase 9's switch-over.
