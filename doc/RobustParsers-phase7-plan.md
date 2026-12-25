# Robust parsers, Phase 7: Python and C++ (plan)

Status (2026-12-25): DP1–DP4 decided by the owner (each the recommended option); steps 0–2 and Python's share of steps
5–7 done (uncommitted); the review of Python (p7a) done and its 16 findings fixed; C++ (steps 3–4) next. Requirements: `RobustParsers-requirements.md`
§7.3 (Python), §7.2 (C++ for ROS 2), §4 (shared architecture: structural tier, recovery, certainty, never halt, linear
time, limits, comment metadata), §6.1 (the C lexer C++ builds on), §10 (criteria), §11 (Phase 7: criteria 1–3, 6, 7,
and 9 for each). Inventory: `RobustParsers-phase0-languages-inventory.md`, sections *C++* and *Python*, with their
corrections. Earlier phases: `RobustParsers-phase4-plan.md` (C), `RobustParsers-phase6-plan.md` (the structural tier
for data formats).

## Starting point

- **No consumer.** Nothing in codegen reads Python or C++ today, and no reporter needs them. As JSON, TOML, and the
  ROS 2 interface files in Phase 6, the two parsers are delivered as indexes with tests (§8 step 7): no projection, no
  selector, no switch-over. Criterion 5 does not apply.
- **What codegen writes** (Phase 0 inventory):
  - **Python:** ROS 2 nodes (`GeneratorPy.scala`: `*_base_src.py`, `*_runner.py`, user-owned `user_code/*_src.py`,
    `enum_converter.py` with `match`, `setup.py`, package `__init__.py`, the three linter tests), the launch files of
    C++ and Python projects (`*.launch.py`, `Generator.scala`), and the Microkit MCS system description provider's
    `meta.py` variants and `sdfgen_helper.py`. Three edit policies: user-owned, inverted markers (setup.py, launch
    files), user-owned with codegen regions (meta.py).
  - **C++:** ROS 2 nodes only (`Generator.scala`): base and user headers and sources, runners, `enum_converter`,
    `example_types.hpp`. Classes with a base clause and access sections, data members, pure virtual functions,
    out-of-class member definitions and constructors with mem-initializers, `static inline` overload sets, in-class
    `using` aliases and `#define`s, `>>` and pointer-to-member types inside template arguments; no namespaces,
    templates, enums, or raw strings.
- **Markers** (§0.3 of the inventory): Microkit's `# BEGIN <id>` / `# END <id>` (the id ending in `MARKER`) in
  `meta.py`; ROS 2's positional form (identical begin and end lines, `# <id>` or `// <id>`, paired by order) in
  `setup.py`, the launch files (one form inside an open `Node(` call), and the user headers (inside a class body).
  `CommentMeta` (Phase 6) already reads both forms.
- **Corpus** (test resources and `results/`, today): 801 and 2,135 `.py`; 800 and 2,363 `.cpp`; 773 and 2,527 `.hpp`.
  The `results/` files include ROS 2 build trees with the RapidCheck sources CMake fetches (`_deps/`, C++), which the
  C corpus now leaves out (Phase 9, C).
- **Pins:** Python 3.12 (Jazzy; generated code needs only 3.10, user code on Jazzy may use PEP 701 f-strings); C++17
  with Jazzy's GCC 13 as the reference, newer tokens only where Phase 0 lists them (`<=>`). Python 3.12.15 and clang
  (Homebrew LLVM) are installed here.

## Decisions for the owner

- **DP1. Order and structure.** (a) Python first (its own lexer and statement parser, `parsers/python`), then C++ on
  the C lexer of §6.1 with a C++ dialect (C++17 tokens: `::`, raw strings, digit separators, user-defined literals,
  `[[attributes]]`, `<=>`; directives and conditional tagging as for C) and its own structural parser and index
  (`parsers/cpp`), each closed with its own review. (b) C++ first. **Recommendation: (a)**: Python is independent and
  smaller; C++ reuses the C lexer, which this keeps stable until then. **Decided (owner, 2026-12-25): (a).**
- **DP2. Oracles for criterion 2.** As DC2 and DA3 (b): an independent reader of the same files.
  - **Python:** CPython 3.12's own parser (`ast.parse` with `feature_version=(3, 12)`, positions and end positions;
    `tokenize` for the token stream): every class, function, method, import, module- and class-level assignment,
    `self.x` attribute, decorator, docstring, and `global` compared by kind, name, owner chain, and span; a file the
    AST rejects must be rejected too. This is an exact oracle: the pin's own grammar.
  - **C++:** clang (`-std=c++17 -fsyntax-only`, the Phase 4 libclang visitor extended to C++ cursors: namespaces,
    classes, access, fields, methods, out-of-class definitions, functions, parameters), compared by kind, qualified
    name, and span. The generated nodes include rclcpp and message headers that are not installed here, so clang
    rejects most of them: such files are compared for recall only, as in Phase 4, unless (b).
  - **(b) for C++ in addition:** minimal stub headers for rclcpp and the generated message packages (declarations only,
    written for the oracle and kept in the review archive), so that clang accepts the generated nodes and compares them
    in full.

  **Recommendation: (a) with (b)**: the generated C++ is the corpus that matters, and recall-only would leave it barely
  compared; the stubs are small (the inventory lists what the nodes use) and checked by clang itself. **Decided
  (owner, 2026-12-25): (a) with (b).**
- **DP3. External corpora.** Beyond the generated files (§10 lists only codegen's output and the INSPECTA models for
  §7): (a) for Python, CPython 3.12's standard library (`Lib/`, about 2,000 files of every construct, the oracle
  comparing all of it); for C++, the RapidCheck sources the ROS 2 builds fetch (MIT) and libc++'s headers from
  Homebrew LLVM (templates, namespaces, attributes, everything codegen never emits), compared by clang where it accepts
  them and otherwise for no crash and recall. (b) Only the generated files and the INSPECTA models.
  **Recommendation: (a)**: user code is open-ended (§7's rule to keep the listed constructs that codegen never emits),
  and these corpora are where those constructs actually occur. **Decided (owner, 2026-12-25): (a).**
- **DP4. Scope of the optional constructs.** The inventory marks as never emitted: for Python, `async def`, the `/`
  and bare `*` parameter markers, `**kwargs`, class keyword arguments, relative imports, return annotations, PEP 701
  f-strings; for C++, namespaces, `using` declarations, `extern "C"`, structs, unions, enums, templates, in-class
  definitions, destructors, operators, static and const members, raw strings, `[[attributes]]`. (a) Everything §7.2
  and §7.3 list, as DF4 (a), since user code and the marker regions are open-ended. (b) Only what codegen emits.
  **Recommendation: (a)**. **Decided (owner, 2026-12-25): (a).**

## Steps

0. **Inventory refresh:** recount both corpora with `results/` (classifying generated, user, vendored, and the
   RapidCheck build trees), list the new generated forms since Phase 0 (the ROS 2 C GUMBOX adapters, harnesses, and
   property tests of milestone 3), pin the versions.
1. **Python lexer** (`parsers/python`): INDENT/DEDENT from indentation (tabs to the next multiple of eight, as
   CPython), implicit line joining inside brackets, backslash continuation, every string prefix and triple quotes,
   f-strings with nested expressions, format specs, and PEP 701 nested same-quote strings, implicit concatenation,
   numeric literals with `_`, comments, the shebang, soft keywords (`match`, `case`, `type`, `_`) as identifiers;
   inconsistent indentation and tab/space mixing as diagnostics with recovery. Round trip (criterion 6).
2. **Python structure and index:** statements (simple and compound, nesting by indentation, `match`/`case`, `with`,
   `try`/`except*`, decorators); expressions opaque, as balanced token spans; the index of §7.3 (imports, classes with
   base and keyword text, functions and methods with parameters, annotations, defaults, and return annotation, `async`,
   docstrings, `global`, module- and class-level assignments and annotated assignments, `self.<name>` attributes
   with their method); markers through `CommentMeta` (both hash forms, indented and inside brackets); the lookups
   (`classes`, `class`, `methods`, `method`, `function`, `attributes`, `imports`, `symbolAt`, `allSymbols`).
3. **C++ lexer:** the C lexer's C++ dialect (DP1), with raw strings on the physical text (§7.2) and `>>` splitting
   for template closers.
4. **C++ structure and index:** namespaces, `using`, `extern "C"`, classes, structs, unions, enums with base text,
   access sections, data members, member functions (declarations and in-class definitions, constructors, destructors,
   operators, specifiers, `= 0`), out-of-class definitions with mem-initializers, free functions, parameters, template
   headers as text; `#define` and other directives as trivia at any depth; bodies, initializers, default and template
   arguments opaque with the heuristic angle matcher, guesses recorded; positional markers; the lookups of §7.2
   (`namespace`, `class`, `members`, `methods`, `function`, `definition`, `symbolAt`, `allSymbols`).
5. **Position spot checks (criterion 7)** for both, one fixture per indexed kind and per inventory hazard. Codex review
   of steps 0–5.
6. **Recovery and limits (criteria 1, 3, 6, 9):** seeded fuzz, damage inside and outside the envelope, token grids,
   round trip with Unicode, NUL, and CRLF, nesting limits, scaling.
7. **Corpus and oracles (criterion 2; DP2, DP3):** every file of each corpus with zero errors (known defects listed),
   the regions counted; the oracle comparisons and their self-tests, kept in the review archive.
8. **Documentation of the limitations, the recorded run, and closing**, as in Phases 4–6; Codex review of steps 6–8.

Exit criterion (§11): criteria 1–3, 6, 7, and 9 for Python and for C++.

## Progress

### Step 0: inventory refresh (2026-12-25)

- **Corpora** (test resources without `target/`, `.git/`, build trees; `results/` with them, since the ROS 2 suites
  build there):

  | Language | Source | Files | Size |
  |---|---|---|---|
  | Python | `expected/ros2` (generated) | 748 | 2.0 MB |
  | Python | INSPECTA-models (generated `meta.py`, `sdfgen_helper.py`, hand-written tools) | 205 | 3.2 MB |
  | Python | `ros2-migration`, other resources | 9 | 27 KB |
  | Python | `ros2-tools` (test harness, not generated) | 5 | 108 KB |
  | Python | `results/` (generated; 1,823 under `src/`, the rest copies in `build/` and `install/`) | 1,969 | 5.7 MB |
  | C++ | `expected/ros2` (generated) | 1,446 | 6.7 MB |
  | C++ | `ros2-migration` (pre-milestone-2 trees), CMake compiler-id files | 90 | 0.3 MB |
  | C++ | `ros2-tools` (the `cpp-tests` fixtures: user code and RapidCheck tests) | 33 | 0.1 MB |
  | C++ | `results/` (generated; 4,139 under `src/`, the rest build and install copies) | 4,721 | 20.8 MB |
  | C++ | `results/…/_deps/` (RapidCheck, vendored) | 169 | 0.6 MB |

- **Generated C++ has grown since Phase 0.** The ROS 2 milestones 2 and 3 added `*_ctor.cpp` (150), `*_api.hpp` (150),
  `*_support.hpp`, `*_string.hpp`, the C GUMBOX harnesses, adapters, property tests, profiles, configurations, and the
  RapidCheck compatibility layer. Constructs Phase 0 found nowhere are now emitted (counts over `expected/ros2`):
  namespaces 236 (in the GUMBOX, harness, profile, and RapidCheck files), template headers 303, `struct` 289, `enum class`
  114, `using` aliases 234 and `using` declarations 36, `static_assert` 23, `constexpr` 86, `override` 149, operators
  318, destructors 319, `friend` 450, `= delete`/`= default` 636, `#pragma once` 534, `typename` 80, `decltype` 19, and
  872 lambdas. Still none: `extern "C"`, `noexcept`, `[[attributes]]`, raw strings. So DP4 (a) is needed for the
  generated code itself, not only for user code.
- **Python is as Phase 0 found it,** with return annotations (61 lines in 3 INSPECTA files) and the walrus operator
  (one file) now present; still no `async`, relative imports, `/` parameters, class keyword arguments, `nonlocal`,
  `except*`, `type` statements, triple-quoted f-strings, or tabs.
- **Pins:** Python 3.12 (3.12.15 installed, the oracle's grammar); C++17 with `<=>` as the one newer token.

### Step 1: the Python lexer (2026-12-25, uncommitted)

`parsers/python/PythonLexer.scala`: the tokens of §7.3 (names, numbers, strings with their prefixes, f-strings as one
token with their replacement fields scanned, operators, `Newline`, `Indent`, `Dedent`, `Eof`) and the trivia (white
space, `#` comments, the shebang, splices, a byte-order mark, unknown characters), lossless; `PythonMeta.scan` passes the
`#` comments to the shared marker scanner. Never halts; linear; f-string nesting bounded by `maxNesting`.

**Checked against CPython 3.12's own tokenizer** (an early run of DP2's oracle, ahead of step 7): every `.py` of the
test resources and `results/` and the 3.12 standard library (4,740 files), the lexer's tokens against `tokenize`'s
(f-strings merged into one token), by kind and span, `Indent`, `Dedent`, and `Newline` included: all 4,736 UTF-8 files
equal; one rejected by both (a Python 2 grammar test, which CPython's parser rejects too); three files not UTF-8. Every
file round-trips. The run found and fixed four things: `!=` taken as a three-character operator, and three f-string
rules of 3.12 (PEP 701): a quote in a replacement field always starts a nested string, the enclosing one's quote
included; a field may span lines and hold a `#` comment in any f-string; and a backslash never takes a brace
(`rf"\{{"`). Tools: review archive `phase7-tools/tok/` (`PYTOK.scala` dumps the tokens, `cmp.py` compares).

A limitation of the 3.12 rules: in a single-quoted f-string a replacement field may span lines, so a field left open
by damage runs on to the next `}` or the end of the input (reported), as CPython's own tokenizer does.

### Step 2: Python structure and index (2026-12-25, uncommitted)

`parsers/python/PythonSyntax.scala` and `PyIndex.scala`:
- **Statements:** every simple statement (split at top-level `;`) and compound statement, nested by the lexer's
  `Indent`/`Dedent`; `match`/`case` recognized when the logical line ends with a top-level `:` (an expression statement
  never does), `type X = …` when `type` is followed by a name and `=` or `[`; a `lambda`'s parameters and `:` are
  skipped when splitting at top-level commas, `=`, and `:`. Each statement is a `PyStmt` (kind, span, header span,
  parent, the symbol it defines). Expressions are `Opaque` regions.
- **The index** (`PySymbol`): imports (one symbol per bound name, with the module and what it names), classes (bases
  and keyword arguments as written, decorators, docstring), functions and methods (`async`, decorators, return
  annotation, docstring), parameters (`/`, `*`, `*args`, `**kwargs` kinds, annotation, default), module- and
  class-level assignments and annotated assignments (one per bound name, tuples and starred targets included),
  instance attributes (`self.<name>` assigned in a method's own body, its nested compound statements included, not in
  nested functions), `global`, `nonlocal`, type aliases; the module docstring. Lookups: `classes`, `classNamed`,
  `methods`, `method`, `function` (dotted path), `parameters`, `attributes`, `classVariables`, `imports`, `symbolAt`,
  `allSymbols`.
- **Recovery** as the parser's Scaladoc states the envelope: a damaged compound header is an `Error` statement and
  symbol, its block still read and its declarations uncertain; an unexpected indent reads the block uncertain; a header
  without a block is reported; an unclosed bracket (outside the envelope) leaves the rest of the file opaque.
- **Tests:** `PythonParserUnitTest`, 8 of 8 (tokens, strings, f-strings, soft keywords, a generated node's shapes,
  both marker forms, recovery, tabs).

**Checked against CPython 3.12's `ast`** (DP2's oracle, ahead of step 7; `phase7-tools/tok/PYIDX.scala` and
`astcmp.py`): on the 4,785 files `ast` accepts (the corpus and the 3.12 standard library), every class, function,
method, parameter, import, module- and class-level assignment, `self` attribute, `global`, `nonlocal`, and type alias
compared by kind, owner path, name, name offset, span (begin and end where `ast` has them), parameter kind, `async`,
decorator, base, and keyword counts, docstring, and module and target: 270,489 symbols, every file equal (names
compared after NFKC normalization, as CPython normalizes identifiers). Of the 8 files `ast` rejects, 1 is rejected by
the index too; 4 are Python 2 `print x` statements and 2 have bad encoding declarations, which the structural tier
does not check (expressions are opaque; encodings are an I/O diagnostic, §4), and 1 uses `€` in a name.

**Limitation found:** the lexer takes any non-ASCII character as a name character; CPython requires Unicode's
identifier classes (XID_Start, XID_Continue), which Slang has no tables for.

### Python's share of steps 5–7 (2026-12-25, uncommitted)

DP1 (a) closes each language with its own review, so Python's positions, recovery, and corpus came before C++.

- **Positions (criterion 7):** the unit fixtures check spans by their text, and the `ast` oracle (step 2) checks every
  name offset and every class, function, import, assignment, and attribute span of the corpus and the standard library.
- **Recovery and limits (`PythonParserRecoveryTest`, 6 of 6):** a seeded fuzz of 1,200 mutations of 60 corpus files
  (truncations, deletions, and insertions of brackets, quotes, triple quotes, f-string openers, comments,
  continuations, tabs, line breaks, `def`, `class`, `@`, `lambda`, soft keywords, NUL, a BOM, form feeds), no crash and
  every one lossless; inside the envelope (60 files): a function's header `:` deleted is reported, the function kept as
  an error at its header with its body's declarations uncertain, everything outside it as before, and a `$` in a
  header is reported with every declaration as before; outside the envelope (60 files): an unclosed `(` or an
  unterminated `"""` before a function is reported, the declarations before it intact, none indexed after it; round
  trip with Unicode, NUL, a BOM, CRLF and CR, tabs, form feeds; the nesting limit for blocks, targets, and f-strings
  reported, no stack overflow; scaling linear (×8 input: the largest sample file ×7.6, 16,000 lambdas ×10.0, a
  40,000-term line ×9.8, 24,000 calls ×7.2).
- **Corpus (`PythonParserCorpusTest`, 5 of 5; criterion 2):**

  | Corpus | Files | Tokens | Opaque | Error files |
  |---|---|---|---|---|
  | Test resources | 801 | 255,515 | 69.6% (expressions, decorators, annotations, defaults, class arguments) | 0 |
  | `results/` (with the ROS 2 build and install trees) | 2,262 | 833,180 | 70.6% | 0 |
  | Expected-result bundles | 79 | 146,972 | 82.6% | 0 |
  | CPython 3.12 standard library (DP3) | 1,804 | 4,524,714 | 75.6% | 1, the known defect (a Python 2 grammar test CPython rejects) |

- **Speed (criterion 9):** the 801 resource files in 479 ms (one thread, no I/O, median of five after warm-up); the
  largest, 1,095 lines, in 13 ms; a generated 10,960-line file (copies of the largest `*_base_src.py`) in 87 ms, against
  the one-second target; `symbolAt` 89 ns and `function(path)` 1.2 µs per call.
- Logs: review archive `phase7-python/`.

## Review of Python (p7a, a Claude subagent: Codex ran out of credits)

Codex ran out of credits during the review (`codex-p7a-run.log` in the archive); a Claude subagent reviewed on the same
brief (`codex-p7a-review.md`): 2 P1, 6 P2, 8 P3. All 16 are fixed (2026-12-25, uncommitted):

1. **P1, nesting:** the unexpected-indent and the damaged-header blocks recursed without the limit (a file of lines each
   indented one step deeper overflowed the stack). Both now count the depth and skip a block past the limit as one
   recovered region; the recovery test drives both paths 400 levels deep.
2. **P1, `symbolAt`:** several symbols of one statement (`import os, sys`, `a = b = 0`) share a span, and the innermost
   lookup returned the last silently. `symbolsAt` now returns the declaration whose name holds the offset, else every
   declaration of the innermost span; `symbolAt` returns one only when there is exactly one.
3. **P2, f-strings:** `:=` at a field's own depth starts the format spec in 3.12 (a walrus needs parentheses there);
   it was read as a walrus, so `f"{n:=#06x}"` took its `#` for a comment and swallowed the next line.
4. **P2, `case`:** a `case` clause with its body on its line (`case 1: y = 1`) was read as an annotated assignment; in
   a `match` block a line starting with `case` and holding a top-level `:` is now a clause.
5. **P2, damage the lexer cannot bound:** the lexer now passes it on (`PyTokens.damage`: an unclosed bracket and an
   unterminated triple-quoted string to the end of the input, an indentation error from the last token before its
   line to the next logical line at column 0, a mismatched closer from the openers it leaves unclosed), and every
   declaration it overlaps is uncertain.
6. **P2, a damaged `def`'s block** was read in the enclosing class's context (its locals became class variables, its
   nested functions methods). It is now read as what the header was: a function's or class's body, owned by the error
   symbol (named by the function's or class's name), its locals not indexed.
7. **P2, mismatched closers** were not reported (`{"a": (1, 2}` swallowed the next `def`). Brackets are now matched by
   kind: a closer of another kind is reported and closes the opener it matches further out (within the search limit),
   or is ignored.
8. **P2, the oracle compared less than the plan said.** `astcmp.py` now also compares the name offsets of imports and
   globals, parameter spans (through the default), the annotation, default, return, base, and keyword texts (as
   written), decorator and docstring spans, `uncertain` (must be exact on valid input), and every statement (kind and
   start; simple statements also their end).
9. **P3:** an escape or a line break in a single-quoted f-string's format spec is accepted, as by CPython.
10. **P3:** the indentation of a line that starts with a `\` continuation is its first physical line's.
11. **P3:** a starred `self` target (`*self.b`) is an attribute.
12. **P3:** a parenthesized docstring, and one before a `;`, are docstrings.
13. **P3:** what CPython's tokenizer rejects is reported: an invalid prefix (`ur''` is now a name and a string, as in
    `tokenize`), a digit the base lacks (`0b12`, `0o8`), a base prefix without digits, leading zeros (`012`), a `}`
    alone in an f-string, and more than 100 indentation levels or 200 nested brackets.
14. **P3:** an assignment target nested past the limit is reported and recovered, and the nesting test asserts it.
15. **P3:** the oracle splits lines as CPython does (`\r\n`, `\n`, `\r`, not form feeds).
16. **P3:** a target that binds no name (`a[i] =`, `obj.attr =`) is an opaque region.

**Results:** `PythonParserUnitTest` 12 of 12 (four new tests for the fixes), `PythonParserRecoveryTest` 6 of 6 (the
envelope checks now also require the enclosing declarations unchanged, no declaration of a damaged block owned by the
enclosing one, and what unbounded damage overlaps uncertain), `PythonParserCorpusTest` 5 of 5 (no new error file). The
oracles on the corpus and the 3.12 standard library: against `tokenize`, all 4,736 UTF-8 files equal; against `ast`,
all 4,729 files it accepts equal over 267,717 symbols and 616,071 statements (a parenthesized default compared with its
parentheses, which `ast` positions leave out). Logs: `phase7-python/p7a/`; tools: `phase7-tools/tok/`.

