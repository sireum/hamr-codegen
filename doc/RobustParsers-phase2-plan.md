# Robust Parsers — Phase 2 Plan (Verus)

Implementer: Claude. Reviewer: Codex, or a fresh Claude when the owner asks for one. Authority for
the grammar: `RobustParsers-phase0-verus-inventory.md` (verus_syn and `builtin_macros` at `d17fbd0`);
requirements §5.3–§5.5.

## Exit criterion (§11)

Criteria 2 (a recorded run over the Verus corpus), 4, and 8 for Rust. Concretely:

- `vstd` and `examples` at the pin (288 files): 0 lexer or parser errors, or each remaining one
  explained as invalid input.
- Every production in inventory §4.A–§4.J that §5.3 requires has a fixture, positive and, where the
  inventory gives an ordering or context rule, negative.
- The macro form and the attribute form of the same contract give the same index, apart from the
  recorded form (§5.3 (b)): shown by a list of paired fixtures, one per clause kind and owner, compared
  with positions taken relative to their entries, and with `symbolAt` and the other lookups.
- Items, clause entries, binders, and scopes agree with an oracle that does not share our code (below).
- No silence: every token range in a contract or proof construct that is not parsed has a diagnostic
  or a region of a recorded kind. Zero errors on valid files says nothing about this, so it is its own
  test.
- Criterion 4 on contracts: the one-token edits of the contract grid (`RustParserUnitTest`), extended to
  each new clause and owner, lose no GUMBO id silently. Of damaged inputs that Verus's parser rejects and
  ours accepts without a diagnostic (1,221 of 23,540 at the start, mostly in clauses that are only
  scanned), every one left at the end is explained, by kind.
- Every production of inventory §4.A–§4.J is mapped to what checks it independently: the oracle, one of
  Verus's macro parsers, or a fixture whose expected result is taken from the cited source line.
- The final run with the Verus corpus and the oracle dumps is recorded here: those tests are skipped when
  the files are not given, so a passing suite alone does not show that they ran.

## Starting point

Verus at the pin: 70 of 288 files report errors. All come from syntax this phase adds:

| Found at | Files' first errors | Missing |
|---|---|---|
| `by`, `forall` | most | `assert(e) by …`, `assert forall … implies … by` |
| `~` | some | `=~~=`, `!~~=` |
| `atomically`, `,` | few | call-site `atomically`, atomic signatures |
| `global` | 1 | `global size_of` / `global layout` |

The error count understates the work: clauses with their own grammar, loop and closure specs,
triggers, and the proof macros are skipped today without an error, so they are missing from the
index. Step 2 therefore makes every skipped range an explicit opaque region first, so that progress
is visible.

## Design changes first

The review of 2026-12-15 (`claude-review-phase1-checkpoint.md`) found that the steps below would have
fought the Phase 1 structure. Step 1 therefore changes it, with no change in what is recognized:

- **One parser per function.** Today `itemHead` parses the signature's clauses without a scope and
  `fnItem` parses the function again, so what the clauses contain (closures, quantifiers, their
  bindings) is dropped. Instead the function scope opens in `fnHead`, the parameters are bound, and the
  clauses and body are parsed in it, once.
- **Clauses are kept.** `ClauseHead` (token ranges) becomes a clause record: owner node, context,
  keyword, entries with their trees, and the parts of the clauses with their own grammar. `BodyResult`
  returns the records of loops, closures, and assertions, which `specsEnd` drops today, and
  `clausesOf` labels all of them in one place.
- **The clause context is a parameter** (signature, closure, `while`, `for`, `loop`, assertion, constant,
  attribute, call) instead of the two booleans `macroForm` and `itemContext`. It decides the allowed
  clauses, their order, the terminators, and whether a block after a comma is the body.
- **Scopes of clauses.** A `Scope` is one span, but a `for` pattern is visible in `invariant` and not in
  `ensures`, a return name only in `ensures`, and the clauses of an attribute lie outside the function's
  span. Each clause entry gets its own scope, whose parent is the scope it can see and which holds the
  names only it sees (kind `Clause`). `symbolAt` uses the scope of the clause that contains the offset.
- **A declaration is one thing, visible in several places.** It has one binding, in one scope, and each
  clause entry that sees it has that scope among its parents. The parent need not be the scope around the
  entry in the text: the `ensures` of a `for` hang from the scope outside the loop, and a return name gets
  a scope of its own between the function and its `ensures`.
- **Attribute clauses use the same parser and context** as macro clauses; `attrClausesAt`, which starts a
  parser of its own, goes away.
- **Binding kinds** for quantifiers, returns, `with`, the iterator name, `matches`, and atomic specs.
  `forall|x|` is a `ClosureParam` today.

## Progress

- **Step 1 done (2026-12-15).** `RustBodyParser.itemAt` parses an item once, in one function scope:
  parameters, the clauses of its attributes, those of its signature, and its body. `ClauseHead` carries the
  context, the owner, and for each entry its scope and tree; the index has them as `clauses` (the item's) and
  `innerClauses` (of loops and closures). The independent resolver now computes clause scopes, quantifier
  variables, and contract bindings from `verus_syn` too. On the 6,958 corpus files every scope and binding
  in contracts agrees, except `matches` bindings (step 6). In Verus's own files the other differences are
  entries that begin with an attribute, where `verus_syn` starts the entry after it (step 3).
- **Step 2 done (2026-12-15).** Own-grammar clauses, attributes on expressions, and Verus macros are `Opaque`
  regions with a kind. `RustParserSpikeTest` prints their numbers for the Verus corpus, and requires that each
  clause entry is parsed or recorded and that the number of files with errors does not grow. (The review found
  skipped parts without a region, and that the test could not fail; see below.)
- **Step 3 done (2026-12-15).** `assert` in all its forms, `assert forall`, `assume`, `reveal`, `hide`, `final`,
  `is`, `has`, `matches` with what continues it, `=~~=` and `!~~=`, bullet lists, triggers, and call-site
  `atomically`, with their scopes and bindings (the binders of step 6 for these constructs are done too). In the
  Verus corpus, files with errors went from 70 to 1, which has a `global` (step 7); what is
  recognized but not parsed yet is printed by kind. Of Verus's 5,169 test snippets, 54 are left of 441, 48 of
  them `global`. On the files both parsers accept, the trees, over 4.2 million nodes, agree with `verus_syn`
  apart from nightly patterns and the start of nodes with attributes, and every `matches` and quantifier variable
  has the scope it computes. The comparison does not cover `atomically` yet.
  One older test of ours had bullets in parentheses, which Verus rejects; it was corrected.
- **Step 4 done (2026-12-16).** Function-value types and closures with Verus's restrictions, and return names, for
  functions, closures, and the attribute form, in a scope that only `ensures` sees (from step 6; `returnNames` in
  the index, and not among `locals`). Two rules depend on whether code is ghost, which this parser does not track,
  and are left to Verus: a ghost closure has no contract, and a `proof_fn` closure is only allowed in proof code.
- **Step 5 done (2026-12-16).** Every clause of inventory §4.B–§4.E is parsed: `via` and `when` parts, provers,
  `opens_invariants`, `with`, and atomic specs, for functions, constants, `assume_specification`, loops, closures,
  assertions, and call-site `atomically`. `clauseRank` has each owner's clauses in order; one that is missing
  there, repeated, or misplaced is diagnosed and still recorded. Entries keep their attributes, and `ensures` the
  triggers for all of it. (The resolver shared a mistake with the parser about atomic specs; see below.)
- **Review of steps 1–5 (2026-12-16)** by a fresh Claude subagent; report and tools are in the review archive
  (`claude-review-phase2-steps1-5.md`, `review5-tools/`). All its findings were reproduced and fixed:
  - *Scopes.* A `Scope` has the scopes it sees besides its parent (`sees`), instead of chains of parents that were
    rebuilt for `ensures`, which crashed on some input and took quadratic time. As `builtin_macros` expands an
    atomic spec, the clauses in its block see the parameters and permissions, its masks the parameters only, and
    none of them the update. The iterator name of a `for` is bound (from step 6). `visibleScopes` in the index
    answers what is visible where.
  - *Damage.* A missing operand, type, comma, or `;` no longer takes the next clause or statement along. Atomic
    specs, loops, and call-site `atomically` go on at the next clause keyword after damage, as functions did.
  - *GUMBO ids* belong to the innermost entry around them, also before or after triggers and inside parentheses;
    one that labels nothing is reported, in contracts inside bodies too.
  - *Recorded.* Contracts in attributes of statements and expressions, or inside `cfg_attr`, the contents of
    `broadcast group`, and the path of `assume_specification` are regions until steps 7 and 8.
  - *Form and owner.* `Clause.form` says attribute or macro, and `context` always what the clause belongs to.
  - *Names.* `by`, `with`, and the like are names where no clause can be, and forms Verus rejects are diagnosed.
  - *Tests.* Four tests had required what Verus rejects and were corrected. The deletion grid has items with the
    constructs of steps 3–5, and a new grid edits each token of a source with all of them: no id may disappear
    without an error or a warning.
- **How this is compared now.** The resolver (`orc3`) lists for each name in an expression the declarations
  visible there, which does not depend on how either side arranges its scopes. On 16,265 files with 1.06 million
  such names, both give the same declarations, except for `box` patterns and `verus!` inside `verus!`, which the
  resolver does not read; nor does it read the attribute form. An independent dump of clauses agrees on the
  55,925 clauses of the same files. Of 23,540 one-token edits of Verus code, 596 that Verus's parser rejects are
  accepted without a diagnostic (1,218 before step 5). The other way round, we report a clause keyword where an
  operand or type must be, which Verus's parser reads as a name.
- **Step 6 done (2026-12-16).** Most binders came with steps 3–5 and the review's fixes. The rest is the mode of a
  name that `Ghost(x)` or `Tracked(x)` declares, where Verus unwraps it: a whole parameter or input of `with`, and
  any part of an initialized `let` around a plain name; not in match arms, closures, or the attribute form's plain
  Rust. Such a name is never a constant. The resolver computes the same from `verus_syn`: all 458,000 bindings of
  its four lists agree in name, kind, mutability, and mode, 7,100 of them with a mode. Left for the steps that parse
  their containers: the iterator name `it =>`, outputs of `with` on calls and locals, and `proof_decl!` (step 8), and
  the binders of `atomic_with_ghost!` and the other macros (step 9).
- **Codex review p4 (2026-12-16)** of everything since p3 (`codex-p4-review.md`, on the state in
  `codex-p4-snapshot/`): 0 P1, 12 P2. Each was checked by running it. All are fixed except one half of finding 10:
  Verus rejects `#[trigger()]`, as we do; it does accept `#![trigger]`.
  - An installed Verus turned out to be built from the pin, so it can judge small programs itself, its macros
    included (`rv.sh`, `many.py` in `phase2-tools/p4-fixes/`; about 7 ms each). This settles what reading the
    macros could not: `with` in the macro form and `atomically` in an attribute are parsed and then ignored, so their
    names are visible nowhere; a return name in an attribute counts only with a return type or outputs of `with`; and
    the parameters shadow the permissions inside an atomic spec, but not in the function's `ensures`.
  - The unit test has over 130 programs with Verus's verdict. Of 13,946 one-token edits of a source with all constructs of
    contracts, we accept 106 that Verus rejects (175 at first); about 90 of them are in the path of `assume_specification`
    (step 7). We reject 121 that it accepts, nearly all because of a clause keyword used as a name or a prover that
    Verus checks later.
  - The grid of one-token edits now compares the owner, clause, and entry of every id. It found ids on two entries
    after damage, and one in valid code: a label of a function nested in a contract also went to the outer entry.
  - The resolver also says which declaration a name means, so shadowing is compared, not only what is visible.
  - Left to Verus, because it depends on whether code is ghost: a ghost closure with a contract, and `proof_fn`
    closures outside of proofs.
- **Attribute form against Verus (2026-12-16).** The same comparison on `#[verus_spec(…)]`: of 8,323 one-token edits,
  we accept 12 that Verus rejects, most of them outside of the contracts, and reject 78 that it accepts, for the
  reasons above.
- **Step 7 done (2026-12-16).** Items have their parts as fields: the mode, the publish slot, and `broadcast`
  apart from Rust's qualifiers; the return's pattern, type, and mode; the fields of tuple types and enum variants, with
  modes and types; the paths of `broadcast use` and `broadcast group`; the target path of `assume_specification`, which
  is also its name; and `global` declarations. `verus_impl!` and `verus_trait_impl!` are transparent.
  `RustItemParser.checkItem` has the rules for what an item may be: the order of its qualifiers, which of them fit, what
  a trait, an impl, an extern block, or a block holds, and when a body or value is missing or forbidden.
  - Of 264 small programs about items, 134 had a different verdict in Verus before this step; 11 have one now, and
    those need types or visibility (`open` without `pub`, the signature of the function an `assume_specification`
    names). The other 253 are in the unit test.
  - Item data agree with `verus_syn` on the 16,264 files that both accept: qualifiers, modes, returns, fields, variants,
    and paths.
  - Of the one-token edits of contracts above, we now accept 17 of 13,987 that Verus rejects; 7 of them are about
    `proof_fn` closures outside of proofs, which is left to it.
  - Verus's own library and examples have no errors. Of 62,578 real files, we report an error in 577 that syn accepts;
    the compiler or Verus rejects the code of some of them too, and all the others are in rustc's own sources and use
    nightly syntax (`try` blocks and `macro` items), which is out of scope. (Judging each file with the compiler found two
    wrong rules on the way: for `const trait`, and for functions whose body an attribute macro adds.)
  - No construct of Phase 2 is left in the corpus without being parsed, except the macros of steps 8 and 9.
- **Review of step 7 (2026-12-16)** and of the fixes before it, by a fresh Claude subagent that could run the parser and
  Verus (`claude-review-phase2-step7.md`, `review6-tools/`): 0 P1, 9 P2, 8 P3. All were reproduced, and fixed except as
  noted. (The Codex review p5 is still to come; its brief is ready.)
  - *Recovery.* A list of members or paths that lost its `}` ends at the next item also inside `verus!` and `mod`, where
    the opener matches a closer of something else. An attribute that lost its `]` does not take the next item. A
    misspelled word before a keyword (`pbu fn`) leaves the attributes, contract, visibility, and mode with the item, which
    is marked uncertain.
  - *Nothing dropped.* Items nested in the clauses of every kind of item, and in constants in types, are parsed.
    `#[verus_spec { … }]` and `#[verus_spec[ … ]]` are read. An id after the last comma of a loop's, closure's, or
    assertion's contract is reported.
  - *False errors.* Rules that the compiler or the macros check after expansion do not apply under a `cfg` or an attribute
    that can be a macro, also one of an enclosing item. An entry can start with `::`; `proof const` can have a contract;
    `verus!` in an impl or trait holds free items.
  - *The index* has generic parameters, the types of constants and aliases, shapes of structs, head spans, negative impls,
    and the inner attributes of files and containers; modes and paths are written the same whatever their spacing; and
    `gumboClauses` finds the ids of constants and `assume_specification`.
  - One-token edits of step 7's own constructs, judged by Verus: of 14,331, we accept 12 that it rejects (120 at first).
  - In the grid of step 5, an error excuses a lost id only when it is in the edited item, unless a bracket was edited.
  - Not changed: parameters without a name in traits (Rust 2015) are an error, because accepting them would hide a missing
    type; and nested constants are parsed once per level around them, which the nesting limit bounds.
- **Step 8 done (2026-12-17).** The attribute form is parsed wherever it can be, with the grammar of its owner.
  `RustStream.attrMacros` finds `verus_spec` and `verus_verify`, also inside `cfg_attr`.
  - *Loops* (syn `LoopSpec`): `invariant`, `invariant_except_break`, `ensures`, `decreases` in that order; the iterator
    name `it =>`, which a `for` loop's clauses and body see, but not what it iterates; a clause in two attributes of a
    loop, or in a later attribute of a `for`, is an error, as in Verus.
  - *Closures*: `requires` and `ensures` (a prover or an atomic spec is ignored, anything else rejected); a return
    type is needed (`-> T` or `r: T =>`); the return name must not be a parameter's; a parameter that is not a name
    needs a type.
  - *Calls, struct literals, and locals*: `with` (syn `WithSpecOnExpr`) is a clause of context `Call`, its arguments or
    erased fields its entries and `=> p` and `|= q` its parts. Arguments and results need a call, method call, or
    `call?`; fields a struct literal, and the two do not mix. On a `let` with a value, each `Ghost(x)` or `Tracked(x)` in
    the results declares `x` before the `let`; elsewhere names there are uses. Verus reads a statement attribute only
    if the statement starts with a path or has no `;` after it, which is diagnosed.
  - *Proof macros*: `proof!` holds a Verus block; a `let ghost` or `let tracked` of `proof_decl!` is declared in the
    block around it, a plain `let` is an error, and its other statements are blocks of their own. `proof_with!` gives
    its `with` to the next statement, a `let` with a value or an expression; it has an effect only in the code of
    `verus_spec` or `verus_verify` (on an impl, for its functions), closures with `verus_spec` included, and is
    recorded as such elsewhere.
  - *`verus_verify`*: its arguments, `external*` against the others, `open`/`closed`/`opaque` only with `dual_spec`,
    `rlimit` with a number, and that it comes before `verus_spec`. The legacy `#[verifier(name)]` takes one name in
    `verus!`. `verus_spec` on a field, variant, parameter, match arm, or another kind of item is an error. The spec
    function that `dual_spec` generates is left to step 10.
  - Constants with `verus_spec` read all of a function's clauses and use `ensures`, so `requires` or `with` there is no
    error (Verus ignores them); a block entry is followed by a comma in attributes as in functions.
  - *Checks of plain Rust* found by the edits below: suffixes of numbers (`int`, `nat`, and `real` only in Verus code),
    the condition of `cfg` and the attributes of `cfg_attr`, nothing after an attribute's arguments, `..=` with an
    end, keywords as names in patterns and struct literals. They gave no false error in the corpus.
  - Of 417 small programs about the attribute form, about 250 had a different verdict in Verus before this step and 14
    have one now: mode and type rules (a spec variable in exec code, `proof!` in proof mode), `cfg_attr` whose
    condition is false, and `open` without `pub`. About 200 of them are in the unit test, besides tests of scopes and
    of what the index has.
  - One-token edits of a source with all of step 8's constructs, judged by Verus: of 17,768, we accept 38 that it
    rejects (488 at first), mostly `bool` and mode errors, and reject 95 that it accepts, all for the clause-keyword
    rule. In the edits of the earlier steps the strict suffix rule rejects 20, 6, and 12 more that Verus accepts: a
    made-up suffix where Verus drops the number before rustc sees it.
  - The corpus: no new error in the 62,578 files, except 12 test snippets of Verus; it rejects 8 of them too, and the
    other 4 are tests that expect exactly our error, in plain Rust, which the corpus wraps in `verus!`. Name uses and
    clauses differ from `verus_syn`'s only by what its resolver does not read: the attribute form and proof macros.
    Speed is within 1% of step 7.
- **Speed (2026-12-17), before step 9.** Profiled with async-profiler (CPU and allocations) on 3,000 corpus files.
  - Most time and allocation was not in the grammar but in Slang's boxed `Z` and `C` in loops over characters: 57% of all
    allocations were boxed `Z`, 14% boxed `C`. Text of a span is now one native copy (`StringOps.Ext.nativeSubstring`)
    instead of a slice copied element by element, line starts are computed only when a position is needed, a comment's body,
    one native copy, is examined only when its first character (or its length, for the positional phrase) allows a marker, and GUMBO
    doc ids are found on offsets into the source instead of strings for each line. Parsing the 3,000 files takes 1,649 ms
    instead of 2,314 (29% less), lexing 354 instead of 717. The output is identical on all 62,578 corpus files. In the
    spike test, the 6,826 repository files take 4.2 s instead of 5.7, the largest 18 ms instead of 25, and the C lexer
    and scanner, which share the text and comment code, 4.8 s instead of 6.1 for 9,559 files.
  - `RustItemParser.parseFiles` parses files in parallel (`mParMapCores`), each with a reporter of its own, and gives what
    `parseFile` gives for each, in their order, on any number of cores: 3.8 times as fast on 8 cores and about 5 times on
    16 (12 performance and 4 efficiency cores). Allocation, mostly the boxing above, is what limits the scaling.
  - Found on the way: called from Slang code, the item parser reported to a copy of the caller's reporter (a mutable
    object stored in a field of a record is copied), so the caller saw none of its messages; it now copies them back.
  - Not done: Slang's `@par` is not in this checkout, so `mParMapCores` is used. Within one file, items are not parsed in
    parallel: the largest corpus file takes 25 ms, and the files of a project already keep the cores busy. A JVM-only
    `@ext` for the character loops would help most, but §2 requires plain, platform-neutral Slang. In the runtime,
    `conversions.String.toCis` boxes every character on the way into an array that already holds them; a direct
    construction there would help every Slang tool.
- **Codex review p5 (2026-12-17)** of everything since p4: the p4 fixes, step 7 and its review's fixes, step 8, and the
  speed work (`codex-p5-review.md`, on the state in `codex-p5-snapshot/`): 0 P1, 11 P2, 1 P3. All were reproduced or
  confirmed by reading, and all are fixed:
  - *Order and ownership.* An item's clauses are sorted into source order before labels are attached: a constant's
    attributes are read after its value, and a label then belonged to two entries. A struct's or enum's member list is
    parsed by the item's own body parser, so contracts, scopes, and bindings in field types and discriminants are kept
    (they were parsed and then dropped).
  - *Rewriting context.* Each range of a nested item carries whether `proof_with!` acts there, so a function in a
    closure with `verus_spec` has it; the payload of an attribute does not, as `ExecReplacer` never visits it.
  - *Certainty.* An item after a damaged prefix that holds a visibility or qualifier (`pub unsafe exex fn f`) is uncertain.
  - *Labels.* The whole payload of an attribute on a statement or expression, and of `proof_with!`, is scanned for labels
    that no entry has, also before the first keyword; the ranges are sorted before they are merged.
  - *Linear time.* `attrMacros` uses a stack, `prefix` a buffer, `loopSpecs` keeps each clause kind once, and a closure's
    return names are checked against its own bindings only. Four of Codex's input families are in the scaling test: a
    `cfg_attr` with many arguments and many attributed closures were quadratic (ratio 13 for 4N), now about 3 and 4.
  - *False errors.* Only `all`, `any`, and `not` hold conditions (`version("1.42")` and other predicates keep their own
    arguments), and keywords of later editions (`async`, `await`, `try`, `gen`) are names in patterns and fields, as the edition is not
    known. The attribute checker reports its nesting limit.
  - *Tests.* The phase 2 grid compares an id's item, owner, clause, and entry, not only its form, except for an edit at a
    name or in that entry; its source has the attribute form with ids. It found the unsorted ranges above. The parallel
    test compares scopes, bindings, clauses, and regions too.
- **Step 9 done (2026-12-17).** The macros of §4.J that hold Verus code are parsed in Verus code and in the code of
  `verus_spec`, each with the shape its `macro_rules!` in vstd (or its parser in `builtin_macros`) gives it; elsewhere a macro
  of that name is another crate's and is left alone. Names a macro declares for its block are `BindingKind.Macro`, in a scope
  over that block.
  - `calc!`: a relation, then steps `e;` with an optional middle relation that must fit the top one and a proof block;
    at least two steps; a statement, not an expression. `seq!` (also `e; n`), `set!`, `iset!`, `map!` and `imap!` (`k => v`).
    `assert_*_equal!(a, b)` or `(a == b)`, optionally `, x[: T] => { … }` (no type for seqs); `assert_by_contradiction!(e,
    { … })`. `open_atomic_invariant!` and the like: `inv => x => { … }`, with a credit first in proof code (corrected in
    review p6, below: none in exec code); `x` is tracked. The atomic-update macros: `au, p => { … }`. `atomic_with_ghost!`: the operation by name and
    number of operands, then `update prev -> next;`, `returning ret;`, and `ghost g => { … }`, in that order.
  - `struct_with_invariants!` is a struct and a `spec` method of it (`<Lock<T>>::wf`) whose first parameter is `self`; its body
    is invariant declarations (`invariant on f with (…) forall |…| where (…) specifically (…) is (…) { … }` and `predicate
    { … }`), whose names are plain and distinct (where each is visible was corrected in review p6, below). The checks that need the struct's field types
    (`AtomicU64<_, u64, _>`) are left to Verus.
  - Of about 170 small programs, Verus and we disagree on 6: two are unqualified `assert_by_contradiction!`, which the
    judging script cannot find; `a == b` for maps and multisets works only inside vstd, which we accept everywhere; and two are
    the field-type checks. Of 13,883 one-token edits of a source with every macro, we accept 232 that Verus rejects, almost all
    those field-type checks, and reject 132 that it accepts: the clause-keyword rule, and `seq![id 1int]`, which Verus's token
    rejoining reads as a path. The edits found an endless loop on `predicate` without a block, and that Verus rejects
    `forall(…)`, `exists(…)`, and `choose(…)` with parentheses.
  - The corpus: no new error but in Verus tests that expect it; the meaning of the index changes only in Verus code (492 files).
    Speed is unchanged.
- **Step 10 done (2026-12-17).** The lookups of §5.5 that were missing are in `RustIndex`: `structs`, `enums`, `traits`,
  `impls`; `getImpl(selfType, traitOpt, genericOpt)`, `implsForType`, `implMethod`, `traitMethod`; `fields(owner)` (also
  `E::V` for a variant) and `field`; `marker(id)`; `gumboDocOwners(id)`; `gumboClause(path, id)`, the one entry and how many
  there are; and `allSymbols`, every source declaration by qualified name (items, fields, variants, and the bindings of
  parameters, clauses, and bodies). Matching is syntactic: type and path texts are compared after `RustIndex.normalize`,
  which writes them as `nameText` does; aliases, imports, and generics are not resolved, and every lookup returns its
  candidates in source order.
  - *Derived* (`RustIndex.derived`, `derivedNamed`, `derivedFrom`): what Verus generates, never a declaration. The spec
    function of `dual_spec` (its given name, or `__VERUS_SPEC_<name>`), `_VERUS_VERIFIED_<name>` of an attribute-form `with`,
    the predicate type of an atomic spec (its `type P`, or the function's name in Verus's Pascal case with
    `AtomicUpdatePredicate`, at the top of the `verus!` invocation: corrected in review p6), and of `struct_with_invariants!` `FieldType_<S>_<f>`
    for every field and `InvariantPredicate_auto_<S>_<f>` for each field with an invariant. Each name was confirmed by
    referring to it in a program that Verus compiled, also for the edge cases of the Pascal case (`get_HTTP_code`, `a1b`).
    A derived artifact names its source by path and span, as items have no other id.
  - The inventory's UNVERIFIED items are settled by runs at the pin: two consecutive `proof_with!` are rejected, rustc 1.99.1
    spells const traits as `const trait` and `const impl`, and the binders of the invariant and atomic-update macros are
    as step 9 parses them; the credit of the invariant macros was settled only in review p6. Function-level `with` in `verus!` was settled earlier.
- **Claude review p6 (2026-12-18)** of the p5 fixes and steps 9 and 10, by a fresh Claude subagent as Codex had no credits
  (`claude-review-p6.md`, on the state in `codex-p6-snapshot/`): 0 P1, 6 P2, 8 P3. Each was reproduced by running it, and
  all are fixed:
  - *Scopes of `struct_with_invariants!`*, as `struct_decl_inv.rs` expands them: `where` and `specifically` go into the wf
    function and see the `forall` variables and `self`; the predicate is the body of a function of a generated type and sees
    the names after `with`, the `forall` variables, and the `is` parameters, but not `self`. Two scopes per declaration; the
    predicate's has no function parent and sees the other. The distinctness check is n log n (it was quadratic).
  - *Order.* Nested item ranges are sorted into source order like the clauses: a label of a function nested in a constant's
    attribute contract also labelled the constant's entry when the value held a function too.
  - *Recovery.* A broken relation in `calc!` records the rest of the argument as a region (ids in it were lost silently). An
    item nested in a body after a statement recovery that skipped `pub` or a qualifier word is uncertain, as at item level (p5
    finding 5 held only there). `struct_with_invariants!` without a struct and then a function gives uncertain items (its `wf`
    was an exact free function); it is also parsed outside `verus!`, which it wraps its output in.
  - *The credit of `open_atomic_invariant!` and `open_local_invariant!`*: none in exec code, as they put their own first; one
    in proof code, where they become `…_in_proof`. Proof code is what the syntax shows: the body of a `proof` or `axiom`
    function, `proof { }`, `proof!`, the proof of an assertion, a call-site `atomically` block, and the blocks of the macros
    that expand into a proof. The inventory row said otherwise and is corrected.
  - *Element grammar*, judged by Verus: the macros' names are identifiers (not `_`, not `update`, `returning`, or `ghost`);
    the type in `assert_*_equal!` and the pattern of the atomic-update macros are also expressions (generic arguments need
    `::<`; no `ref`, no `@`); `calc!` and `assert_*_equal!` with `()` or `[]` and no `;` at the end of a block are
    expressions and rejected; `assert_by_contradiction!` may be an expression; `is (tracked v: T)` and `forall ||` are
    accepted; the struct has named fields.
  - *Binders*: `prev`, `next`, and `ret` of `atomic_with_ghost!` are `ghost`, and `g` and the opened invariant are mutable,
    as vstd declares them.
  - *Derived*: the atomic predicate type is at the top of the `verus!` invocation, also for a function in a module or nested
    in a function; every record has `uncertain`, from its source item and from damage in the part that gives its name
    (not yet when the item was found uncertain after its records were made: review p7).
    Verus's Pascal case of non-ASCII names (`ñandu_x` to `ÑanduX`) is not done: Slang's `C` changes case of ASCII only.
  - *Lookups* go through indexes built once (`ChainIndex` by self type, owner path, trait, id, and offset), and an impl
    keeps its generics as normalized text, so nothing is rescanned or lexed again (but `symbolAt`, indexed in review p7). `gumboDocOwners` gives the item that
    carries the comment (`GumboDocId.ownerSpan`), not another with its path under `cfg`. `allSymbols` leaves out the target of
    `assume_specification`. What `getImpl` matches, for Phase 3's adapter: the self type with its arguments (the legacy
    `getImplH(GenericParam("API", "X_Get_Api"), "X_Application_Api")` is `getImpl("X_Application_Api<API>", None(),
    Some("API: X_Get_Api"))`), the trait or `None` for inherent impls, and the generic parameters as written with `None` for
    any; bounds in a `where` clause are not compared; negative impls are not among them (`implsForType` has them).
  - *Tests.* The three tests that pinned the wrong scopes, credit, and modes are corrected; 38 programs judged by Verus are
    fixtures (with `vstd::imap`, `iset`, and `iset_lib` imported too, all agree); the nesting test has the step 9 macros and
    the scaling test the names of an invariant declaration. The grid excuses an edit at a name only for ids that move; ids
    may be lost without a message only by an edit of a `verus_spec` attribute's name, which makes it another attribute
    that rustc resolves. It loses ids in 1,579 of 5,928 edits (434 lose the last item), the bound now: the earlier 1,581 was
    set after the source grew by step 9's macros, and the credit removed from its source here takes 24 edits.
  - The corpus: no new error. The meaning of the index changes in 34 files, all in macro binders (scopes, modes, and
    mutability) and the new uncertainty of derived records. Speed is unchanged.
  - Still open for the end of Phase 2 (review question 6): no oracle compares the attribute form, the proof macros, or the
    step 9 macros (`builtin_macros`' own parsers could, at the pin); paired fixtures exist for function clauses and loops but
    not for closures, constants, or calls, nor through the lookups; and the plan has no mapping from production to independent
    check that the exit criterion asks for.
- **Speed.** Parsing the corpus takes 9% longer than before Phase 2, for the trees and scopes of contracts. It
  was 44% at first: `primary` had grown past 8,000 bytes of bytecode, above which HotSpot never compiles a method.
  It is split now, and a test keeps every parser method below 7,500 bytes.

## Paired fixtures (2026-12-18)

The exit criterion's list of paired fixtures is a test (`RustParserUnitTest`, "Paired fixtures"): for each owner, the macro
form and the attribute form of one contract give the same view of the index, and only the recorded form differs. The
owners: a function with every clause kind (`by`, `requires`, `recommends` with `via`, `ensures` with triggers,
`default_ensures`, `returns`, `decreases` with `when` and `via`, `opens_invariants`, `no_unwind` with `when`), a function
with an atomic spec, a constant, a static, `while let`, `loop`, `for` with its iterator, and a closure; each has GUMBO ids.
Calls have no macro form, so `proof_with!` and `verus_spec(with …)` are paired, on a `let` and on a call. The view: the
clauses by keyword (the two forms order a loop's clauses differently), and for each entry and part its text, id, mode, type,
and what it sees, its tree and what `symbolAt` gives at each offset, both relative to the entry's start, and `gumboClause`
for each id. Verus at the pin accepts all 20 sources; both sides of a pair give the same name errors where a name is unknown.

It found two things, both fixed: `symbolAt` gave no scope for an entry that is only a name in an attribute (the prover of
`by(…)`, the `type P` of an atomic spec), which lies outside every scope of its item, so it now gives the scope the entry
records; and the clauses inside an atomic spec in an attribute were recorded with the macro form.

## Production mapping (2026-12-18)

What checks each production of inventory §4.A–§4.J independently (exit criterion). The evidence was counted, not
recalled (`phase2-tools/mapping/`): a pattern for each production, matched against the inputs of each check.
- *oracle*: the comparison of `RustParserSpikeTest` with `orc5` (bindings, clause entries, name uses, and trees), with
  the number of files of the Verus repository and of the HAMR models that have the production.
- *item comparison*: step 7's comparison of item data with `verus_syn` on 16,264 files (qualifiers, modes, publish,
  returns, fields, variants, paths).
- *verdicts*: small programs that the pinned Verus judged and we agree with (the archived sets of steps 4 to 9, the
  reviews, and those added here), in `RustParserUnitTest`.
- *edits*: one-token edits of a source that has the production, judged by Verus (steps 5 to 9).
- *Verus's parser*: the parsers of `builtin_macros`, copied into the oracle.
- *pairs*: the paired fixtures above. *derived names*: names Verus generates, each compiled by it (step 10).
- *recorded region*: recognized and not parsed, by design; the Verus corpus test fails on anything unparsed that is not
  recorded.

| # | Production | Checked by | Note |
|---|---|---|---|
| 1 | Function modifier order | oracle (294 Verus files, 1116 HAMR files); item comparison; 38 verdicts; edits |  |
| 2 | Fn mode | oracle (306 Verus files, 1122 HAMR files); item comparison; 273 verdicts; edits |  |
| 3 | Publish (openness) | oracle (286 Verus files, 386 HAMR files); item comparison; 35 verdicts; edits |  |
| 4 | broadcast fn | oracle (148 Verus files); item comparison; 5 verdicts; edits |  |
| 5 | Bodiless fn | oracle (146 Verus files, 29 HAMR files); item comparison; 15 verdicts; edits | Which modes may lack a body is checked by fixtures from the cited lines (`syntax.rs:1384-1446`). |
| 6 | broadcast group | oracle (132 Verus files); item comparison; 14 verdicts; edits |  |
| 7 | broadcast use (item) | oracle (138 Verus files); item comparison; 19 verdicts; edits |  |
| 8 | assume_specification | oracle (123 Verus files, 14 HAMR files); item comparison; 29 verdicts; edits |  |
| 9 | global size_of | oracle (1 Verus files); item comparison; 17 verdicts; edits |  |
| 10 | global layout | item comparison; 11 verdicts |  |
| 11 | Mode on const | oracle (2 Verus files, 4 HAMR files); item comparison; 20 verdicts; edits |  |
| 12 | const with ensures | oracle (4 Verus files); item comparison; 9 verdicts; edits | That only `exec const` takes `ensures` is a VIR rule, left to Verus. |
| 13 | Mode / ensures on static | oracle (4 HAMR files); item comparison; 7 verdicts; edits |  |
| 14 | Trait / impl const modes | oracle (2 Verus files, 4 HAMR files); item comparison; 20 verdicts; edits | Trait consts take no `ensures`: fixture from `item.rs:2664-2700`. |
| 15 | Data mode on struct / enum | oracle (64 Verus files); item comparison; 5 verdicts; edits |  |
| 16 | Data mode on field | oracle (96 Verus files, 327 HAMR files); item comparison; 9 verdicts; edits |  |
| 17 | Nested Verus items in blocks | oracle (120 Verus files, 4 HAMR files); item comparison; 174 verdicts; edits | Which words start a nested item: fixtures from the cited lines; the oracle compares the nested items it finds. |
| 18 | verus! container | oracle (302 Verus files, 2355 HAMR files); item comparison; 608 verdicts; edits |  |
| 19 | verus_impl! / verus_trait_impl! | oracle (8 Verus files); item comparison; 1 verdict |  |
| 20 | SignatureSpec (order) | oracle (286 Verus files, 1296 HAMR files); 35 verdicts; edits; pairs |  |
| 21 | Prover | oracle (40 Verus files); 8 verdicts; edits; pairs |  |
| 22 | requires | oracle (371 Verus files, 999 HAMR files); 65 verdicts; edits; pairs |  |
| 23 | recommends … via | oracle (139 Verus files, 2 HAMR files); 8 verdicts; edits; pairs |  |
| 24 | ensures | oracle (350 Verus files, 1344 HAMR files); 88 verdicts; edits; pairs |  |
| 25 | default_ensures | oracle (32 Verus files); 3 verdicts; pairs |  |
| 26 | returns | oracle (83 Verus files); 5 verdicts; pairs |  |
| 27 | decreases … when … via | oracle (94 Verus files, 3 HAMR files); 22 verdicts; edits; pairs |  |
| 28 | opens_invariants | oracle (70 Verus files); 14 verdicts; edits; pairs |  |
| 29 | no_unwind | oracle (74 Verus files); 3 verdicts; edits; pairs |  |
| 30 | Fn-level with | oracle (59 Verus files, 152 HAMR files); 33 verdicts; edits; derived names (`_VERUS_VERIFIED_<f>`) |  |
| 31 | Atomic spec | 10 verdicts; edits; pairs; derived names (the predicate type) |  |
| 32 | Named / mode return | oracle (234 Verus files, 316 HAMR files); item comparison; 19 verdicts; edits; pairs |  |
| 33 | tracked param | oracle (96 Verus files); item comparison; 9 verdicts; edits |  |
| 34 | Ghost(x) / Tracked(x) param pattern | oracle (33 Verus files); 8 verdicts; edits |  |
| 35 | Spec-list grammar (Spec) | oracle (456 Verus files, 1348 HAMR files); 205 verdicts; edits | The list grammar is that of every clause, compared entry by entry by the oracle. |
| 36 | Per-entry attributes | oracle (3 Verus files); 3 verdicts | Not at the start of an entry, an inner attribute is rejected (found by the mapping, fixed). |
| 37 | Struct-literal restriction in clause heads | oracle (10 Verus files, 1 HAMR files); 3 verdicts | No fixture before the mapping; 6 judged programs now. |
| 38 | Closure contract | oracle (4 Verus files); 2 verdicts; edits; pairs |  |
| 39 | Closure arg mode | 4 verdicts; edits | In ghost code only `proof_fn` closures take `tracked` arguments (found by the mapping, fixed); exec closures do. |
| 40 | proof_fn closure | 3 verdicts; edits | Whether a `proof_fn` closure is in proof mode is left to Verus. |
| 41 | spec_fn type | oracle (69 Verus files); 3 verdicts |  |
| 42 | FnSpec type (deprecated) | oracle (23 Verus files); 1 verdict |  |
| 43 | proof_fn type | 7 verdicts |  |
| 44 | Ghost<T> / Tracked<T> | oracle (65 Verus files, 277 HAMR files); 24 verdicts; edits | Ordinary types; the oracle sees them only through the bindings of their names. |
| 45 | Ghost(e) / Tracked(e) expressions | oracle (59 Verus files, 277 HAMR files); 156 verdicts; edits | Ordinary calls; their trees are compared. |
| 46 | while specs | oracle (7 Verus files, 3 HAMR files); 3 verdicts; pairs |  |
| 47 | loop specs | oracle (7 Verus files); 2 verdicts; pairs |  |
| 48 | for specs and iterator name | oracle (7 Verus files); 1 verdict; edits; pairs |  |
| 49 | Call-site atomically | 1 verdict; edits |  |
| 50 | let ghost / let tracked | oracle (77 Verus files); 23 verdicts; edits |  |
| 51 | Exec let with Ghost(x)/Tracked(x) | oracle (24 Verus files); 2 verdicts |  |
| 52 | proof block | oracle (33 Verus files, 157 HAMR files); 5 verdicts; edits |  |
| 53 | assert | oracle (174 Verus files, 13 HAMR files); 65 verdicts; edits |  |
| 54 | assert forall | oracle (82 Verus files); edits |  |
| 55 | assume | oracle (12 Verus files, 1 HAMR files); 4 verdicts |  |
| 56 | reveal / reveal_with_fuel / hide | oracle (67 Verus files); 4 verdicts; edits |  |
| 57 | broadcast use (statement) | oracle (126 Verus files); 17 verdicts |  |
| 58 | &&& / \|\|\| | oracle (120 Verus files, 4 HAMR files); 5 verdicts |  |
| 59 | Implication / equivalence | oracle (225 Verus files, 295 HAMR files); 11 verdicts; edits |  |
| 60 | Extended equality | oracle (126 Verus files, 2 HAMR files); 2 verdicts |  |
| 61 | Chained comparison | oracle (38 Verus files, 3 HAMR files); 1 verdict |  |
| 62 | is / isnt | oracle (44 Verus files, 414 HAMR files); 1 verdict; edits |  |
| 63 | has / hasnt | oracle (103 Verus files, 274 HAMR files); 1 verdict |  |
| 64 | matches | oracle (18 Verus files, 4 HAMR files); 1 verdict; edits |  |
| 65 | View @ | oracle (142 Verus files, 286 HAMR files); 1 verdict |  |
| 66 | Arrow field | oracle (22 Verus files); 1 verdict |  |
| 67 | final(e) | oracle (92 Verus files, 402 HAMR files); 2 verdicts |  |
| 68 | old(e) | oracle (118 Verus files, 425 HAMR files); 1 verdict | An ordinary call; that a `&mut` parameter needs `old` or `final` in `ensures` is a VIR rule, left to Verus. |
| 69 | int/nat casts | oracle (117 Verus files, 6 HAMR files); 1 verdict |  |
| 70 | forall / exists | oracle (168 Verus files, 21 HAMR files); 17 verdicts; edits |  |
| 71 | choose | oracle (56 Verus files); 2 verdicts |  |
| 72 | Outer #[trigger] | oracle (191 Verus files, 20 HAMR files); 1 verdict; edits |  |
| 73 | Inner #![trigger …] | oracle (92 Verus files); 10 verdicts; edits |  |
| 74 | #![auto], #![all_triggers] | oracle (46 Verus files); 3 verdicts |  |
| 75 | Ensures-group triggers | oracle (58 Verus files); 6 verdicts; edits |  |
| 76 | Pattern grammar | oracle (1750 Verus files, 911 HAMR files); 9 verdicts | Patterns are compared as bindings (name, kind, mutability, mode) and what each use resolves to. |
| 77 | Ghost(x) / Tracked(x) destructuring | oracle (37 Verus files); 11 verdicts; edits |  |
| 78 | Return pattern | oracle (537 Verus files, 338 HAMR files); 20 verdicts; edits |  |
| 79 | Owner dispatch | oracle (8 Verus files, 52 HAMR files); 398 verdicts; edits; pairs |  |
| 80 | Fn: SignatureSpecAttr | oracle (52 HAMR files); 41 verdicts; edits; pairs; derived names (`_VERUS_VERIFIED_<f>`) |  |
| 81 | Fn-level with (attribute) | 16 verdicts; edits |  |
| 82 | by(prover) / atomically in attribute form | 9 verdicts; pairs |  |
| 83 | Closure owner | 43 verdicts; edits; pairs |  |
| 84 | Loop owners: LoopSpec | 53 verdicts; edits; pairs |  |
| 85 | const / static owner | 12 verdicts; edits; pairs |  |
| 86 | Call / expression owner: WithSpecOnExpr | 91 verdicts; edits; pairs |  |
| 87 | let owner | 29 verdicts; edits; pairs |  |
| 88 | proof! | oracle (4 Verus files, 1 HAMR files); 48 verdicts; edits |  |
| 89 | proof_decl! | oracle (2 Verus files); 28 verdicts; edits |  |
| 90 | proof_with! | oracle (5 Verus files); 79 verdicts; edits; pairs |  |
| 91 | #[verus_verify(…)] | oracle (5 Verus files, 52 HAMR files); 34 verdicts; edits; derived names (`dual_spec`) |  |
| 92 | cfg_attr-gated verus_spec | 10 verdicts; edits | The condition is not evaluated (open item); Verus drops a false one. |
| 93 | #[verifier::name] | oracle (301 Verus files, 529 HAMR files); 6 verdicts | Which names Verus knows is not checked: any `verifier::name` is accepted. |
| 94 | Legacy #[verifier(name)] | oracle (12 Verus files); 5 verdicts |  |
| 95 | #[via_fn] | oracle (3 Verus files); 2 verdicts | That the function is used by `decreases … via` is left to Verus. |
| 96 | #[verus::internal(...)] | oracle (32 Verus files) | Produced by expansion, not written: the oracle compares the vstd files that have it. |
| 98 | calc! | oracle (20 Verus files); Verus's parser `CalcInput` in the oracle; 31 verdicts; edits |  |
| 99 | seq!, set!, map!, imap!, iset! | oracle (59 Verus files, 5 HAMR files); 28 verdicts; edits |  |
| 100 | assert_by_contradiction!, assert_*_equal! | oracle (16 Verus files); 46 verdicts; edits |  |
| 101 | open_*_invariant!, *_atomic_update! | oracle (11 Verus files); 40 verdicts; edits |  |
| 102 | atomic_with_ghost! | oracle (8 Verus files); Verus's parser `AG` in the oracle; 28 verdicts |  |
| 103 | struct_with_invariants! | oracle (4 Verus files); Verus's parser `SDI`/`InvariantDecl` in the oracle; 24 verdicts; edits; derived names (`FieldType_…`, `InvariantPredicate_auto_…`) |  |
| 104 | state_machine!, tokenized_state_machine!, case_on_*! | recorded region (4 Verus files) | Recognized, not parsed: a recorded opaque region (the Verus corpus test fails on an unrecorded one). |
| 105 | verus_enum_synthesize, is_variant, Structural | recorded region (4 Verus files, 156 HAMR files) | Attributes and derives with no syntax of their own: the item they are on is parsed as usual. |
| 106 | contrib macros | recorded region (1 Verus files) | Recognized, not parsed: a recorded opaque region. |
| 107 | Internal expansion macros | recorded region (61 Verus files) | Expansion plumbing, not written by users: a recorded opaque region where it occurs (vstd). |

The mapping found three things, all fixed: an inner attribute in the middle of an entry
(`r > #![verifier::proof_note("n")] 0`) was accepted; so was a `tracked` argument of a closure that is not `proof_fn` in
ghost code (proof code or a spec function), which the macro leaves for rustc to reject; and a fixture of step 4 had
required that, written before Verus could be run. Rules that it showed to be Verus's own and not syntax: that a
`&mut` parameter needs `old` or `final` in `ensures`, how a `#[via_fn]` function is used, and that a `proof_fn` closure
is in proof mode (left to Verus already).

## Step 11: the recorded run (2026-12-18)

The run of the exit criterion, with both properties given, so that the tests that read the Verus corpus and the oracle
dumps ran (they are skipped without them): `RustParserUnitTest`, `RustParserSpikeTest`, `RustParserRecoveryTest`, and
`CParserSpikeTest`, 109 tests, all pass, with `-Dverus.corpus=` the pin's `vstd` and `examples` and `-Dparsers.oracle=` the
`orc5` dumps of the HAMR models, the Verus repository, and the 289 judged programs (`phase2-tools/oracle/make-dumps.sh`).

| Criterion | Result |
|---|---|
| `vstd` and `examples` at the pin | 288 files, no lexer or parser error, none lossy; 6,665 clause entries; what is not parsed is 375 macro invocations, each a recorded region |
| Fixtures per production | the mapping above: every production has a check; the unit test has the programs Verus judged |
| Paired fixtures | 10 pairs, every view equal but the recorded form |
| Oracle | 11,239 files: 409,408 bindings, 100,119 clause entries, 927,457 name uses, and 2,623,441 tree nodes agree; 1,511 nodes have the three shapes our trees keep otherwise; the one file with `box` patterns is skipped |
| No silence | the Verus corpus test fails on anything unparsed that is not a recorded region; recovery: 1,200 mutations of 60 files, no crash, nothing lossy; 284 damaged envelopes, all reported |
| Criterion 4 on contracts | deletion grid 35,880 cases and edit grid 1,226,820, no failure; contract grids (macro and attribute form, 2,399 each) and the Phase 2 grid (5,928 edits) lose no id silently |
| Damaged inputs | below |
| Corpus without false errors | 62,578 files: no error that syn accepts but in rustc's nightly syntax and the 15 Verus test snippets that expect it |

*Damaged inputs that Verus rejects and we accept.* The edits judged by the pinned Verus were rerun with the final parser
(`phase2-tools/step11/`): contracts 13,987, items 14,331, the attribute form 8,323 and 17,768, and the step 9 macros 13,883,
68,292 in all. We accept 295 that Verus rejects (1,221 of 23,540 at the start of Phase 2, by the parser of Verus alone):
- 262 are checks of Verus beyond syntax: 222 field types of `struct_with_invariants!`, 25 entries that are not `bool`, 7
  `proof_fn` closures outside proof mode, 6 builtin headers (`requires(…)`, `invariant(…)`) called in `proof!`, a `Ghost`
  parameter typed `Tracked`, and a destructuring assignment.
- 33 are syntax that is recorded here and not modeled: a type path with parenthesized arguments outside the `Fn` traits
  (`id (A, B)`, 8), `let` followed by a Verus macro (5), Verus operators in a `via` expression (4), an operator after
  `reveal_with_fuel(…)` that joins the next statement (4), `ensures` inside the triggers of `ensures` (3), `ghost!{…}` as an
  item in Verus code, which Verus takes or not by what is in it (3), a leading `|` inside `Ghost(…)` (2), `<<T> as A>`,
  where the lexer's `<<` is one token (1), `#[cfg_attr= (…)]` (1), a Verus panic on `for | k` (1), and the `==` form of
  `assert_maps_equal!` with an index, which only vstd's own uses match (1).
We reject 563 that Verus accepts, nearly all for the clause-keyword rule (a clause keyword used as a name or a type).

The rerun pointed at rules, each confirmed by a judged program and now enforced: `reveal_with_fuel` with its fuel; names
as the parameters of `assume_specification` (also `&x`) and of invariant declarations (not `ghost` or `tracked`); a name in
`-> (tracked x: T)`; a trait after `impl` and after `as` in a qualified path; a type as the default of a type parameter; and a
clause keyword after `T:` in a where clause, which Verus reads as a bound. Contracts went from 16 to 14, items from 12 to 5,
and the step 9 macros from 232 to 230. Two candidate rules were dropped because Verus's verdicts depend on more than
syntax (`ghost` as a `forall` binder of an invariant, and `ghost!` items).

## Claude review p7 (2026-12-18)

The review of everything since p5 (steps 9 and 10, the p6 fixes, the oracle, the paired fixtures, the mapping, and step
11) was given to Codex, which ran out of credits before reporting (`codex-p7-run-out-of-credits.log`, five unverified
leads); a fresh Claude subagent did it instead (`claude-review-p7.md`, on `codex-p7-snapshot/`): 0 P1, 4 P2, 4 P3, each
reproduced by running it, and Codex's leads 1, 2, and 5 confirmed among them. All are fixed, each reproduced first (five
of the fixes were incomplete, as Codex review p8 showed: see there):
1. *Derived records of an uncertain item were exact* when the item became uncertain by starting in or running into damage:
   that was decided after `itemOf` had made its records (954 of 5,000 random edits). It is decided before now, so the item,
   its children, and its records get it; a `struct_with_invariants!` that is not a struct and a function makes everything in
   it uncertain; and the index marks any record whose source item is uncertain. A test makes 1,000 single-token edits of a
   source with every kind of derived record and finds none exact with an uncertain source.
2. *Ghost code* is now one flag that follows Verus's `inside_ghost` (`syntax.rs`): the bodies of `spec`, `proof`, and
   `axiom` functions, every clause entry, `assert`, `assume`, `reveal`, `hide`, and `assert forall`, the argument of
   `Ghost(…)` and `Tracked(…)` (also with a turbofish), the value of an exec `let ghost` or `let tracked`, `proof { }`,
   `proof!`, a call-site `atomically` block, and the blocks of the macros that expand into a proof. The credit rule and the
   `tracked` closure argument rule use it; before, a credit in `let tracked y = { open_local_invariant!(credit => …); … }`
   or in `Ghost({ … })` was a false error. 29 programs judged by Verus agree.
3. *Attributes with no item after them* at the end of a file, module, impl, trait, or `verus!` body were dropped without a
   word, with the GUMBO ids of a `verus_spec` among them. They are an error now ("Expected an item after attributes", as
   rustc), a recovered region, and a warning for each id; an outer doc comment there is an error too (rustc E0585). Verus
   rejects each of the 10 judged cases; in an impl it gives a coded error (E0584), which we report as well.
4. *Fields and symbols carry certainty.* `fields(owner)` gives each candidate (a struct, union, or variant with that path)
   with its item, in source order, so `cfg`-gated alternatives are no longer merged into one list, and `field(owner, name)`
   gives the item with the field; `RustSymbol.uncertain` is its item's.
5. *The element type of `assert_*_equal!`*: a `<` is reported only outside a macro's arguments and the leading `<…>` of a
   qualified path; `k: tk!(Option<u8>)` and `k: <S as T>::A` are accepted, as by Verus (9 judged).
6. *`symbolAt`* is a binary search plus a walk up the nesting (`SpanTree`, built once for the items and per item for its
   scopes and bindings): 1,000, 4,000, and 16,000 functions take 7, 30, and 97 ms for one query each (14 and 178 ms before
   for the first two). On the 11,245 oracle files and 421 damaged inputs, 32 million queries give what the scan gave.
7. *The damage check of derived records* looks only at the item's own errors and, by binary search, at those found
   before the items were parsed: 10,000 functions with an error and 20,000 with `atomically` parse in 861 ms (2,019 before;
   799 without the errors).
8. *The oracle comparison.* `orc5` prints each entry's keyword (`K lo:hi keyword`, `phase2-tools/oracle/orc5/kw.py` after
   `patch.py`), and the test compares it and the entry's owner (the nearest scope around it that a contract does not add,
   by kind and start). The files left out for an error of ours must be among six recorded ones (4 rustc files with nightly
   syntax, and the `cfg_attr(any(), …)` probes `pr/5` and `pr/7`). `pr/518` and `pr/519` are no longer in `pr`: qualified,
   Verus rejects them, and they were judged accepted only because the judge dropped "cannot find macro". The judge
   (`rv/many.py`) now gives `UNRES` for a program whose only errors are a macro or attribute not found, and `cmp.py` leaves
   those out. The reviewer's other doubt, that the import list left `assert_*_equal!` and `calc!` unexpanded, does not hold
   at the pin: inside `verus!` they resolve with the list used, invalid programs are rejected with or without
   `use vstd::assert_maps_equal;` and `use vstd::calc;`, and 150 programs sampled from each edit set show no macro or
   attribute unresolved but those an edit renamed (`veruson!`, `#[ensures]`), so no earlier verdict changes. Four `l3`
   files (smallvec 1.16.5 in the cargo cache) are gone from the machine, so the oracle has 11,245 files now.

Not changed: the reviewer's minor accepted-but-rejected cases (`assume_specification[ S::f ](self)`, `impl for<'a> Tr<'a>
for S`, and `reveal_with_fuel(f, 2 + 1)`, a Verus internal error) are left to Verus, as are doc comments at the end of a
block.

Rerun after the fixes: unit tests 92 pass (grids unchanged, no failure); the corpus of 62,578 files has no new error; the
five edit sets give the same counts as step 11 (295 accepted that Verus rejects, 563 the other way); the recorded run
of the four classes with both properties, 110 tests, all pass: the Verus corpus as in step 11, and the oracle on 11,235
files (6 left out for a recorded error of ours, 4 that syn rejects) with 408,752 bindings, 100,119 entries with their
keywords and owners, 926,256 uses, and 2,619,274 nodes, no difference.

## Codex review p8 (2026-12-18)

Codex reviewed the fixes of Claude review p7 (`codex-p8-review.md`, brief `codex-p8-brief.md`, on `codex-p8-snapshot/`):
0 P1, 2 P2, 6 P3, read statically. Each was reproduced first, and all are fixed:
1. *The arguments of the step 9 macros are ghost code by the macro, not by the code around it.* vstd wraps each macro in
   one of `builtin_macros` that starts a visitor of its own (`syntax.rs` `proof_macro_exprs`, `inv_au_macro_exprs`,
   `rewrite_expr`): `seq!`, `set!`, `map!`, `imap!`, `iset!`, `assert_*_equal!`, `assert_by_contradiction!`, and `calc!` make
   all of their arguments ghost; the invariant macros make the credit and the invariant ghost and the block as their form,
   the atomic-update macros the update ghost and the rest as the form (the `_in_proof` one, which Verus chooses in ghost
   code); `atomic_with_ghost!` makes its operands exec and its block ghost. A credit inside `seq![{ … }]` in exec code was a
   false error.
2. *`Ghost` and `Tracked` are wrappers only as `handle_mode_blocks` takes them*: one path segment (also `::Ghost`), perhaps
   with generic arguments that end the path, and one argument; `Ghost::<_>::new(|tracked x| x)` was a false error.
3. *The element type of `assert_*_equal!`* skips the arguments of a turbofish, which are types: `Option::<Option<u8>>`.
4. *The derived-record safety net* indexes the uncertain items once (`ChainIndex`), and only when there are derived
   records; the persistent set it used copied its table on every insertion.
5. *`symbolAt` within one item*: an item's clause keywords, entries, parameters, fields, and variants are indexed as its
   scopes and bindings are (`ItemTrees`), and an entry's recorded scope is found by id. Building a `SpanTree` was itself
   quadratic: `for (i <- s.indices) yield i` goes through the runtime's `ZRange.map`, which appends to an immutable
   sequence (`Z.scala`); the parsers no longer use a `yield` over a range (the other one was the arguments of `rlimit`).
   32,000 clauses in one function: 25 ms for one query per entry, 51 ms to build the index (451 ms before).
6. *The damage check of derived records* sorts the item's own error offsets once and binary-searches them.
7. *The oracle's keywords* are restored after each entry, so a function nested in an entry no longer lends its keyword to
   the next entry (`kw.py`).
8. *The recorded owner is compared.* `orc5` prints each entry's owner as the parser records it (`K lo:hi keyword
   context:offset`: `fn`, the `atomically` of an atomic spec or a call, the loop's keyword, the closure's first token,
   `assert`, `const` or `static`, `assume_specification`), and the test compares it with `Clause.context` and `ownerSpan`,
   besides the scope around the entry. A wrong owner or keyword in a dump is reported.

The new fixtures are 21 programs judged by Verus for 1-3, and the scaling test has uncertain items with a derived
record, `dual_spec` attributes with an error each, and `symbolAt` at every entry of one function. `symbolAt` was compared
with the pre-p7 implementation, every part of its answer, on 11,666 files (32.7 million queries): no difference.

Rerun after the fixes: unit tests 93 pass (grids unchanged, no failure); the corpus has no new error (list 4 has 31,058 of
its 46,163 files now: three older rustup toolchains were removed from the machine); the five edit sets give the same
counts; the oracle dumps (remade) agree on keywords, recorded owners, and scopes, but in the one file with `box` patterns;
the new scaling cases grow 2.3, 4.1, and 4.8 times for 4 times the size. The recorded run of the four classes with both
properties, 111 tests, all pass: the Verus corpus (288 files, 6,665 entries, 375 macro invocations not parsed, as before),
and the oracle on 11,235 files with no difference (408,752 bindings, 100,119 entries with keywords and recorded owners,
926,256 uses, 2,619,274 nodes); in the scaling test the new cases grow 4.7, 4.3, and 4.3 times.

## Open items (2026-12-19)

Phase 2 is closed (2026-12-19): its exit criterion is met by the recorded run, and the fixes of the closing reviews (Claude
review p7, Codex review p8) are committed (codegen `e65d781e`, test `cc06031a`).

For the runtime's owner: `ZRange.map` (a `for … yield` over a range) is quadratic in the range's length, as it appends to
an immutable sequence; the parsers avoid it.

Known and accepted, unless the owner decides otherwise:
- `VERUS_UNERASED_PROXY__<name>`, which Verus generates for every attribute-form `const fn` with `verus_spec`
  (`attr_rewrite.rs:834-839, 1206-1225`), is not recorded among the derived names; §5.5 does not list it.
- The Pascal case of the atomic predicate type is ASCII only (`ñandu_x` gives `ñanduX`, Verus `ÑanduX`).
- `verus_spec` in a `cfg_attr` is read whatever the condition; Verus drops it when the condition is false.

For Phase 3: `getImpl`'s matching choices (review p6 entry above); `RustDerived.uncertain`, `GumboDocId.ownerSpan`, the
candidates of `fields`, and `RustSymbol.uncertain` are what a guarded lookup needs.

## Steps

1. **The design changes above.** The Phase 1 tests stay as they are. The comparisons with the oracle change
   only by the scopes and bindings inside clauses that become visible, and the oracle learns those in the
   same step.
2. **Nothing skipped silently.** Own-grammar clauses, trigger attributes, and macro containers that hold
   Verus syntax become recorded regions until a later step parses them. The test prints their counts
   by kind; the phase ends with them at zero, except the containers §5.3 keeps opaque.
3. **Statements and expressions** (inventory §4.E, §4.F, §5): `assert` in all its forms, `assume`,
   `reveal`/`reveal_with_fuel`/`hide`, the extended equalities, call-site `atomically`, `&&&`/`|||`
   bullet lists only at the start of a block statement, `matches` continued by `==>`, `&&`, and
   `&&&`, the one-identifier right side of `is`, and triggers as attributes of their quantifier.
   Precedence is checked against the 14-level table with one fixture per adjacent pair.
4. **Function-value types and closures** (§4.C): `spec_fn`/`FnSpec` and `proof_fn` types and proof
   closures with all their restrictions (which options and generic arguments, no return name, where
   `tracked` is allowed). Phase 1 parses their parameters and rejects a type argument next to options.
5. **Clauses as data, for every owner** (§4.B–§4.D): `recommends … via`, `decreases … when … via`,
   `opens_invariants`, `no_unwind when`, `with`, `by(prover)`, and the atomic spec, on functions, loops,
   closures, assertions, `const`/`static` items, call-site `atomically`, and `assume_specification`.
   Clause order and context are checked against the tables in §5.3: a violation is diagnosed and the
   clause is still recorded. Entries keep their inner attributes (`proof_note`, `custom_err`).
   GUMBO ids and markers attach the same way everywhere (§5.4).
6. **Bindings** (§5.5, inventory §7 item 30): named and pattern returns, `with` inputs and outputs,
   quantifier, `choose` and `assert forall` binders, the `for` iterator name, `matches` bindings over
   their continuation, atomic-spec and `atomically` binders, and `Ghost(x)`/`Tracked(x)` modes, each
   with the scope the inventory gives it.
7. **Items** (§4.A): `global`, modes and publish slots as fields instead of text, the return's mode,
   name or pattern, and type as fields (`retText` is `(r: T)` today), the target path of `assume_specification` (opaque today), enum variants with their fields,
   data modes, the limited set of Verus items recognized inside bodies, `verus_impl!`/
   `verus_trait_impl!`, and a diagnostic for a wrong modifier order (`spec open spec fn`).
8. **Attribute form** (§4.H): `#[verus_spec]` on loops, closures, locals, calls, and constants, also
   inside `cfg_attr`; `dual_spec`; `#[verus_verify(…)]`, the legacy `#[verifier(name)]`, and `#[via_fn]`;
   `proof!`, `proof_decl!`, and `proof_with!` with their scope rules. Bodies of attribute-form functions
   stay plain Rust.
9. **Containers** (§4.J): `calc!`, the collection literals, `assert_*_equal!`,
   `assert_by_contradiction!`, the invariant-opening macros, `atomic_with_ghost!`, and
   `struct_with_invariants!`. State-machine and contrib macros stay opaque, marked as such.
10. **Lookups** of §5.5 that are missing: `structs`, `traits`, `impls`, `getImpl`, `implMethod`, `traitMethod`, `fields`,
   `implsForType`, `marker`, `gumboDocOwners`, and `allSymbols`. **Derived names** (§5.5 `Derived` records) and the inventory's UNVERIFIED items, which §5.3 leaves to
   this phase: each is settled against the pinned sources, and the inventory updated.
11. **Review**, then results here.

For every step from 7 on, its exit includes: fixtures with the verdict of Verus itself for what the step adds,
accepted and rejected, and one-token edits of its own constructs judged the same way; which declaration a name means where its constructs shadow one another; the mode (Verus or
plain Rust) in which items nested in them are parsed; and its constructs in the grids, with ids.

## Oracle

The reviews of Phase 1 found that tests written from the same understanding as the parser miss the
same cases. Phase 2 therefore compares with Verus's own parser: a small Rust program linked against
`dependencies/syn` at the pin prints, for each of the 288 files, every function (name position,
mode, parameter count), struct, enum, trait, constant, and type alias, and every entry of the
signature clauses with its span. It builds offline and parses all 288 files without an error; its
source and the comparison are in the review archive (`verus-oracle/`).

Baseline before Phase 2: all 4,399 functions agree, and all structs, enums, traits, and constants.
Of 5,678 clause entries, 101 of the oracle's and 111 of ours have no equal counterpart: entries that
begin with trigger attributes, which Verus gives to the clause or group instead, `via` and `when`
parts that we still include in the entry, and the functions with atomic specs. These are steps 3
and 5. The program grows with the steps (loop and closure clauses, binders), and the comparison
becomes a test that reads the dump from a property, like the corpus, and is skipped without it.

The oracle cannot see everything the exit criterion claims yet; it gains, in this order:

- **Damaged input.** Accept or reject, compared over one-token edits (`review4-tools/`, 40,291 inputs):
  valid files cannot show silence.
- **Files with errors on our side** are compared too, instead of skipped, with the differences listed.
- **Scopes and bindings**, from the resolver over `syn` trees that the reviewer wrote
  (`review4-tools/orc`), extended with the Verus binders of step 6.
- **The attribute form**: `verus_syn` has parsers for those grammars; today the program ignores
  `verus_spec`.
- **Macro contents.** `verus_syn` keeps a macro's contents as tokens. The parsers for `calc!`,
  `atomic_with_ghost!`, and `struct_with_invariants!` are in `source/builtin_macros/src/`
  (`calc_macro.rs`, `atomic_ghost.rs`, `struct_decl_inv.rs`) and are built on `verus_syn`, so the program
  can include them at the pin. The element grammar of the collection and `assert_*_equal!` macros is in
  `syntax.rs`.
- **What only the macros reject.** (Now judged by Verus itself, see "Codex review p4".) `verus_syn` accepts some input that `builtin_macros` then refuses (a
  `proof_fn` type with a type argument and options, a named return in a `spec_fn` type). Such rules are in
  the inventory's context column; each gets a negative fixture from the cited line, because the oracle
  cannot see them.

**Oracle extended (2026-12-18).** `orc5` (review archive, `phase2-tools/oracle/`) is the resolver of `orc3` (the
reviewer's, on `syn` and `verus_syn`) with what it could not see:
- *The attribute form*, read as Verus reads it (`attr_rewrite.rs`): `verus_spec` on functions, closures, constants,
  and statics with `SignatureSpecAttr`, on loops with `LoopSpec`, and on calls and `let`s with `WithSpecOnExpr`, also
  inside `cfg_attr`; `proof_with!` for the next statement, `proof!`, and `proof_decl!` (its `let`s and macros stay in the
  block around). The inputs of a function's `with` are parameters and its outputs join the return pattern
  (`take_sig_with_spec`); on a `let`, `Ghost(x)` and `Tracked(x)` in the results declare `x` (`rewrite_exe_pat`).
- *The macros with Verus code*, with the parsers of `builtin_macros` copied unchanged (`CalcInput`, `AG`, `SDI` and
  `InvariantDecl`), and the shapes of vstd's `macro_rules!` for the collections, `assert_*_equal!`,
  `assert_by_contradiction!`, and the invariant and atomic-update macros. Names, modes, and scopes follow the expansions:
  `let ghost` for `prev`, `next`, and `ret`, `let tracked (mut perm, mut g)`, `let (guard, mut x)` for an opened invariant,
  and `output_invariant` for `struct_with_invariants!`, whose predicate has no `self`.

The comparison is a test now (`RustParserSpikeTest`, skipped unless `parsers.oracle` names the dumps): bindings (name,
kind, mutability, mode), clause entries with the `when` and `via` parts, what each name use sees and resolves to, and the
trees, node kinds and spans but of patterns (compared as bindings): 2,623,441 nodes agree. Our trees keep three shapes
otherwise, 1,511 nodes in all: `&&x` is one reference and `x.0.0` one field access (the lexer's `&&` and `0.0` are one
token), and the generic arguments of a turbofish are types; and syn gives a bodiless function a block. On
the 6,958 files of the HAMR models, 3,992 of the Verus repository and its vstd copies, and the 289 small programs of steps
8 and 9 that Verus accepts, it compares 409,408 bindings, 100,119 entries, and 927,431 name uses. All agree but in one
rustc file whose `box` patterns `syn` keeps as tokens. What it does not compare: the names of `with`, `by`, and
`atomically (au)`, which are entries here and bindings there; a constant's clauses other than `ensures`, which Verus
parses and ignores; and `cfg_attr` conditions, which neither evaluates.

Found by it: our `proof_decl!(…)` missed a `let` right after its parenthesis (fixed). Found in the oracle, against Verus
at the pin: `orc3` hid a function's `with` inputs from its body, and let a closure's body see its atomic update, which
Verus does not ("cannot find value"). Before the extension, the oracle had no view of 96 macro binders and 82 other
bindings in the Verus repository, all inside those macros.

The deletion grid (`RustParserUnitTest`) must grow with each step: each new construct is added both as a
damaged item and as the item or statement after one. (Steps 1–5 had not done so; the review's fixes did.)
