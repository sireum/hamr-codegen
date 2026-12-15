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
- **A declaration is one thing, visible in several places.** A `for` pattern or a return name has one
  binding, with one identity and span, and a list of the scopes that see it, so a lookup from two clauses
  finds the same declaration.
- **Attribute clauses use the same parser and context** as macro clauses; `attrClausesAt`, which starts a
  parser of its own, goes away.
- **Binding kinds** for quantifiers, returns, `with`, the iterator name, `matches`, and atomic specs.
  `forall|x|` is a `ClosureParam` today.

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
   name or pattern, and type as fields (`retText` is `(r: T)` today), enum variants with their fields,
   data modes, the limited set of Verus items recognized inside bodies, `verus_impl!`/
   `verus_trait_impl!`, and a diagnostic for a wrong modifier order (`spec open spec fn`).
8. **Attribute form** (§4.H): `#[verus_spec]` on loops, closures, locals, calls, and constants, also
   inside `cfg_attr`; `dual_spec`; `#[verus_verify(…)]`, the legacy `#[verifier(name)]`, and `#[via_fn]`;
   `proof!`, `proof_decl!`, and `proof_with!` with their scope rules. Bodies of attribute-form functions
   stay plain Rust.
9. **Containers** (§4.J): `calc!`, the collection literals, `assert_*_equal!`,
   `assert_by_contradiction!`, the invariant-opening macros, `atomic_with_ghost!`, and
   `struct_with_invariants!`. State-machine and contrib macros stay opaque, marked as such.
10. **Derived names** (§5.5 `Derived` records) and the inventory's UNVERIFIED items, which §5.3 leaves to
   this phase: each is settled against the pinned sources, and the inventory updated.
11. **Review**, then results here.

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
- **What only the macros reject.** `verus_syn` accepts some input that `builtin_macros` then refuses (a
  `proof_fn` type with a type argument and options, a named return in a `spec_fn` type). Such rules are in
  the inventory's context column; each gets a negative fixture from the cited line, because the oracle
  cannot see them.

The deletion grid (`RustParserUnitTest`) grows with each step: each new construct is added both as a
damaged item and as the item or statement after one.
