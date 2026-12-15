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
  recorded form (§5.3 (b)).
- Items, clause entries, and binders agree with an oracle that does not share our code (below).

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
index. Step 1 therefore makes every skipped range an explicit opaque region first, so that progress
is visible.

## Steps

1. **Nothing skipped silently.** Loop, closure, and own-grammar clauses, trigger attributes, and
   macro containers that hold Verus syntax become recorded regions until a later step parses them.
   The test prints their counts by kind; the phase ends with them at zero, except the containers
   §5.3 keeps opaque.
2. **Statements and expressions** (inventory §4.E, §4.F, §5): `assert` in all its forms, `assume`,
   `reveal`/`reveal_with_fuel`/`hide`, the extended equalities, call-site `atomically`, `&&&`/`|||`
   bullet lists only at the start of a block statement, `matches` continued by `==>`, `&&`, and
   `&&&`, the one-identifier right side of `is`, and triggers as attributes of their quantifier.
   Precedence is checked against the 14-level table with one fixture per adjacent pair.
3. **Clauses as data** (§4.B–§4.D). `ClauseHead` gains the parts of the clauses with their own
   grammar: `recommends … via`, `decreases … when … via`, `opens_invariants`, `no_unwind when`,
   `with`, `by(prover)`, and the atomic spec. Clause order and context are checked against the
   tables in §5.3: a violation is diagnosed and the clause is still recorded. Entries keep their
   inner attributes (`proof_note`, `custom_err`).
4. **Clause owners.** Loops, closures, assertions, `const`/`static` items, call-site `atomically`,
   and `assume_specification` own their clauses in the index, not only functions. GUMBO ids and
   markers attach the same way everywhere (§5.4).
5. **Items** (§4.A): `global`, modes and publish slots as fields instead of text, data modes, the
   limited set of Verus items recognized inside bodies, `verus_impl!`/`verus_trait_impl!`.
6. **Bindings** (§5.5, inventory §7 item 30): named and pattern returns, `with` inputs and outputs,
   quantifier, `choose` and `assert forall` binders, the `for` iterator name, `matches` bindings over
   their continuation, atomic-spec and `atomically` binders, and `Ghost(x)`/`Tracked(x)` modes, each
   with the scope the inventory gives it.
7. **Attribute form** (§4.H): `#[verus_spec]` on loops, closures, locals, calls, and constants, also
   inside `cfg_attr`; `proof!`, `proof_decl!`, and `proof_with!` with their scope rules. Bodies of
   attribute-form functions stay plain Rust.
8. **Containers** (§4.J): `calc!`, the collection literals, `assert_*_equal!`,
   `assert_by_contradiction!`, the invariant-opening macros, `atomic_with_ghost!`, and
   `struct_with_invariants!`. State-machine and contrib macros stay opaque, marked as such.
9. **Review**, then results here.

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
parts that we still include in the entry, and the functions with atomic specs. These are steps 2
and 3. The program grows with the steps (loop and closure clauses, binders), and the comparison
becomes a test that reads the dump from a property, like the corpus, and is skipped without it.

The deletion grid (`RustParserUnitTest`) grows with each step: each new construct is added both as a
damaged item and as the item or statement after one.
