# Verus grammar inventory at d17fbd0 (Phase 0)

Checked inventory of every production that Verus adds to or changes in Rust, for
`hamr/codegen/doc/RobustParsers-requirements.md` §5.3 ("Grammar inventory (Phase 0 deliverable)").

## 0. Provenance and method

- Verus commit: `d17fbd0c58abf0d5e86825ea64b96aba72b1b31f` (2026-10-26, "Rename `#[verifier::verify]` to internal name (#3324)").
  Every file was read with `git show d17fbd0:<path>` in a Verus checkout, not from the working tree.
- All `file:line` references below are paths in the Verus repository at d17fbd0.
- `verus_syn` (`dependencies/syn`, crate `verus_syn` 0.0.0-2026-09-06-0133) is a fork of upstream `syn`.
  Its `lib.rs:252` gives `html_root_url = "https://docs.rs/syn/2.0.117"`, so the base is syn **2.0.117**.
  The last upstream merge was squashed (`e3fc060ec`, "Syn merge (#2448)", 2026-05-14), so the exact base
  tree is not in the repository. The Verus deltas were found by diffing every relevant `src/*.rs` against
  crates.io `syn-2.0.119` and discarding upstream drift (cursor→`ParseBuffer` refactors, lint
  attributes, doc comments). The two Verus commits after the merge (`509f1343b`, `fa1787186`: const
  trait/impl) were checked by hand.
- `builtin_macros` (`source/builtin_macros/src`) was read for what each macro accepts, rejects, and
  binds: `syntax.rs` (`verus!`), `attr_rewrite.rs` (`#[verus_spec]`, `#[verus_verify]`, `proof!`,
  `proof_with!`), `lib.rs` (macro entry points), and `calc_macro.rs`.
- Fixtures come from `source/rust_verify_test/tests/*.rs` and, where no test exists, from
  `examples/`. A fixture marked **(Err)** comes from a test that expects a rejection. It shows that the
  form parses but is rejected later.
- **Code reading** marks a fact taken from the implementation that no fixture covers.
  **UNVERIFIED** marks a conclusion that no test was run to confirm.
- "Symbol-table consequence" uses the vocabulary of §5.5: *artifact* (an indexed item or member),
  *clause* (kind, owner, entries), *binding* (an identifier declared in a scope), and *attribute of
  owner*.

## 1. Pinned toolchain and editions

| What | Value | Source |
|---|---|---|
| Rust toolchain | `channel = "1.99.1"`, components `rustc, rust-std, cargo, rustfmt, rustc-dev, llvm-tools` | `rust-toolchain.toml` |
| Default edition used by the Verus driver for user crates | **2021**, unless `--edition` is passed | `source/rust_verify/src/driver.rs:263-266` |
| Editions the test harness accepts | 2018, 2021, 2024 (`--edition 20xx` options) | `source/rust_verify_test/tests/common/mod.rs:412-420` |
| `verus_syn` crate | edition 2021, `rust-version = "1.71"` | `dependencies/syn/Cargo.toml` |
| `vstd` | edition 2021 | `source/vstd/Cargo.toml` |
| `verus_builtin` / `verus_builtin_macros` | edition 2018 | `source/builtin/Cargo.toml`, `source/builtin_macros/Cargo.toml` |
| `rust_verify` (the tool itself) | edition 2024 | `source/rust_verify/Cargo.toml` |

## 2. Newer-than-Rust-2021 or unstable Rust syntax that Verus depends on

| Syntax | Unstable feature | Who relies on it | Evidence |
|---|---|---|---|
| Attributes on expressions and statements (`#[trigger] e`, `#[verifier::proof_block] { … }`, and `#[verus_spec(with …)] call(…)` in attribute form) | `stmt_expr_attributes` | Every crate Verus verifies: injected with `-Zcrate-attr=feature(...)` | `source/rust_verify/src/config.rs:220-231` |
| Inner attributes in non-crate positions | `custom_inner_attributes` | Injected, as above | `config.rs:228` |
| Negative impls `impl !Sync for T {}` | `negative_impls` | Injected; used in `vstd/invariant.rs:170`, `vstd/resource/pcm.rs:58`, `builtin/src/lib.rs:889-897` | `config.rs:223`, `builtin/src/lib.rs:6` |
| `box` patterns | `box_patterns` | Injected (verus_syn parses `box p` as `Pat::Verbatim`) | `config.rs:222` |
| Tool attributes `verus::`, `verifier::`, `verusfmt::` | `register_tool` | Injected | `config.rs:233-235`, `builtin/src/lib.rs:11-17` |
| Fn-trait sugar / tuple traits / `rustc_attrs` | `unboxed_closures`, `tuple_trait`, `rustc_attrs`, `try_trait_v2` | Injected; `builtin` enables `fn_traits` too | `config.rs:220-231`, `builtin/src/lib.rs:3-10` |
| Never type `!` in general type positions (for example `-> (tracked t: !)`) | `never_type` | Test prelude (`common/mod.rs:724`); fixture `prophecy.rs:596` | as cited |
| `proc_macro_hygiene` (attribute macros on expressions) | `proc_macro_hygiene` | Test prelude | `common/mod.rs:723` |
| `const trait`, `const unsafe trait`, `const impl`, `const unsafe impl` | const traits (nightly) | verus_syn parses them (`item.rs:1210-1226, 2435, 2820`). verus_syn also **removed** upstream syn's `impl const Trait` / `impl ?const Trait` handling (upstream syn 2.0.119 `item.rs:2626-2631`). rustc 1.99.1 uses the same spelling: `const trait`, `const unsafe trait`, `const impl`, and `const unsafe impl` compile with the feature, and `impl const T` is rejected ("expected a trait, found type"; run 2026-12-17) | commits `509f1343b`, `fa1787186` |
| `builtin # ident(…)` in type position | `builtin_syntax` | **Not supported**: verus_syn replaced upstream's branch with `FnSpec`/`spec_fn` parsing (`ty.rs:515-538`). The expression form `builtin #` is still parsed as `Verbatim` | diff of `ty.rs` |
| Library-only features (no syntax): `allocator_api`, `core_intrinsics`, `ptr_metadata`, `sized_hierarchy`, `step_trait`, … | various | `vstd/vstd.rs:12-29` (under `cfg_attr(verus_keep_ghost, …)`) | as cited |

Rust 2024 syntax (for example `let` chains) is not required: vstd is edition 2021 and the driver
defaults to 2021. Upstream syn 2.0.117 still parses `let` chains, so a 2021 parser that also accepts
them stays compatible.

## 3. Lexical inventory

| Construct | Exact form | Notes | Source |
|---|---|---|---|
| Verus punctuation | `&&&` `\|\|\|` `<==>` `==>` `<==` `===` `!==` `=~=` `!~=` `=~~=` `!~~=` | Longest match. Lexing `&&&` and `\|\|\|` as single tokens changes valid Rust (`a &&& b` is `a && &b` in Rust), so this lexing must be confined to Verus mode | `dependencies/syn/src/token.rs:850-862`; `rejoin_tokens` `verus.rs:3279-3402` (macro_rules tt rejoining) |
| `!is`, `!has` | `!` **immediately adjacent** to `is`/`has` (no whitespace, `!` with `Spacing::Alone`) becomes the keyword `isnt`/`hasnt` | Adjacency-sensitive; `x ! is V` is not recombined. `isnt` and `hasnt` may also be written directly | `verus.rs:3311-3334`; fixture `adts.rs:1116` `assert(t !is That)`, `exec_spec_verified.rs:2030` `e isnt Named` |
| Contextual keywords (lexed as identifiers; `Ident` parsing still accepts them, since verus_syn `ident.rs` is unchanged) | `spec proof axiom exec open closed uninterp ghost tracked requires recommends ensures default_ensures returns decreases with opens_invariants invariant_except_break no_unwind invariant invariant_ensures assert assume reveal reveal_with_fuel hide implies by forall exists choose is isnt FnSpec spec_fn proof_fn via when any none has hasnt global size_of layout matches broadcast group assume_specification atomically outer_mask inner_mask no_abort` | `no_abort` is declared but never used by the parser (code reading). Several terminate spec lists and where clauses (§4.C), so a variable with such a name cannot appear there unparenthesized | `token.rs:746-800, 1040-1104` |
| Rust reserved keyword reused | `final` (as `final(e)`) | `token::Final` | `expr.rs:2068`, `verus.rs:2104-2118` |
| Integer literal suffixes | `int`, `nat`, `real` (e.g. `2int`, `5nat`, `5real`) | Rust lexers already accept any suffix identifier; verus! assigns them meaning | `source/builtin_macros/src/syntax.rs:3288-3296`; fixture `syntax_attr.rs:356` `x = 2int;` |
| Float literal suffix | `real` (e.g. `1.5real`) | as above | `syntax.rs:3313-3315` |
| Postfix `@` | view: `e@` | Reuses Rust `@` token (a pattern binder in Rust); in expressions it is postfix | `expr.rs:1894-1899` |
| Postfix `->` | `e->field`, `e->0` | Reuses Rust `->` | `expr.rs:1806-1814` |
| `>>` / `>=` splitting in generics | unchanged from upstream syn | — | — |

## 4. Production inventory

Column key: **Construct** · **Syntax** (EBNF-ish: `?` optional, `*` repeat, `,*` comma list with
optional trailing comma) · **Contexts / ordering** · **Defined at** · **Fixture** · **Symbol-table
consequence**.

### 4.A Items and item-level modifiers

| Construct | Syntax | Contexts / ordering | Defined at | Fixture | Symbol-table consequence |
|---|---|---|---|---|---|
| Function modifier order | `attrs vis publish? const? async? unsafe? (extern abi)? broadcast? fnmode? fn name generics (params) ret where? SignatureSpec (block \| ;)` | `publish` comes **before** `const`; `broadcast` comes **after** `extern` and **before** the mode | `item.rs:1694-1718` (`parse_signature`), `item.rs:1671-1684` (`peek_signature`), fields `item.rs:846-860` | `broadcast_forall.rs:672` `pub broadcast proof fn p(i: int)` | `Fn` artifact with `publish`, `broadcast`, `mode`, `spec` |
| Fn mode | `fnmode := spec \| spec(checked) \| proof \| axiom \| exec` (or absent = default/exec) | `spec(` must be followed by exactly `checked)` | `verus.rs:68-76, 792-827` | `modes.rs:1857` `spec(checked) fn f() -> bool { true }`; `modes.rs:1529` `axiom fn foo()`; `modes.rs:1864` `exec fn e() {}` | `Fn.mode` |
| Publish (openness) | `publish := open \| open(crate\|self\|super\|in path) \| closed \| uninterp` | **One slot**: `uninterp` cannot combine with `open`/`closed`. Only `spec` fns may carry it (error `syntax.rs:1368`). A non-private spec fn with a body must say `open` or `closed` (error `syntax.rs:1353`) | `verus.rs:22-56, 729-753`; `restriction.rs` `parse_restricted` | `modules.rs:233` `pub open(crate) spec fn foo() -> bool {`; `opaque_types.rs:163` `uninterp spec fn get_output(&self) -> Self::Output;` | `Fn.publish ∈ {default, open, open(path), closed, uninterp}` |
| `broadcast` fn | `broadcast` before mode | Only `proof`/`axiom` (error `syntax.rs:1377`) | `item.rs:1706`, `syntax.rs:1372-1378, 1401-1405` | `broadcast_forall.rs:11`; `fndef_types.rs:2073` `broadcast axiom fn test1<T>(x: T)` | `Fn.broadcast=true`; its `ensures` become a broadcast lemma |
| Bodiless fn | `… SignatureSpec ;` at module level, in impls, and in traits | `spec` (should be `uninterp`, warns `syntax.rs:1440-1446`) and `axiom` (body forbidden, `syntax.rs:1391`). `proof` without a body is an error outside traits (`syntax.rs:1384`) | `item.rs:1753-1777` (`parse_rest_of_fn`), `item.rs:3081-3117` | `prophecy.rs:596` `axiom fn never() -> (tracked t: !);` | `Fn` with `body=None`, `semi` span |
| `broadcast group` | `attrs vis broadcast group Ident { ExprPath,* }` | Module item **and impl item** (`item.rs:2928`). Members are paths and may carry `#[cfg]` | `verus.rs:385-393, 1746-1766`; `item.rs:1035` | `broadcast_forall.rs:197-200` `pub broadcast group Ring_properties { Ring_succ, Ring_prev, }` | New **artifact** `BroadcastGroup(name, vis, members: [path])` in module/impl namespace (expands to `fn name()` `syntax.rs:2334-2403`) |
| `broadcast use` (item) | `broadcast use ExprPath ;` or `broadcast use { ExprPath,* } ;` | Legacy `broadcast use a, b;` is accepted with a warning flag | `verus.rs:396-404, 1644-1685`; `item.rs:1232` | `btree.rs:758` `broadcast use vstd::map::group_map_lemmas;`; `broadcast_forall.rs:230` `broadcast use {Ring_succ, Ring_prev};` | **Artifact** `BroadcastUse([path])` (uses, not declarations) |
| `assume_specification` | `attrs vis assume_specification generics? [ qpath ] ( FnArg,* )? ret where? requires? ensures? default_ensures? returns? opens_invariants? no_unwind? ;` | Module item. The parameter list is optional, and its parameters are names, not patterns (`&x` too is rejected, run 2026-12-18). **No** `recommends`, `decreases`, `with`, `by`, or `atomically`. Variadics are rejected | `verus.rs:407-426, 1688-1743`; `item.rs:1037` | `opaque_types.rs:251-252` `assume_specification<T> [ return_opaque_variable::<T> ](x:T) -> (ret: impl DummyTrait<Output = T>) ensures ret.bar();` | **Artifact** `AssumeSpec(target path, params, ret)` owning clauses. It names an external fn; it is not a declaration of that fn |
| `global size_of` | `global size_of Type == LitInt ;` | Module item | `verus.rs:563-569, 588-595, 1769-1800`; `item.rs:1230` | `overflow.rs:243` `global size_of usize == 4;` | **Artifact** `GlobalLayout(type, size)` (no name) |
| `global layout` | `global layout Type is size == Lit (, align == Lit)? ;` | `size`/`align` are identifiers checked by spelling | `verus.rs:572-579, 1803-1835` | `layout.rs:417` `global layout S is size == 8, align == 8;` | **Artifact** `GlobalLayout(type, size, align?)` |
| Mode on `const` | `attrs vis publish? fnmode? const NAME: T (= e ; \| ensures Spec block)` | `axiom const` panics in the macro (`syntax.rs:1610`). `publish` is meaningful only for spec consts | `item.rs:1121-1172, 1623-1668`; fields `item.rs:124-136` | `consts.rs:29` `spec const S: int = C as int + f();` | `Const.mode`, `Const.publish` |
| `const` with `ensures` | `… const NAME: T ensures Spec { block }` (replaces `= e;`) | Macro form requires `exec const` (VIR error `"a constant item cannot have \`ensures\` unless it is \`exec const\`"`). Item consts parse `ensures` in **Expr** context (`item.rs:1141, 1640`); the `ImplItem` path uses **Item** context (`item.rs:2956`) but `ImplItemConst::parse` uses Expr (`item.rs:3042`) | as above | `consts.rs:31` `exec const E: u64 ensures E == 2 { 1 + e() }`; `consts.rs:572-573` **(Err)** | Clause(`ensures`, owner=const); `Const.body` is a block |
| Mode / ensures on `static` | `attrs vis publish? fnmode? static mut? NAME: T (= e ; \| ensures Spec block)` | as for const | `item.rs:1068-1113, 1572-1620` | `consts.rs:178` `exec static E: X = x();` | `Static.mode`, Clause(`ensures`, owner=static) |
| Trait / impl const modes | trait: `attrs publish? fnmode? const …`; impl: `attrs vis publish? fnmode? default? const … (ensures Spec block)?` | Trait consts take no `ensures` (code reading, `item.rs:2664-2700`) | `item.rs:2585-2620, 2664-2700, 2936-2990, 3024-3070` | code reading | as for const |
| Data mode on struct / enum | `attrs vis datamode? struct …` / `enum …`, with `datamode := ghost \| tracked \| exec` | A `union` cannot take a mode (`item.rs:2379`) | `verus.rs:79-85, 774-789`; `item.rs:145, 265, 2322-2360` | `modes.rs:847` `tracked struct Tok {`; `modes.rs:248` `ghost enum E {` | `Struct.mode` / `Enum.mode` |
| Data mode on field | named: `attrs vis datamode? ident : Type`; tuple: `attrs vis datamode? Type` | — | `data.rs:190, 328-370` | `adts.rs:734` `ghost a: nat,` | `Field.mode ∈ {default, ghost, tracked, exec}` |
| Nested Verus items in blocks | Recognised at statement start only for: `broadcast use`, `broadcast proof fn`, `spec fn`, `proof fn`, `spec const`, `exec const`, `ghost/tracked struct`, `ghost/tracked enum`, plus anything starting with `pub` | A non-`pub` `open spec fn`, `uninterp spec fn`, `axiom fn`, `exec fn`, `broadcast axiom fn`, `proof const`, or `exec static` at statement start is parsed as an **expression** (code reading) | `stmt.rs:226-275` | `nested_items.rs:96` `proof fn produce() -> tracked S {` (inside a block) | Item artifact scoped to the enclosing block/fn |
| `verus!` container | `verus! { Item* }` | Body is `Item*` parsed after `rejoin_tokens`. `verus!` blocks are transparent for paths | `source/builtin_macros/src/lib.rs:101-104`; `syntax.rs:5192-5204, 5473-5519` | every `verus_code!` test | Items enter the enclosing module |
| `verus_impl!` / `verus_trait_impl!` | `verus_impl! { ImplItem* }` | Used inside an `impl` block | `lib.rs:106-115`; `syntax.rs:5206-5218, 5521-5556` | code reading | Impl items of the enclosing impl |

### 4.B Function signature and its spec

| Construct | Syntax | Contexts / ordering | Defined at | Fixture | Symbol-table consequence |
|---|---|---|---|---|---|
| `SignatureSpec` (order) | `prover? with? atomic? requires? recommends? ensures? default_ensures? returns? decreases? opens_invariants? no_unwind?` | Placed **after** the return type and the `where` clause. The order is fixed: each element is tried once, in this order. The `where` clause stops at `atomically requires recommends ensures default_ensures returns decreases via when no_unwind opens_invariants` but **not** at `with` (`generics.rs:944-962`) | `verus.rs:296-310, 1402-1430` | `integer_ring.rs:11` `proof fn test(x: int, y: int, z:int, m:int) by(integer_ring)` | Each present element becomes a Clause with owner = fn |
| Prover | `by ( Ident )` | Signature: `integer_ring`, `bit_vector`, `nonlinear_arith` (guide). Placed after the return type (the guide places it before; see §6) | `verus.rs:138-143, 968-980`; consumed `syntax.rs:1473-1476` | `bitvector.rs:725` `proof fn test_only_32_2(a: usize) by(bit_vector)` | `Fn.prover` attribute |
| `requires` | `requires Spec` | Item context | `verus.rs:146-150, 999-1016` | `syntax_attr.rs:404-406` | Clause(requires) |
| `recommends … via` | `recommends Spec (via Expr)?` | Item context; the `via` expression is parsed without eager brace | `verus.rs:153-158, 1019-1033` | `recommends.rs:9` `recommends 0 <= i < 5,` (no fixture for `via` after `recommends`) | Clause(recommends) with a `via` part (path use) |
| `ensures` | `ensures (#![trigger …] \| #![auto] \| #![all_triggers])* Spec` | Item context. Leading inner trigger attributes on the **first** entry are hoisted to the group (`verus.rs:935-964, 1054-1064`) and applied as with_triggers to the first entry (`syntax.rs:1077-1107`) | `verus.rs:161-166` | `broadcast_forall.rs:673-675` `ensures #![trigger g(i)] g(i) == i,` | Clause(ensures) + group trigger attribute; the named return is bound in every entry (§4.B, *Named / mode return*) |
| `default_ensures` | `default_ensures Spec` | Parses everywhere, but VIR accepts it only on trait-method defaults (`vir/src/sst_to_air_func.rs:465-479`) | `verus.rs:169-173, 1077-1086` | `traits_extend_ensures.rs:444-445` **(Err)** | Clause(default_ensures), named return bound |
| `returns` | `returns Spec` | Item context | `verus.rs:176-180, 1089-1097` | `opaque_types.rs:419` `returns x` | Clause(returns) |
| `decreases … when … via` | `decreases Spec (when Expr)? (via Expr)?` | `when` comes before `via`. A tuple entry is an error (`syntax.rs:1218`) | `verus.rs:211-216, 1166-1189` | `proof_in_spec.rs:30` `spec fn f(i: int) -> int decreases i when i > 3 {`; `recursion.rs:1953-1954`; `user_defined_type_invariants.rs:256` `decreases i via dcby` | Clause(decreases) with parts `when`, `via` |
| `opens_invariants` | `opens_invariants InvSet ,?` with `InvSet := any \| none \| [ Expr,* ] \| any / [ Expr,* ] \| Expr` | The final alternative is an arbitrary expression (parsed without eager brace) | `verus.rs:219-275, 1207-1300` | `atomics.rs:353` `opens_invariants any`; `mutable_params.rs:194` `opens_invariants [x]`; `mutable_params.rs:775` `opens_invariants none`; `traits_dyn.rs:58` `opens_invariants if exists\|b: &Self\| #[trigger] b.f() == 2 {` | Clause(opens_invariants) with a set part |
| `no_unwind` | `no_unwind (when Expr)?` | — | `verus.rs:227-231, 1192-1204` | `std.rs:695`; `mutable_params.rs:208` `no_unwind when x != 1` | Clause(no_unwind) with an optional `when` |
| Fn-level `with` | `with FnArg,* (-> PatType,*)?` | Parsed in both forms (§4.H). The inputs end at `->` or at the next spec keyword. **Consumed only by the attribute form** (`syntax.rs:5897-5900`); `visit_fn` never reads `spec.with`, and `SignatureSpec::to_tokens` drops it (`verus.rs:2376-2389`). Inside `verus!` it is silently dropped (run 2026-12-16) | `verus.rs:288-293, 3144-3214` | `syntax_attr.rs:399-412` | Erased params and outputs (§4.H) |
| Atomic spec | `atomically ( Ident ) { (type Ident ,)? PermClause requires? ensures? (outer_mask InvSet ,?)? (inner_mask InvSet ,?)? } ,?` with `PermClause := ( (Ident : Type),* ) (-> ( (Ident : Type),* ))? ,?` | Second element of `SignatureSpec`, after `with`. Inner `requires`/`ensures` use Expr context | `verus.rs:641-721, 1958-2101`; consumed `syntax.rs:717-960` | `logatom.rs:77-81`; `examples/atomic_increment.rs:43-58` (`outer_mask any, inner_mask none`) | Clauses owned by the atomic spec. Bindings: the update ident (`atomic_update`) in the fn body; perm names (`old`, `new`, `perm`, `res`) in the atomic requires/ensures **and** in the fn `ensures` (`syntax.rs:1123-1145`). A generated **artifact**: predicate type `type Ident` or `<FnPascal>AtomicUpdatePredicate` (`syntax.rs:763-769`) |
| Named / mode return | `-> ( tracked? Pat : Type )` \| `-> tracked? Type` | The pattern form is detected by `( tracked?/ghost? Ident :` or `( (…) :` lookahead. A `ghost` named return passes the lookahead but the parse then fails (run 2026-12-16), and `(tracked : T)` without a name is rejected (run 2026-12-18). Inside `spec_fn` types a name or `tracked` is an error (`syntax.rs:5022-5046`) | `ty.rs:277, 828-893` | `modes.rs:894` `-> (tracked out: B<Tracked<Tok>>)`; `nested_items.rs:96` `-> tracked S`; `prophecy.rs:596` `-> (tracked t: !)` | Binding (return pattern) in ensures/default_ensures entries only; `Fn.ret.tracked` |
| `tracked` param | `tracked? (Receiver \| Pat : Type)` | Parameters take only `tracked`; there is no `ghost` param keyword. `tracked` is also accepted before a receiver | `item.rs:886-891, 1799-1856` | `assert_forall_by.rs:55` `proof fn consume(tracked x: bool) {` | Param binding with mode `tracked` |
| `Ghost(x)` / `Tracked(x)` param pattern | `Ghost(ident) : Ghost<T>` / `Tracked(ident) : Tracked<T>` | Ordinary Rust tuple-struct patterns; verus! unwraps them | `syntax.rs:544-588` | `modes.rs:1148` `fn test1(Ghost(g): Ghost<int>, Tracked(t): Tracked<S>)` | Param binding `g`/`t` with mode ghost/tracked (the real param is renamed `verus_tmp_g`) |
| Spec-list grammar (`Spec`) | `Spec := ( #![attr]* Expr ),*` | Each entry: inner attributes, then `Expr::parse_without_eager_brace`. The list stops at `,`-less end, `{`, `;`, or a spec keyword (`invariant_except_break invariant invariant_ensures ensures default_ensures returns decreases via when no_unwind opens_invariants outer_mask inner_mask`). **Item context** also accepts a bare `{ … }` entry when followed by `,`. **Expr context** requires `({ … })` | `verus.rs:8-19, 132-135, 838-929` | `real.rs:51` multi-line `ensures` | One clause entry per `Expr`, with span |
| Per-entry attributes | `#![verifier::proof_note("…")]`, `#![verifier::custom_err("…")]` (inner, at entry start) or outer `#[…]` on the expr | An inner attribute elsewhere in the entry is rejected (runs 2026-12-18) | `syntax.rs:207-228, 4448-4463` | `output_json.rs:39` `#![verifier::proof_note("Property 732")]`; `output_json.rs:117` | Attribute of the clause entry |
| Struct-literal restriction in clause heads | `requires x == Foo { a: 5 }` is rejected; it needs parentheses | Better diagnostics only | `expr.rs:2189-2242` | code reading | none |

### 4.C Closures and function-value types

| Construct | Syntax | Contexts / ordering | Defined at | Fixture | Symbol-table consequence |
|---|---|---|---|---|---|
| Closure contract | `\|ClosureArg,*\| ret? requires? ensures? Block` | When `->`, `requires`, or `ensures` follows the params, the body **must** be a block. `requires`/`ensures` use Expr context. Inner attributes after the block are parsed (`expr.rs:2863`). Spec (ghost) closures and quantifiers may **not** have requires/ensures (`syntax.rs:3681`, `2676`) | `expr.rs:399-410, 2826-2895` | `exec_closures.rs:14-19` `let f = \|y: u64\| -> (z: u64) requires y == 2 ensures z == 2 { y };`; `exec_closures.rs:1047` `move \|j: u64\| requires j == 20 \|\| j == i { j }` | Clauses(owner=closure); params are closure-scope bindings; the named return `z` is bound in closure ensures |
| Closure arg mode | `ClosureArg := tracked? Pat (: Type)?` | In ghost code (proof code, a spec function) only a `proof_fn` closure takes `tracked`: the macro rewrites it there and in exec code, and rustc rejects the word elsewhere (runs 2026-12-18) | `verus.rs:437-441`; `expr.rs:2946-2952` | `mut_refs_closures.rs:818` `proof_fn \|tracked y: T, z: G\| {` | Binding with mode tracked |
| `proof_fn` closure | `move? proof_fn ([Opt,*])? \|args\| ret? requires? ensures? body` with `Opt := Once \| Mut \| ReqEns<Type> \| Copy \| Send \| Sync` | Allowed only in proof mode (`syntax.rs:3690`). `ReqEns` excludes requires/ensures. `-> tracked T` is allowed only here | `expr.rs:2003, 2832-2838`; `syntax.rs:457-496, 3692-3830` | `mut_refs_closures.rs:462` `let tracked x = proof_fn[Once] \|\| {`; `mut_refs_closures.rs:496` `move proof_fn \|\| {` | Closure artifact flagged proof_fn and its options |
| `spec_fn` type | `spec_fn ( BareFnArg,* ) (-> Type)?` | No `for<'a>`, `tracked`, or return name (`ty.rs:517-527`; `syntax.rs:5022-5046`) | `verus.rs:460-467, 3035-3065`; `ty.rs:77, 517` | `closures.rs:14` `proof fn takefun(f: spec_fn(u32, u64) -> bool) -> (b: bool)` | Type text |
| `FnSpec` type (deprecated) | `FnSpec ( … ) (-> Type)?` | Warning "FnSpec is deprecated - use spec_fn instead" | `token.rs` `"FnSpec"`; `syntax.rs:5005-5016` | none in tests (code reading) | Type text |
| `proof_fn` type | `proof_fn (<'a? ,? T?>)? ([Opt,*])? ( (tracked? BareFnArg),* ) (-> tracked? Type)?` | Generics may be only `<'a>`, `<T>`, or `<'a, T>`. A type generic and `[…]` options are mutually exclusive. No return name (`syntax.rs:5053-5100`) | `verus.rs:444-455, 473-481, 3067-3107`; `ty.rs:528-538` | `proof_closures.rs:416` `proof fn f1<T: ProofFn>(tracked t: proof_fn<T>(u64) -> u64)` | Type text |
| `Ghost<T>` / `Tracked<T>` | ordinary generic types | No new syntax | — | `modes.rs:1148` | Type text |
| `Ghost(e)` / `Tracked(e)` expressions | ordinary calls; verus! treats the argument as ghost code | Turbofish allowed: `Ghost::<int>(e)` | `syntax.rs:3575-3640` | `adts.rs:530` `let s1 = S { a: 10, b: Ghost(20) };` | None (expression) |

### 4.D Loops (macro form) and atomic call blocks

| Construct | Syntax | Contexts / ordering | Defined at | Fixture | Symbol-table consequence |
|---|---|---|---|---|---|
| `while` specs | `label? while Cond invariant_except_break? invariant? invariant_ensures? ensures? decreases? Block` | Fixed order. Expr context, so a brace entry needs `({…})`. `invariant_ensures` is deprecated (warning `syntax.rs:3992`). Loop `ensures` take no group trigger attributes (`syntax.rs:4024`). Loop `decreases` take no `when`/`via` | `expr.rs:740-747, 2955-2984`; `syntax.rs:4704-4721, 3975-4048` | `loops.rs:10-13` `while i < 10 invariant i <= 10 decreases 10 - i {` | Clauses(owner=loop) |
| `loop` specs | `label? loop invariant_except_break? invariant? invariant_ensures? ensures? decreases? Block` | as for `while` | `expr.rs:541-548, 2595-2622` | `loops.rs:300-302` `loop invariant a > 0 {`; `mut_refs_time_travel.rs:1181` `invariant_except_break a == 0 \|\| true,` | Clauses(owner=loop) |
| `for` specs and iterator name | `label? for Pat in (Ident :)? Expr invariant_except_break? invariant? ensures? decreases? Block` | **No** `invariant_ensures`. The iterator name is `Ident :` placed **before** the iterable expression (`peek2(:) && !peek3(:)`) | `expr.rs:453-461, 2550-2590`; desugar `syntax.rs:4050-4366` | `btree.rs:665-668` `for k in iter: m_keys invariant g_keys == iter.seq(), …` | Clauses(owner=loop). Bindings: the loop pattern, bound by a generated `let pat = peek(…)` in each `invariant`, `invariant_except_break`, and `decreases` entry and in the body, **not** in `ensures` (`syntax.rs:4215-4259, 4281-4286, 4310`); the iterator name (ghost), visible in invariant/invariant_except_break/ensures/decreases/body |
| Call-site `atomically` | `Call ( label? atomically loop? \| Ident ,? \| ReturnPat invariant_except_break? invariant? ensures? Block )` with `ReturnPat := -> ( Pat (: Type)? ) \| -> Type \| ε` | Follows any call or method-call argument list. The `Option` is triggered by `atomically` **or by a lifetime** (`verus.rs:1949`). Loop clauses only count with `loop`; otherwise they are an error (`syntax.rs:3903-3918`) | `verus.rs:641-655, 1927-1955`; `expr.rs:376, 584, 1804, 1861, 1918, 1954`; `syntax.rs:3833-3973` | `logatom.rs:89` `generic_atomic(5u8) atomically \|update\| {`; `logatom.rs:390` `atomic_function() atomically loop \|update\| {` | Bindings: `update` (the update-fn binder) and the ReturnPat pattern (spec) in the block. Clauses(owner=atomic-call loop) |

### 4.E Statements and expressions

| Construct | Syntax | Contexts / ordering | Defined at | Fixture | Symbol-table consequence |
|---|---|---|---|---|---|
| `let ghost` / `let tracked` | `let (tracked \| ghost)? Pat (: Type)? (= Expr (else Block)?)? ;` | `tracked` and `ghost` together is an error. `let ghost mut x` is allowed (pattern `mut x`) | `stmt.rs:48-49, 299-353` | `std.rs:436` `let ghost g1 = c1@ == v1@;`; `consts.rs:235` `let tracked x = E;` | Local binding with mode ghost/tracked in the enclosing block |
| Exec `let` with `Ghost(x)`/`Tracked(x)` | `let (…, Tracked(x), Ghost(y), …) = e;` | — | `syntax.rs:1741-1840, 1626-1700` | `modes.rs:1326` `let Tracked(x) = t;`; `modes.rs:1119` `let Ghost(i) = g;` | Bindings `x` (tracked), `y` (ghost) in the enclosing block |
| `proof` block | `proof Block` (expression or statement head; `proof` followed by `{`) | Also valid inside ghost code (`proof_in_spec`) | `op.rs:89`; `expr.rs:1318-1328, 1722`; `syntax.rs:3641-3660` | `consts.rs:106` `proof { let x = E; }` | New block scope (ghost) |
| `assert` | `assert ( Expr )` \| `assert ( Expr ) by ( Ident )` \| `assert ( Expr ) by ( ( Ident ) )? requires? Block?` | `assert` followed by `!` stays a macro call. After `by`, a prover or a block is required. Provers: `compute`, `compute_only` (no body, no requires), `bit_vector`, `nonlinear_arith` (optional `requires`, optional body). `requires` without a prover is an error (`syntax.rs:3433`) | `verus.rs:335-346, 1480-1541`; `expr.rs:1358, 2045`; `syntax.rs:3346-3446` | `assert_forall_by.rs:14` `assert(f1(3) > 3) by {`; `proof_in_spec.rs:47-48` `assert(i >> 1 < i) by(bit_vector) requires i != 0;`; `layout.rs:83` `by(compute)`; `std.rs:1888` `by(compute_only)`; `triggers.rs:211` `by(nonlinear_arith)` | Expression; a `requires` becomes Clause(owner=assertion); the body is a block scope |
| `assert forall` | `assert forall \| (Pat (: Type)?),* \| #![attr]* Expr (implies Expr)? by Block` | `by Block` is mandatory. Inner trigger attributes follow `\|…\|` | `verus.rs:349-361, 1544-1595`; `syntax.rs:3448-3501` | `assert_forall_by.rs:155` `assert forall\|x: int\| 0 <= x implies 1 <= f1(x) by {`; `quantifiers.rs:251` `assert forall \|k:int\| #![auto] …` | Binders scoped over expr, implies-expr, and by-block; trigger attribute |
| `assume` | `assume ( Expr )` | — | `verus.rs:364-370, 1460-1477`; `expr.rs:1354, 2041` | `adts.rs:424` `assume(m->0 == 4);` | Expression |
| `reveal` / `reveal_with_fuel` / `hide` | `reveal ( ExprPath ,? )` \| `reveal_with_fuel ( ExprPath , Expr ,? )` \| `hide ( ExprPath ,? )` | `Self::…` paths are an error (`syntax.rs:3539`) | `verus.rs:373-382, 1598-1641`; `expr.rs:1360-1365, 2047-2052` | `consts.rs:424` `reveal(f);`; `summer_school.rs:784` `reveal_with_fuel(fibo, 2);`; `regression.rs:289` `hide(is_true);` | Path **use** of a fn |
| `broadcast use` (statement) | as in the item form, as a statement | Inside fn bodies and proof blocks | `stmt.rs:263`; `syntax.rs:1871-1898` | `broadcast_forall.rs:18` `broadcast use p;` | Path uses, scoped to the block |
| `&&&` / `\|\|\|` bullets | `{ (&&& Expr)+ }` / `{ (\|\|\| Expr)+ }` | **Only at the start of a block-statement expression** (`stmt.rs:363` → `expr.rs:1312-1316`). Elsewhere: "leading &&& must be inside a block {...}" (`verus.rs:2908-2919`). Each `&&&` entry may be `e matches P (&&& …)` | `verus.rs:484-509, 2983-3033` | `adts.rs:1326-1327` `&&& t is That ==> t->v == 3`; `exec_spec_verified.rs:145-147` `\|\|\| x < y` | Expression |
| Implication / equivalence | `e ==> e`, `e <== e`, `e <==> e` | Precedence and associativity: §5 | `op.rs:62-72, 105-123`; `precedence.rs:24-30, 243-274` | `adts.rs:450` `ensures res <==> …`; `integers.rs:317` `… <== a > b` | Expression |
| Extended equality | `===`, `!==`, `=~=`, `!~=`, `=~~=`, `!~~=` | Compare level | `op.rs:62-72`; `precedence.rs:100-105` | `byte_string.rs:105` `assert(X === Y);`; `std.rs:398` `assert(w@ =~= v@);`; `regression.rs:956` `assert(false !~= true);`; `std.rs:474` `=~~=`; no `!==`/`!~~=` fixture | Expression |
| Chained comparison | `e (<\|<=\|>\|>=\|==) e (<\|<=\|>\|>=\|==) e …` | verus_syn removed upstream's "comparison operators cannot be chained" error (the check at upstream syn 2.0.119 `expr.rs:1340, 1408` is absent from verus_syn `parse_expr`, `expr.rs:1420-1460`). Chains of `<` `<=` `>` `>=` `==` get chained semantics (`syntax.rs:2550-2630`). Other compare operators associate left as booleans | as cited | `recommends.rs:9` `recommends 0 <= i < 5,` | Expression |
| `is` / `isnt` | `e is Ident`, `e isnt Ident` (`!is` per §3) | The right side is a **single unqualified identifier**: `::` or `(` after it is an error (`expr.rs:1488-1514`) | `verus.rs:512-527` | `adts.rs:1066` `assert(t is This)`; `adts.rs:1116`; `exec_spec_verified.rs:2030` | Expression (variant name is a use) |
| `has` / `hasnt` | `e has UnaryExpr`, `e hasnt UnaryExpr` (`!has`) | The right side is a **unary** expression, so `s has x + 1` is `(s has x) + 1` | `verus.rs:530-545`; `expr.rs:1515-1532` | `adts.rs:1200-1201` `assert(foo has 7); assert(foo !has 45);` | Expression |
| `matches` | `e matches Pat ((==> \| &&) Expr)?`; inside a `&&&` bullet: `e matches Pat (&&& …)` | The `==>` right side extends while precedence ≥ Imply; the `&&` right side while ≥ And. A `&&&` right side is allowed only inside a bullet, otherwise an error (`verus.rs:2931-2943`) | `verus.rs:548-605, 2922-2980`; `expr.rs:1533-1534`; `syntax.rs:2923-2950` | `adts.rs:1446` `&&& t matches S::That { v: a } ==> a == 3` | Pattern bindings scoped **only** to the right side (desugars to `if let`) |
| View `@` | `PostfixExpr @` | Postfix trailer. As an assignment target (`x@ = …`) it becomes `borrow_mut` | `verus.rs:429-434`; `expr.rs:1894-1899`; `syntax.rs:2871-2888` | `std.rs:398` | Expression |
| Arrow field | `e -> Ident` / `e -> LitInt` | Postfix trailer | `verus.rs:608-614`; `expr.rs:1806-1814`; `syntax.rs:2952-2958` | `adts.rs:414` `requires(m->0 == 4);` | Expression (member use) |
| `final(e)` | `final ( Expr )` | Atom | `verus.rs:617-623, 2104-2118`; `expr.rs:2068` | `syntax_attr.rs:408` `*final(y) == x,` | Expression |
| `old(e)` | **ordinary call** `old(e)` | No new syntax: `verus_builtin::old` (`builtin/src/lib.rs:281`) | — | `syntax_attr.rs:406` `*old(y) < 100,` | Call expression |
| `int`/`nat` casts | `e as int`, `e as nat` | Allowed only in ghost code (error in exec, `syntax.rs:3245-3250`) | `syntax.rs:3218-3255` | `consts.rs:29` `C as int` | Expression |

### 4.F Quantifiers and triggers

| Construct | Syntax | Contexts / ordering | Defined at | Fixture | Symbol-table consequence |
|---|---|---|---|---|---|
| `forall` / `exists` | `(forall \| exists) \|ClosureArg,*\| #![attr]* Expr` | Prefix unary operator applied to a closure (`expr.rs:1723-1729, 2701-2718`). `forall(…)` with parentheses is an error (`syntax.rs:2640-2655`). No requires/ensures | `op.rs:90-92, 195-202`; `syntax.rs:2637-2734` | `exec_spec_verified.rs:1602` `forall \|i: usize\| #![trigger a[i as int]] 0 <= i < a.len() ==>`; `quantifiers.rs:14` `exists\|i: nat\| …` | Binders scoped to the body; trigger attributes |
| `choose` | `choose \|x: T\| e` or `choose \|x: T, y: U\| e` (tuple) | as above | `syntax.rs:2735-2750` | `choose.rs:143` `choose\|i: int, j: int\| f(i, j)` | Binders scoped to the body |
| Outer `#[trigger]` | `#[trigger] Expr` | **No arguments.** `#[trigger(n)]` is turned into `verifier::invalid_trigger_attribute` (`syntax.rs:4600-4610`). verus_syn parses `trigger` attributes specially (`attr.rs:727-760`) | as cited | `quantifiers.rs:145` `#[trigger] tr2(i as int)` | Trigger marker on a sub-expression of the enclosing quantifier |
| Inner `#![trigger …]` | `#![trigger Expr,*]` (no brackets around the list); several attributes = several trigger groups | After quantifier binders, after `assert forall \|…\|`, and at the start of fn `ensures` (group) | `syntax.rs:4368-4434, 4667-4700` | `closures.rs:169` `#![trigger p(0nat), q(0nat)]` | Trigger group on the quantifier / clause |
| `#![auto]`, `#![all_triggers]` | no arguments | same positions | `syntax.rs:4392-4397` | `quantifiers.rs:251`; `triggers.rs:377` | Attribute of the quantifier |
| Ensures-group triggers | `ensures #![trigger …] e, …` | **Function** ensures only. Closure and loop ensures reject them ("outer attributes only allowed on function's ensures", `syntax.rs:3769, 4024`). This applies to every fn, not only broadcast fns | `verus.rs:935-964, 1058`; `syntax.rs:1077-1107` | `broadcast_forall.rs:673-675` | Group attribute on Clause(ensures) |

### 4.G Patterns

| Construct | Syntax | Contexts / ordering | Defined at | Fixture | Symbol-table consequence |
|---|---|---|---|---|---|
| Pattern grammar | **unchanged** from syn 2.0.117 (`pat.rs` diff is only refactoring) | — | `pat.rs` | — | — |
| `Ghost(x)` / `Tracked(x)` destructuring | Rust tuple-struct patterns with verus! meaning | params, `let`, `with` outputs, `=>` outputs in attribute form | `syntax.rs:1626-1700` | `modes.rs:1148` | mode-tagged bindings |
| Return pattern | `-> ((a, b): (T, U))`, `-> (r: T)` | §4.B | `ty.rs:828-871` | `modes.rs:894` | ensures-scoped binding(s) |

### 4.H Attribute form (`#[verus_spec]` and friends)

The decorated owner is parsed with **upstream `syn`**, not `verus_syn` (`attr_rewrite.rs:38-41, 78-107`).
Verus syntax is therefore legal only inside the attribute token tree and inside `proof!` /
`proof_decl!` / `proof_with!`. Function bodies are plain Rust. Attribute-form fns have no mode
keyword (they are exec); a `const fn` gets an unerased proxy (`attr_rewrite.rs:1206-1229`).

| Construct | Syntax | Contexts / ordering | Defined at | Fixture | Symbol-table consequence |
|---|---|---|---|---|---|
| Owner dispatch | `#[verus_spec(…)]` on: ItemFn (incl. impl methods and trait default methods) · bodiless TraitItemFn · `loop` · `for` · `while` · closure · `let` statement · `const` · `static` · any other expression | Tried in that order; failure gives "Misuse of #[verus_spec]". A trailing `,` after the owner is dropped. Multiple `#[verus_spec]` is an error; `#[verus_verify]` after `#[verus_spec]` is an error (`attr_rewrite.rs:357-400`) | `attr_rewrite.rs:78-107, 542-584`; `attr_block_trait.rs` `AnyFnOrLoop` | `syntax_attr.rs:26` bare `#[verus_spec]` | Attribute of owner; source form = attribute |
| Fn: `SignatureSpecAttr` | `( Pat (: Type)? => )? SignatureSpec` | The return-pattern prefix is detected by `peek2(=>)` or `peek2(:) && peek4(=>)`, so a typed return `r: T =>` works only when `T` is a **single token tree** (`u64`, `()`, `(A, B)`; not `Vec<u8>`), code reading (`verus.rs:1435-1452`). `ret_pat` is ignored when the fn has no return type (`syntax.rs:5901-5904`). A return identifier equal to a param name is an error (`check_return_idents`, `syntax.rs:6472-6500`) | `verus.rs:328-332, 1433-1457`; `syntax.rs:5887-5950` | `syntax_attr.rs:10` `#[verus_spec(r => ensures r == s)]`; `syntax_attr.rs:864` `#[verus_spec(z: u64 =>`; `syntax_attr.rs:911` `#[verus_spec(ret: () =>` | Clauses(owner=fn, form=attribute); `r` bound in ensures entries |
| Fn-level `with` | `with FnArg,* (-> (Pat : Type),*)?` inside the attribute | Rejected on closures (`attr_rewrite.rs:859`) and bodiless trait methods (`attr_rewrite.rs:914`). Inputs are appended to the parameters (`Tracked(y): Tracked<&mut int>` is unwrapped to `y`). Outputs extend the return type to a tuple. The verified fn is renamed `_VERUS_VERIFIED_<name>` and an unverified stub keeps the original name (`attr_rewrite.rs:1231-1290`) | `syntax.rs:5673-5726`; `attr_rewrite.rs:773-787` | `syntax_attr.rs:399-412` `with Tracked(y): Tracked<&mut int>, Ghost(w): Ghost<u32>, -> z: Ghost<u32>` | Erased **param-like** bindings `y`, `w` (fn scope: body and specs); erased **outputs** `z` bound only in ensures entries |
| `by(prover)` / `atomically` in attribute form | parsed by `SignatureSpec` | Not consumed: `sig_specs_attr` never reads `spec.prover`, and `take_sig_specs` `debug_assert!`s that there is no atomic spec (`syntax.rs:987`). Both are ignored without an error (run 2026-12-16) | as cited | none | — |
| Closure owner | `#[verus_spec((Pat (: Type)? =>)? requires? ensures? …)] \|args\| body` | A return type is required (`-> T` on the closure or `r: T =>`) (`attr_rewrite.rs:861-872`) | `attr_rewrite.rs:854-898` | `syntax_attr.rs:864-868`; `exec_closures.rs:2208-2211` | Clauses(owner=closure, attribute form) |
| Loop owners: `LoopSpec` | `( Ident => )? invariant? invariant_except_break? ensures? decreases?` | **Order differs from the macro form**: `invariant` comes **before** `invariant_except_break`; no `invariant_ensures`. Iterator naming is `it =>` (the macro form uses `in it: e`). On `while`/`loop` the iterator name is silently discarded (`syntax.rs:5952-5984`). Expr context | `verus.rs:3109-3141`; `attr_rewrite.rs:932-955` (for: 932, loop: 936, while: 945); `syntax.rs:5952-6039` | `syntax_attr.rs:42-46` (while); `syntax_attr.rs:61-65` `invariant i <= 10, invariant_except_break i <= 9, ensures i == 10, ret == 10` (loop); `syntax_attr.rs:114-117` `#[verus_spec(iter => invariant …)]` (for) | Clauses(owner=loop, attribute form); iterator binding for `for` |
| `const` / `static` owner | `#[verus_spec(ensures …)] const C: T = e;` | Parsed as `SignatureSpecAttr`, but **only `ensures` is used**; other clauses are silently dropped (code reading, `attr_rewrite.rs:638-700`). With `ensures` the mode becomes `exec` | as cited | `consts.rs:572-573` **(Err)**: that test is inside `verus_code!`; no passing fixture | Clause(ensures, owner=const/static, attribute form) |
| Call / expression owner: `WithSpecOnExpr` | `with ( Expr \| Ident : Expr ),* (=> Pat)? (\|= Pat)?` | `=>` and `\|=` each take **one pattern** (`Pat::parse_single`), not an arbitrary expression (`verus.rs:3248-3261`); the `\|=` value is re-emitted as an expression. `name: expr` items (erased struct fields) cannot be mixed with inputs or `=>` outputs (`verus.rs:3262-3268`) and need the shape `name: Tracked(..)\|Ghost(..)` on a struct-literal owner (`attr_rewrite.rs:1072-1114`). Inputs/outputs need a call, method call, or `call?` owner (`attr_rewrite.rs:1117-1152`) | `verus.rs:278-285, 3217-3277` | `syntax_attr.rs:425` `{#[verus_spec(with Tracked(&mut y), Ghost(0) => _)] test_mut_tracked(1);};`; `syntax_attr.rs:429` (in an `if` condition); `syntax_attr.rs:416` `#[verus_spec(with \|= Ghost(x))] x` | Expression owner: `=>` outputs **assign** previously declared vars (uses, not declarations; `x_declares` discarded, `attr_rewrite.rs:1031-1045`); `\|=` adds no binding |
| `let` owner | `#[verus_spec(with …)] let P = init;` | Must have an initializer, otherwise an error (`attr_rewrite.rs:1036-1039`) | `attr_rewrite.rs:1015-1050` | `syntax_attr.rs:433-434` `#[verus_spec(with Tracked(&mut y), Ghost(0) => Ghost(z))] let _ = test_mut_tracked(1);` | **Declarations** inserted before the local, for each `Tracked(x)`/`Ghost(x)` sub-pattern of the `=>` pattern only (bare identifiers and `_` declare nothing, `syntax.rs:1626-1700`); scope = enclosing block |
| `proof!` | `proof! { Stmt* }` | Body parsed by verus_syn as a `Block` in ghost mode (`syntax.rs:6045-6069`). Expands to nothing outside verification | `lib.rs:368-377`; `attr_rewrite.rs:957-972` | `syntax_attr.rs:30` `proof! { assert(result == 20); }` | Block scope; bindings stay inside |
| `proof_decl!` | `proof_decl! { Stmt* }` | Top-level `let ghost`/`let tracked` (with or without init) are emitted in place, into the **surrounding** scope. An unannotated `let` is an error ("Exec local is not allowed in proof_decl", `syntax.rs:5617`). Macro statements are kept. Every other statement (expressions, assignments, `if`, items) is wrapped in its own `proof { … }` | `syntax.rs:5593-5653`; `lib.rs:375-388` | `syntax_attr.rs:353-361`; `syntax_attr.rs:390-394` **(Err)** | ghost/tracked bindings in the **enclosing** block |
| `proof_with!` | `proof_with! { WithSpecOnExpr-body }` (written without `with`) | Must be a **statement macro**. Its owner is the **next** statement: an initialized `let` (rewritten to the local-owner case) or an expression statement, with or without `;`, including a block tail (rewritten to the expression-owner case). Anything else panics: "Expected a function call or struct constructor after proof_with! macro" (`attr_rewrite.rs:292-322`). Outside a `#[verus_spec]` fn it expands to nothing (`lib.rs:358-366`). Two consecutive `proof_with!` are rejected ("custom attribute panicked"; run 2026-12-16), as is any statement after `proof_with!` that is neither an initialized `let` nor an expression statement | `attr_rewrite.rs:259-323` | `syntax_attr.rs:575` `proof_with!{\|= Ghost(x)}`; `syntax_attr.rs:586` `proof_with!{Tracked(&mut y), Ghost(0) => Ghost(z)} test_mut_tracked(1)`; `syntax_attr.rs:615-616` (`f()?`); `syntax_attr.rs:623-633` **(Err)** (`proof_with!{Ghost(y)}` before the tail `x`) | As for the owner it attaches to |
| `#[verus_verify(…)]` | `#[verus_verify]` or `#[verus_verify(Meta,*)]` with `Meta ∈ {external, external_body, external_type_specification, rlimit(n), spinoff_prover, external_derive, ext_equal, reject_recursive_types, reject_recursive_types_in_ground_variants, accept_recursive_types, dual_spec, dual_spec(name), open, closed, opaque}` | `external*` cannot be combined with `rlimit`/`spinoff_prover`/…. `open`/`closed`/`opaque` require `dual_spec`. On an `impl` it injects `#[verus_spec]` into each method and const | `attr_rewrite.rs:109-215, 482-510` | `syntax_attr.rs:282` `#[verus_verify(rlimit(2))]`; `syntax_attr.rs:297` `#[verus_verify(external_body)]`; `syntax_attr.rs:637` `#[verus_verify(dual_spec(spec_f))]`; `syntax_attr.rs:336` **(Err)** | Attributes of owner. `dual_spec` **generates** a spec fn artifact (`_VERUS_SPEC_<name>` or the given name) (`attr_rewrite.rs:151-176`) |
| `cfg_attr`-gated `verus_spec` | `#[cfg_attr(pred, …, verus_spec(…), …)]` | Recognised so that an empty `#[verus_spec]` is not added twice | `attr_rewrite.rs:422-466` | code reading | Attribute of owner (conditional) |

### 4.I Attributes with Verus meaning (both forms)

| Construct | Syntax | Defined at | Fixture | Symbol-table consequence |
|---|---|---|---|---|
| `#[verifier::name]` / `#[verifier::name(args)]` | standard path attribute | Rust (`register_tool`) | `broadcast_forall.rs:8` `#[verifier::opaque]` | Attribute of owner |
| Legacy `#[verifier(name)]` / `#[verifier(name(args))]` | exactly one meta. It is rewritten to `#[verifier::name…]`; anything else becomes `verifier::invalid_attribute` | `syntax.rs:4615-4664` | code reading | Attribute of owner |
| `#[via_fn]` | no arguments → `verus::internal(via)` | `syntax.rs:4612-4614` | `recursion.rs:1947` | Attribute of owner (fn) |
| `#[verus::internal(...)]` | internal; produced by expansion | — | — | ignore / opaque |

### 4.J Other syntax containers (macros whose token trees hold Verus syntax)

`verus_syn` keeps every macro invocation as a token tree. These containers re-parse their contents as
Verus syntax. Unless stated, their inner grammar is listed here but not inventoried production by
production; `atomic_with_ghost!` and `struct_with_invariants!` are inventoried in full (the
requirements parse them).

| Container | Inner grammar (short) | Defined at | Symbol-table consequence |
|---|---|---|---|
| `calc! { (R) e0; ((R))? { proof } e1; … }` with `R ∈ {==, <, <=, >, >=, ==>, <==>}` | Each step's relation must be compatible with the top relation | `vstd/calc_macro.rs:50-53`; `builtin_macros/src/calc_macro.rs:20-140` | Expression; proof blocks are scopes |
| `seq![…]`, `set![…]`, `map![k => v, …]`, `imap!`, `iset!` | `MacroElement := , \| ; \| => \| : \| mut \| @ \| Expr` sequence, visited as ghost | `vstd/seq.rs:1944`, `set.rs:614`, `map.rs:367`; `syntax.rs:5220-5300, 6071-6101` | Expression |
| `assert_by_contradiction!`, `assert_seqs_equal!`, `assert_sets_equal!`, `assert_maps_equal!`, `assert_multisets_equal!`, `assert_imaps_equal!`, `assert_isets_equal!` | as above (`verus_proof_macro_exprs`) | `vstd/pervasive.rs:227`, `seq_lib.rs:3851`, `set_lib.rs:1410`, `map.rs:429` | Expression |
| `open_atomic_invariant!`, `open_local_invariant!`, `open_atomic_update!`, `try_open_atomic_update!`, `peek_atomic_update!` (renamed `…_in_proof` inside ghost code, `syntax.rs:1842-1864`) | `(inv_expr => pat => { block })`-style element lists (`verus_exec_inv_macro_exprs`, `verus_*_open_au_macro_exprs`) | `vstd/invariant.rs:446-640`, `vstd/atomic.rs:1000-1090`; `syntax.rs:6103-6146` | The name or pattern binds inside the block only: `inv => x => { … }` with a plain name `x` (no `mut`, no pattern, not `_`), bound as `let (guard, mut x)` (`vstd/invariant.rs:471`). The credit: the plain names prepend their own (`create_open_invariant_credit() => …`, `invariant.rs:446-456, 597-607`), so in exec code a credit given by the caller is rejected; in ghost code they become `…_in_proof` (`syntax.rs:1842-1864`), which takes the caller's, so there one is required (`credit => inv => x => { … }`), as it is for the `_in_proof` names everywhere. `au, p => { … }` with a pattern without top-level alternatives that is also an expression (no `ref`, no `@`) (runs 2026-12-17 and 2026-12-18) |
| `atomic_with_ghost!( Expr => Op ( Expr,* ) ; (update Ident -> Ident ;)? (returning Ident ;)? ghost? Ident => Block )` | Fixed order: atomic expression, `=>`, operation with its operands, then optional `update prev -> next;`, optional `returning ret;`, and `g => { … }`. The `ghost` keyword is effectively optional at the pin: `let _ = keyword(input, "ghost")` (`atomic_ghost.rs:72`) discards the error and does not advance, so `g => { … }` alone also parses. `Op` is one of `load` (0 operands), `store`, `swap`, `fetch_add`, `fetch_add_wrapping`, `fetch_sub`, `fetch_sub_wrapping`, `fetch_or`, `fetch_and`, `fetch_xor`, `fetch_nand`, `fetch_max`, `fetch_min` (1), `compare_exchange`, `compare_exchange_weak` (2), `no_op` (0); a wrong name or operand count is an error. The vstd `macro_rules!` front (`vstd/atomic_ghost.rs:328-336`) forwards to `atomic_with_ghost_helper!`, which parses with `verus_syn` | `builtin_macros/src/atomic_ghost.rs:35-78` (grammar), `:80-120` (ops); fixtures `examples/basic_lock2.rs:50-54` (no `update`), `examples/atomics.rs:33-44` (`update prev -> next;`) | Expression owned by the enclosing statement. Bindings: `prev`, `next`, `ret`, and the tracked ghost `g`, all scoped to the `ghost` block; the block is proof code |
| `struct_with_invariants! { ItemStruct Attr* Vis Signature { InvDecl* } }` with `InvDecl := invariant on? Ident (with ( Ident,* ))? (forall \| (Pat : Type),* \|)? (where ( Expr ))? (specifically ( Expr ))? is? ( FnArg,* ) Block \| predicate Block` (`on` and `is` are effectively optional at the pin: `let _ = keyword(…)` at `struct_decl_inv.rs:163, 205` discards the error without advancing) | The struct must have named fields; field types may use `_` placeholders filled in by the macro. The well-formedness function follows the struct: a `spec` fn whose first parameter is `self` (`check_wf_sig`), with a braced body of invariant declarations instead of an expression. Each `invariant on f` names a field; `with (…)` lists the fields it depends on (dependencies must be acyclic); the optional clauses come in the order shown | `builtin_macros/src/struct_decl_inv.rs:105-262` (grammar), `:263-279` (wf checks); fixtures `rust_verify_test/tests/struct_with_invariants.rs:16-27, 38-48` | A `Struct` item and its wf `Fn` (source declarations), plus derived artifacts: per-field type aliases, per-invariant predicate types, and the generated wf body (`Derived`, §5.5). Bindings: the `forall` binders scope over `where`, `specifically`, and the predicate block; the `is (…)` params scope over the predicate block; the `with (…)` names, besides naming the dependent fields, are also bound in the predicate block (with the `forall` binders, as one pattern: `struct_decl_inv.rs:678-683`, bound at `:759-762`, `:778-780`). Restriction: an `is (…)` parameter is not named `ghost` or `tracked` (run 2026-12-18); every `forall` binder and every `is (…)` parameter must be a bare identifier pattern (no `ref`, `mut`, or subpattern; `is` parameters typed `FnArg`s only), and the `with`, `forall`, and `is` names are pairwise distinct (`check_dupe_param_names`, `:312-364`); the grammar column's `Pat`/`FnArg` is that restricted form |
| `state_machine!`, `tokenized_state_machine!`, `case_on_next!`, `case_on_init!` | separate crate `state_machines_macros` | `source/state_machines_macros/src/lib.rs` | not inventoried |
| `#[verus_enum_synthesize]`, `#[is_variant]`, `#[derive(Structural, StructuralEq)]` | attribute/derive | `builtin_macros/src/lib.rs:30-50` | Attribute of owner |
| contrib: `#[auto_spec]`, `exec_spec_verified!`, `exec_spec_unverified!`, `set_build!`, `#[make_spec_type]`, `#[self_view]` | contrib grammars | `builtin_macros/src/lib.rs:555-661`, `contrib/*.rs` | not inventoried |
| Internal: `verus_proof_expr!`, `verus_exec_expr!`, `verus_*_macro_exprs!`, `verus_keep_ghost!`, `verus_erase_ghost!`, `fndecl!` | expansion plumbing | `builtin_macros/src/lib.rs:85-320` | treat as opaque |

## 5. Expression precedence (loosest → tightest), verus_syn

| Level | Operators | Associativity | Source |
|---|---|---|---|
| Jump | `return`, `break`, closures, **quantifiers** (`forall\|…\|`, `exists\|…\|`, `choose\|…\|`: their closure body extends as far as possible) | — | `precedence.rs:19-20`; `expr.rs:2701-2718` |
| Assign | `=` `op=`; `&&&` / `\|\|\|` bullets report this level (`expr.rs:1620-1623`) | right | `precedence.rs:22, 214, 254` |
| Range | `..` `..=` | left | `precedence.rs:24` |
| Equiv | `<==>` | **non-associative**: "non-associative operator requires additional parentheses" | `precedence.rs:25-26, 255`; `expr.rs:1611-1612` |
| Exply | `<==` | left | `precedence.rs:27-28` |
| Imply | `==>` | right | `precedence.rs:29-30, 254` |
| Or | `\|\|` | left | |
| And | `&&` | left | |
| Compare | `== != < > <= >= === !== =~= !~= =~~= !~~=` | left; chained (§4.E) | `precedence.rs:95-105` |
| BitOr, BitXor, BitAnd, Shift, Sum, Product | Rust | left | |
| Cast | `as` | left | |
| HasIsMatches | `is` `isnt` `has` `hasnt` `matches` (tighter than `as`) | left | `precedence.rs:54-55, 215-217` |
| Prefix | `-` `*` `!` `&` `&mut`, `proof {…}` | — | |
| Unambiguous | call, method call, field, index, `?`, `.await`, **`->member`**, **`@`**, call-site `atomically`; atoms `assume(…)`, `assert(…)`, `reveal(…)`, `final(…)` | left | `precedence.rs:205-212`; `expr.rs:1800-1900` |

## 6. Guide versus implementation (the implementation wins)

| Guide statement | Implementation at d17fbd0 |
|---|---|
| `#[trigger(n)]` groups (`docs/guide/src/trigger-annotations.md:19, 56-62`; `spec-quantifiers.md:57`) | A non-empty outer `#[trigger]` argument list is replaced by `verifier::invalid_trigger_attribute` (`syntax.rs:4600-4610`). Use several `#![trigger …]` attributes instead |
| Spec fn signature: `visibility? uninterp? openness? spec fn …` (`reference-spec-signature.md:7`) | `uninterp`, `open`, `open(…)`, and `closed` share **one** `Publish` slot (`verus.rs:729-753`); `uninterp open spec fn` does not parse |
| Proof fn signature: `proof fn f(args) ( by(mode) )? ( -> ret )?`, then clauses `requires ensures returns invariants decreases` (`reference-proof-signature.md:8-27`) | `by(…)` comes **after** `-> ret` and `where` (first element of `SignatureSpec`, `verus.rs:1404`). The clause order is `… returns decreases opens_invariants no_unwind` (`verus.rs:1411-1414`): `decreases` comes **before** `opens_invariants` |
| Comparisons: "requires parentheses" (`spec-operator-precedence.md`) | Chaining is accepted (the upstream check at syn 2.0.119 `expr.rs:1340, 1408` is removed) and `<` `<=` `>` `>=` `==` chains get chained semantics (`syntax.rs:2570-2630`). The guide's own `reference-chained-op.md` agrees with the implementation |
| Precedence table lists `has`/`is`/`matches` above `*` and omits `as` | `HasIsMatches` binds tighter than `as` (`precedence.rs:52-55`) |

Smaller inconsistency inside the implementation: the doc comment of `rewrite_verus_spec_on_expr_local`
(`attr_rewrite.rs:973-1014`) shows `with … -> Tracked(out) |= …`, but `WithSpecOnExpr` parses `=>` for
outputs (`verus.rs:3248`). `->` is the fn-level (`WithSpecOnFn`) output marker.

## 7. Corrections to the requirements doc (§5.1, §5.3, §5.5)

### §5.1 Lexer

1. **Toolchain pin missing.** Pin `rust-toolchain.toml` channel `1.99.1` and the driver default edition
   2021 (`rust_verify/src/driver.rs:263-266`). Verus itself mixes editions: verus_syn 2021, vstd 2021,
   builtin/builtin_macros 2018, rust_verify 2024 (§1).
2. **Unstable syntax inventory missing.** Add §2 (stmt_expr_attributes, custom_inner_attributes,
   negative_impls, box_patterns, register_tool, never_type, const trait/impl forms, and the dropped
   `builtin #` types).
3. **`!is` / `!has`** are adjacency-sensitive two-token forms that become `isnt`/`hasnt`
   (`verus.rs:3311-3334`). They are missing from the Verus-token list.
4. **Literal suffixes `int`, `nat`, `real`** (integer and float) carry Verus meaning
   (`syntax.rs:3288-3296, 3313`). The suffix list in §5.1 shows only Rust suffixes.
5. **`&&&` / `|||` change valid Rust.** `a &&& b` is valid Rust (`a && &b`). Lexing these as single
   tokens must be confined to Verus contexts, or the parser must recombine them.
6. **Contextual keyword list.** §5.1 says "the contextual keywords below" without listing them. The
   full set is in §3 (including `with`, `via`, `when`, `any`, `none`, `group`, `global`, `layout`,
   `size_of`, `matches`, `atomically`, `outer_mask`, `inner_mask`, `implies`, `by`, `FnSpec`, `spec_fn`,
   `proof_fn`, `assume_specification`). Also add `final` (a reserved Rust keyword used as `final(e)`).

### §5.3 Verus syntax

7. **Modifier order and the `uninterp` slot.** `open`, `closed`, `open(path)`, and `uninterp` are
   **mutually exclusive**. The signature order is
   `vis publish? const? async? unsafe? extern? broadcast? mode? fn` (`item.rs:1694-1718`).
   `open`/`closed`/`uninterp` apply only to `spec` fns. `broadcast` applies only to `proof`/`axiom`.
   A non-private spec fn with a body needs `open` or `closed` (`syntax.rs:1353-1377`).
8. **Signature table**: the order is right (`verus.rs:1402-1414`). Add:
   - the spec comes after the return type and `where`;
   - `opens_invariants` also accepts an arbitrary set **expression** (`verus.rs:1242, 1295-1300`;
     fixture `traits_dyn.rs:58`) and an optional trailing comma;
   - each clause entry may begin with inner attributes (`#![verifier::proof_note(..)]`,
     `custom_err`), and `ensures` may begin with group trigger attributes;
   - signature clauses use Item context (a bare `{…},` entry is allowed). Loop, closure, assert,
     const/static, and atomic-spec clauses use Expr context (`({…})` required) (`verus.rs:8-19,
     858-879`);
   - fn-level `with` is parsed in `verus!` but consumed only by the attribute form (`syntax.rs:5897`).
     In `verus!` it is dropped (run 2026-12-16: its names are unknown in the contract and the body).
9. **Closures** need more than "requires/ensures": `proof_fn[Once|Mut|ReqEns<T>|Copy|Send|Sync]`
   closures, `tracked` closure params, `-> tracked T`, and named returns `-> (r: T)` bound in ensures.
   When any of `->`/`requires`/`ensures` is present the body must be a block. Spec closures and
   quantifier closures reject requires/ensures (`expr.rs:2826-2895`; `syntax.rs:2676, 3664-3830`).
10. **Loops**, exact sets:
    - `while`/`loop`: `invariant_except_break invariant invariant_ensures(deprecated) ensures decreases`;
    - `for`: `invariant_except_break invariant ensures decreases`, with the iterator named
      `for x in it: e` (`expr.rs:2550-2590`);
    - loops have no `requires`, and loop `decreases` take no `when`/`via`;
    - call-site `atomically loop |u| … invariant… { }` is another clause owner (`verus.rs:641-655`;
      `syntax.rs:3833-3973`). §5.3 does not mention call-site `atomically` at all.
11. **Attribute `LoopSpec`** order is `(it =>)? invariant invariant_except_break ensures decreases`.
    That is the **reverse** of the macro form for the first two, with no `invariant_ensures`
    (`verus.rs:3109-3141`). The iterator name is silently ignored on `while`/`loop`
    (`syntax.rs:5952-5984`).
12. **Assertions**: give the exact grammar. Provers are `compute`, `compute_only`, `bit_vector`,
    `nonlinear_arith`. `assert(e) by(p) requires R;` is valid with no block. `requires` is legal only
    with `bit_vector`/`nonlinear_arith`. `assert forall` requires `by { }`. **Missing entirely**:
    `reveal(path)`, `reveal_with_fuel(path, n)`, `hide(path)` (`verus.rs:373-382, 1598-1641`), and
    `broadcast use` as a **statement** inside fn bodies (`stmt.rs:263`).
13. **const/static**: `ensures` replaces `= e;` with a block (`const C: T ensures E { … }`). In macro
    form this requires `exec const` (VIR error, fixture `consts.rs:572-573`). In attribute form only
    `ensures` is honoured; other clauses are silently dropped (`attr_rewrite.rs:638-700`).
14. **Returns**: add `-> tracked T` (unnamed tracked return, `ty.rs:886`; fixture
    `nested_items.rs:96`) and pattern returns `-> ((a, b): (T, U))` (`ty.rs:828-845`). A `ghost`
    named return does not parse (run 2026-12-16).
15. **Expressions**:
    - `old(x)` is **not** syntax (an ordinary call to `verus_builtin::old`); `final(x)` **is** syntax;
    - chained comparisons are allowed and are missing from §5.3;
    - `&&&`/`|||` are legal **only at the start of a block statement**, otherwise a parse error
      (`verus.rs:2908-2919`, `expr.rs:1312`);
    - `is`/`isnt` take one unqualified identifier;
    - `has`/`hasnt` take a unary right side;
    - `matches` continues only with `==>`, `&&`, or (inside a bullet) `&&&`;
    - HasIsMatches binds tighter than `as`, and `..` binds looser than `<==>` (§5);
    - "implicit quantifier contexts such as broadcast `ensures`": group triggers are accepted on
      **every function's** `ensures` and rejected on closure and loop `ensures`
      (`syntax.rs:3769, 4024`).
16. **Attribute form, function owner**: the typed return `r: T =>` is recognised only when `T` is a
    single token tree (`verus.rs:1436`, `peek4`). `with` is rejected on closures and on bodiless trait
    methods (`attr_rewrite.rs:859, 914`). `by(prover)` and `atomically` inside `#[verus_spec]` are not
    consumed (run 2026-12-16: an unknown prover is accepted, and the names of the atomic spec are unknown outside it). Fn-level `with` renames the verified fn to `_VERUS_VERIFIED_<name>` and
    emits an unverified stub under the original name (`attr_rewrite.rs:1231-1290`). The symbol table
    should index the source name and flag this.
17. **Attribute form, call/expression/local owners**:
    - `|=` takes a **pattern-shaped** value (`Pat::parse_single`, `verus.rs:3255-3258`), not an
      arbitrary expression;
    - `=>` takes one pattern;
    - erased struct fields are `name: Tracked(..)|Ghost(..)` only, need a struct-literal owner, and
      cannot be mixed with inputs or outputs;
    - inputs/outputs require a call, method-call, or `call?` owner (`attr_rewrite.rs:1117-1152`);
    - on a local owner, only the `Tracked(x)`/`Ghost(x)` sub-patterns of the `=>` pattern declare
      bindings (`syntax.rs:1626-1700`); plain identifiers and `_` declare nothing.
18. **`proof_with!`**: it must be a statement macro. Its owner must be the immediately following
    initialized `let` or expression statement (incl. a block tail), and anything else panics
    (`attr_rewrite.rs:292-322`). Outside a `#[verus_spec]` fn it expands to nothing. The rest is right.
19. **`proof!` / `proof_decl!`**: correct. Add that `proof_decl!` also accepts `let ghost x;` without an
    initializer, which declares `x` in the surrounding scope (`syntax_attr.rs:354`).
20. **Attribute-form bodies are plain Rust** (parsed by upstream `syn`, `attr_rewrite.rs:38-107`). Verus
    expression syntax appears only inside `#[verus_spec(…)]`, `proof!`, `proof_decl!`, and
    `proof_with!`. §5.3(b) should say this, so that the parser does not enable Verus lexing (for
    example `&&&`) in attribute-form bodies.
21. **`#[verus_spec]` owners**: §5.3(b) lists functions, calls/expressions/locals, loops, and
    const/static. Add closures (they need a return type) and bodiless trait methods.
    `#[cfg_attr(pred, verus_spec(..))]` is also recognised (`attr_rewrite.rs:443-466`).
22. **`#[verus_verify(…)]` argument grammar** (§4.H) and `dual_spec` (which generates a spec fn) are
    missing. Also missing: the legacy `#[verifier(name)]` form and `#[via_fn]` (`syntax.rs:4612-4664`).
23. **Further containers** (§4.J): `verus_impl!`/`verus_trait_impl!`, `calc!`, `seq!/set!/map!`,
    `assert_*_equal!`, `assert_by_contradiction!`, `open_*_invariant!`/`*_atomic_update!`,
    `atomic_with_ghost!`, `struct_with_invariants!`, the state-machine macros, and the contrib macros.
24. **Nested Verus items**: inside fn bodies, only some Verus item heads are recognised as items
    (`stmt.rs:263-273`). A non-`pub` `open spec fn`, `axiom fn`, `exec fn`, `uninterp spec fn`, or
    `proof const` at statement start is parsed as an expression and fails.

### §5.5 Rust symbol table

25. **Items list is missing four Verus item kinds**: `BroadcastGroup` (module **and impl** item),
    `BroadcastUse` (item and statement), `AssumeSpecification` (named by its target path, owns clauses),
    and `GlobalLayout` (`size_of` / `layout`) (`item.rs:88-96, 757-758`).
26. **Fn model**: `uninterp` belongs in the same `publish` slot as `open`, `closed`, and `open(path)`,
    not a separate flag. Also add: `prover` (`by(..)`), an `atomic` spec (update ident, perm clause,
    masks, generated predicate-type artifact `syntax.rs:763-769`), `body=None` (`;`) for spec, axiom,
    and trait fns, and `broadcast` as a boolean.
27. **Struct/Enum**: the type itself has a data mode (`ghost`/`tracked`/`exec`). Field modes include
    `exec`. A `union` takes no mode.
28. **Const/Static**: mode, publish, an optional `ensures` clause, and a block body instead of `= e`.
29. **Clause kinds and owners**: add `returns`, `default_ensures`, `invariant_except_break`,
    `invariant_ensures` (deprecated), and `recommends … via`. Add owners: `AssumeSpecification`, the
    atomic spec (its own requires/ensures/masks), and call-site `atomically loop`. Add clause-group
    trigger attributes and per-entry attributes (`proof_note`, `custom_err`).
30. **Bindings**, beyond those §5.5 already lists:
    - the named return pattern (scope: each `ensures`/`default_ensures` entry), and its attribute
      form `r =>`;
    - fn-level `with` inputs (param-like; `Tracked(y)` declares `y`) and `->` outputs (ensures-only);
    - `Ghost(x)`/`Tracked(x)` destructuring in params and `let` (mode-tagged);
    - the `for` loop pattern (scope: each `invariant`, `invariant_except_break`, and `decreases`
      entry, and the body; **not** `ensures`) and the iterator name (`in it:` / `it =>`; scope:
      those clauses, `ensures`, and the body);
    - call-site `atomically` binders (update fn and spec pattern);
    - atomic-spec perm names (scope: the atomic spec clauses and the fn `ensures`) and the
      atomic-update ident (fn body);
    - `assert forall` binders (scope: expr, implies, by-block);
    - `choose` binders.
31. **Generated artifacts** that a declaration lookup may be asked about: the `dual_spec` spec fn
    (`attr_rewrite.rs:151-176`), the `_VERUS_VERIFIED_<name>` rename under fn-level `with`, and the
    atomic predicate type. Record them as derived, or state that they are out of scope.

## 8. Counts

- Production rows in §4: 4.A 19, 4.B 18, 4.C 8, 4.D 4, 4.E 20, 4.F 6, 4.G 3, 4.H 14, 4.I 4,
  4.J 10 — **106 rows**. Plus 9 lexical rows (§3), 14 precedence levels (§5), and 5 guide
  disagreements (§6).
- Corrections to the requirements doc: **31** (§5.1: 6, §5.3: 18, §5.5: 7).
- Settled by running Verus at the pin (2026-12-16): fn-level `with` is dropped in `verus!`; `by(prover)` and
  `atomically` are ignored in the attribute form; `-> (ghost r: T)` does not parse.
- UNVERIFIED items: none left; the three that were (two consecutive `proof_with!`, the rustc spelling of const-trait
  syntax at 1.99.1, and the binders of `open_*_invariant!`/`*_atomic_update!`) were settled by running Verus and rustc at
  the pin (2026-12-16/17).
