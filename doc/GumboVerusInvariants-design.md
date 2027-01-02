# GUMBO Invariants in Verus: design

Status: implemented, plan steps 0-9 (2026-12-18 to 2026-12-23); each step's record, with what
it defers, is in §7. Codex review round 1 of the draft (2026-12-18,
`~/devel/archive/gumbo-verus-invariants/codex-review.md`, 2 P1 + 9 P2 + 1 P3) was folded in the
same day. Open items are collected in §6.

Scope: the Microkit Rust/Verus code path (`GumboRustPlugin`, `GumboXRustPlugin`,
`CRustApiPlugin`, the sys-VC serializer). It covers:

- **Part A (main work):** GUMBO data invariants (`invariants` in a data component's
  subclause) are not translated to Verus at all today.
- **Part B (lower priority, maybe not needed):** integration constraints expressed as
  invariants over the API's ghost port state, the way the Slang API does it with
  `@spec def <port>_Inv = Invariant(...)`. Today Verus gets them only as `requires`/`ensures`
  on the port getters and setters.

## 1. Current state

### 1.1 Slang / Logika (reference behavior)

- **Data invariants.** `GumboGen.processInvariants` (`jvm/.../arsit/gcl/GumboGen.scala`) emits one
  `@spec def <id> = Invariant(<exp>)` per `inv` clause *inside* the `@datatype class` (via
  `GumboDatatypeProviderPlugin`). Fixed-size arrays also get `__fixedArraySizeInvariant`. Logika
  semantics: every value of the type satisfies the invariant. It is **proved at every
  construction** and **assumed at every use** (parameters, fields, port reads, state vars).
  Nested types compose automatically: a field of type `Temp_i` inside `SetPoint_i` carries
  `Temp_i`'s invariant.
- **Integration constraints.** `GumboGen.processIntegrationContract` gives each constrained port:
  - a `@strictpure def <id>(port: T): B` predicate in the API's companion object;
  - `Ensures` on the in-port getter (assume), `Requires(<id>(value))` on the out-port setter
    (guarantee);
  - a datatype contribution placed next to the port's `@spec var` in the API
    (`ApiTemplate.genContracts`):
    `@spec def <port>_Inv = Invariant(<port>.isEmpty || <id>(<port>.get))`. So the port's spec
    state is invariantly constrained, not only the value a getter returns.
- **GUMBOX (Slang).** `GumboXGen` emits `D_Inv_<T>` / `D_Inv_Guard_<T>` and calls them in the
  `D-Inv-Guard` sections of IEP-Post, CEP-Pre and CEP-Post.

### 1.2 C GUMBOX

`common/gumboc/GumboCGen.invariants` already emits recursive `hamr_gx_D_Inv_<T>` predicates
(per-clause predicates plus an aggregate, with an Option guard) in
`hamr_gumbox_invariants.{h,c}` and a C++ facade. This is the closest existing model for what
Rust needs.

### 1.3 Rust / Verus (the gap)

- `GumboRustPlugin` collects `datatypesWithContracts` (every touched type with a GUMBO subclause),
  then in `handle` only **warns** `TODO: Need to handle datatype invariants for <T>` and leaves
  `datatypeInvariants` empty. Isolette (`Temp_i`, `TempWstatus_i`, `PhysicalTemp_i`) and
  firewall-simple (`StructuredEthernetMessage_i`) hit this warning today.
- Generated data types (`crates/data/src/<Pkg>/<T>.rs`) are plain `#[repr(C)] pub struct`s with
  `pub` fields, a `Default` impl and layout asserts; no invariant.
- `GumboXRustPlugin` has `D_Inv_Guards` placeholders that `halt("Need to handle ... data
  invariants")` if `datatypeInvariants` is non-empty. They never fire only because the map is
  always empty.
- Integration constraints: `GumboRustPlugin.handleIntegrationConstraints` puts `I_Assm` into the
  in-port getter's `ensures` (wrapped as `res.is_none() || ...` for event data ports) and `I_Guar`
  into the out-port setter's `requires`. There is no counterpart of the Slang `<port>_Inv`.
- sys-VC: `VCGenerator.integrationExps` / `generateIntegrationVCs` already treat integration
  assumes as premises at dispatch, discharged per connection by `vc_integration.rs`. Data
  invariants do not appear anywhere in sys-VCs.
- GUMBO library functions: each has a `_spec` version inside `verus!` and an exec version in
  plain Rust outside it. The two are linked by a trusted
  `assume_specification[f](..) ensures res == f_spec(..)`, **but only** for functions whose body
  has no arithmetic and no calls other than to the same library's screened functions
  (`GumboRustPlugin.libraryArithmeticOps` / `LibraryBodyScan`, ~line 186; transitive selection
  ~274; emission ~1452). Verified code cannot call the other exec versions at all.
- The float lint (`GumboRustPlugin`, ~line 366) spells the 64-bit classifier
  `BaseTypes::Float_64`. The real name is `Base_Types::Float_64`, so 64-bit floats slip
  through. This bug predates this design; it is item O13 in §6.

### 1.4 Weaknesses in today's bridge that this design inherits

Found in Codex review round 1 and confirmed against the Isolette output
(`crates/thermostat_mt_mmi_mmi/src/bridge/thermostat_mt_mmi_mmi_api.rs`). They predate the
design, but any contract this design adds at the getter/setter boundary is only as strong as
these allow.

- **W1. Setter checks can be bypassed.**
  - `<comp>_Application_Api` has `pub api: API`, and the low-level
    `unverified_put_<p>(&mut self, value)` methods have no `requires`.
  - Verified component code can call `api.api.unverified_put_<p>(..)` directly. That skips the
    integration `requires` on `put_<p>`, and would also skip the D-Inv `requires`.
- **W2. Getter ghost-argument contradiction.**
  - The low-level `unverified_get_<p>(&mut self, value: &Ghost<T>) -> (res: T)` ensures both
    `res == value@` and the integration assume on `res`.
  - A caller that passes a ghost value violating the assume can derive `false`. Codex verified
    `assert(false)` after such a call.
  - Adding a D-Inv `ensures` in the same place widens the hole.
- **W3. The first received value is not the Rust default.**
  - The C data-port getter returns a retained `last_<p>_payload`, a zero-initialized global
    (`components/<comp>/src/<comp>.c`, e.g. line 65), whenever no fresh message has arrived.
  - That value overwrites the Rust wrapper's temporary default
    (`bridge/extern_c_api.rs` ~44).
  - With `inv x >= 1`, a consumer that reads before the producer's first put gets `x == 0`.
  - Nothing obliges a producer to put every output data port during initialization. The
    developer note in `thermostat_mt_mmi_mmi_app.rs` ~39 says so.

Consequence: in Verus, a component that reads a `Temp_i` can't use
`-128 <= degrees <= 134`, and a component that writes one is not obliged to establish it. The
Rust GUMBOX tests neither assume nor check it. Slang/Logika and C GUMBOX do both.

## 2. Goals and non-goals

Goals
- G1. Every GUMBO data invariant becomes a Verus `spec fn` predicate, and an exec counterpart for
  GUMBOX. They compose over nested struct fields, arrays and `Option` the same way Logika's do.
- G2. Verus components are obliged to establish D-Inv on every value they **emit** (out ports,
  state vars at the end of an entry point) and may **assume** it on every value they **receive**
  (in ports, state vars at entry).
- G3. Rust GUMBOX `D-Inv-Guard` sections are filled in. The `halt`s go away and the proptest
  harnesses only generate or accept invariant-satisfying inputs.
- G4. The sys-VC side stays sound: anything a component assumes about a received value is
  discharged by someone.
- G5. No change for models with neither data invariants nor GUMBO libraries: no new crate, no
  new contract lines, expected outputs unchanged. (Narrowed 2026-12-18 with the O10 decision:
  library specs live in `data_inv`, so models with GUMBO libraries get the crate even without
  invariants.)

Non-goals (for now)
- Construction-time enforcement exactly like Logika (see §3).
- Runtime checking of D-Inv on received messages in the production image (see §4.6; possible
  follow-up next to the existing invalid-bit-pattern counter).
- Invariants on GUMBO library / subclause function parameters (Logika assumes them; Verus spec fns
  cannot take `requires`). See Q5, §6.2.

## 3. Why not `#[verifier::type_invariant]`

Verus has native type invariants (guide: *reference-type-invariants*). They look like the
obvious match, but they don't fit HAMR:

1. The type must have **no fields public outside its crate**. This is confirmed in the Verus
   source: `vir/src/well_formed.rs` `check_datatype` rejects a `#[verifier::type_invariant]` type
   whose field transparency is public. `pub(crate)` is allowed. HAMR data types live in the `data`
   crate and every component is a separate crate, so to the components the fields are effectively
   private. Adopting type invariants would therefore require generating, per type:
   - a constructor `new(f1, .., fn) -> Self` with `requires <D-Inv over the args>` (a `const fn`
     too, because `init_api()` / `compute_api()` build values in `const` context);
   - per field, an exec getter `fn f(&self) -> (r: U) ensures r == self.f_spec()`, plus a spec
     accessor `f_spec`. That accessor must be `pub closed spec fn`, because a `pub open` spec fn
     can't expose a `pub(crate)` field. So outside `data`, field values are opaque except through
     the getter `ensures`;
   - per field, a setter `fn set_f(&mut self, v: U) requires <D-Inv of self with f := v>`. Verus
     re-checks the invariant after every mutation, and there is no "temporarily broken" mode, so
     multi-field updates that pass through an invalid intermediate state need a whole-value
     `set_all`/`new`;
   - rewritten GUMBO translation: every field selection `x.f` in contracts and GUMBOX becomes
     `x.f_spec()` (spec) or `x.f()` (exec), struct literals become `T::new(..)`, and pattern
     matching on struct fields stops working in user code.

   That is a breaking change to the user-facing data API for every model with an invariant, and
   to all existing user component code that touches those types.
2. A type invariant **does not apply to spec objects**. The API's port state is `pub ghost` fields,
   and GUMBO contracts are stated over them (`old(api).lower_alarm_tempWstatus.status`). Exactly
   the values we reason about would be exempt.
3. Even where it applies, it is not assumed automatically. Each use needs
   `proof { use_type_invariant(&x); }`, which we would have to inject into developer code.
4. Values arrive through `external_body` getters from shared memory, written by components that
   may be C/C++ or unverified. A type invariant would claim more than the system guarantees.

Points 2 and 3 matter most. Even if we paid the cost of point 1 (accessors), the GUMBO contracts
range over ghost API fields, which are spec objects. The type invariant would not apply there, and
we would still have to thread an explicit predicate through the contracts.

**Decision: explicit predicates threaded through the generated contracts** (G2). This is also what
GUMBOX (Slang and C) does. Consequence: unlike Logika, a developer may build a temporarily
invalid `Temp_i` inside a function. The obligation appears only at the component boundary
(setter call, end of entry point). That is a strictly weaker obligation, and it is sound for
everything that crosses a port.

## 4. Part A: data invariants

### 4.1 Generated predicates

For a type `T` with clauses `c1..cn`, and fields `f1..fm` whose types have invariants:

```rust
verus! {
  // one per GUMBO clause: keeps the clause id for diagnostics and traceability
  pub open spec fn Temp_i_MaxMinEarthTemperatures_spec(value: Temp_i) -> bool {
    -128i32 <= value.degrees && value.degrees <= 134i32
  }

  // D-Inv: own clauses && the D-Inv of every field whose type has one
  pub open spec fn D_Inv_Temp_i_spec(value: Temp_i) -> bool {
    Temp_i_MaxMinEarthTemperatures_spec(value)
  }

  // exec versions for GUMBOX (same bodies, generated through the existing exec translation);
  // under the decided O10 layout they live in `data_inv_exec`, and come with GUMBOX (step 5)
  pub fn D_Inv_Temp_i(value: Temp_i) -> (r: bool) ensures r == D_Inv_Temp_i_spec(value) { ... }
}
```

- Translation goes through the existing `GumboRustUtil.processGumboSpecH` /
  `SlangExpUtil` path with `Context.datatype_invariant`. That context already exists and already
  rejects subclause-function calls. **Selecting the context is not enough** (Codex P2):
  - The resolver writes an invariant's receiver as `this`. The SysML frontend's indexed-invariant
    test expects `(this).a(...)` (`hamr/sysml/.../TestFrontEnd_GumboResolverCrashes.scala`
    ~85), and `SlangExpUtil` rejects `Exp.This`, also as a field receiver (~785, ~843).
  - So add a normalization `this` → `value`, including indexed field references, as the Slang
    GUMBOX does (`GumboXGen` ~311).
- **Exec checkers must be safe to evaluate** (Codex P2). `D_Inv_<T>` exists precisely to inspect
  values that may be invalid, so it must not overflow, index out of bounds or divide by zero on
  them. The exec translation renders `&`/`|` non-short-circuit (`SlangExpUtil` ~1007), so a
  guard such as `(d != 0) & (10 / d > 0)` does not protect the division; Verus rejects that
  example. Needed:
  - short-circuit `&&`/`||` in checkers;
  - a defined set of supported expressions, with a codegen error for anything that can fail at
    run time and isn't guarded;
  - diagnostics that name the failing clause.
- Composition rules (mirroring `GumboCGen.invariants`):
  - struct field of type `U` with D-Inv: conjoin `D_Inv_U_spec(value.f)`;
  - array of `U`: `forall|i: int| 0 <= i < N ==> D_Inv_U_spec(value.f[i])`. Check that the existing
    quantifier translation gives a usable trigger;
  - enums and base types: no D-Inv;
  - a type gets an aggregate `D_Inv_T_spec` iff it, or any transitively contained type, has a
    clause.
- Option guard, for event data ports:
  `D_Inv_Guard_T_spec(v: Option<T>) = v.is_none() || D_Inv_T_spec(v.unwrap())`.
- Naming follows the Slang GUMBOX names (`D_Inv_<T>`, `D_Inv_Guard_<T>`) and the library
  convention (`_spec` suffix for the spec version).
- **Diagnostics:** decided as O7 (§6.1, §6.3).

### 4.2 Where the predicates live

The `data` crate can't host them: invariants may call GUMBO library functions, and every
`GUMBO_Library`-style crate already depends on `data`, so this would create a cycle. There can
also be more than one library-annex crate.

**Decided (2026-12-18, Q1): a new generated crate `data_inv`**, emitted only when some touched
type has an invariant (G5). It depends on `data` and on the library crates its invariants call,
and it is added to the `Cargo.toml` of components whose ports or state vars use such a type.
(Superseded by the O10 layout: `data_inv` depends on `data` only, and library-calling
invariants wait for step 8; see §7 step 1.)
Layout mirrors `data`: `data_inv::<Pkg>::D_Inv_<T>_spec`. (Rejected alternative: put the
predicates in `data` when no invariant calls a library function. That gives two code paths.)

Constraint that follows from this: library crates must **not** depend on `data_inv`, or a cycle
appears whenever an invariant calls a library function. See Q5 (§6.2) for the ways out.

Codex review (agrees, with changes):
- **Existing projects' manifests.** Component `Cargo.toml` dependency entries sit outside the
  managed marker region (`CRustComponentPlugin` ~776/~804), and library manifests are emitted
  with `overwrite = F` (`GumboRustPlugin` ~1507). Adding `data_inv` to the generated
  contribution doesn't reach projects that already exist. This needs a preservation-aware
  migration, or at least an actionable codegen diagnostic ("add `data_inv = { path = .. }`").
- **System-proof crates** that reference the predicates need a direct dependency
  (`VerusVCSerializer` ~2019).
- **Which components depend on `data_inv`.** With Q5 (a)/(b), a component also needs
  `data_inv` when it calls a library wrapper that requires an invariant, not only when its
  ports or state vars carry one.
- **Witness lemmas must actually be verified.** A normal verification run must check them, and
  so must partial-verification targets.

### 4.2a Default values (decided 2026-12-18, Q3)

When a type has a D-Inv, its default value is built to satisfy the invariant. `Default` is used
by `impl Default`, the ghost initializers in `init_api()` / `compute_api()`, and test harnesses.

- **Witness derivation.** Walk the aggregate D-Inv (own clauses and nested fields) and pick a
  value per field:
  - simple bound clauses `c <= f`, `f <= c`, `f == c` (and their strict forms) over a field
    constrain that field; keep the type's zero if it lies in the range, else take the closest
    bound;
  - enum equalities fix the enum field;
  - for `a | b`, take the first disjunct that can be satisfied. Firewall's
    `(frameProtocol == TCP & arpType == NA) | ...` gives `TCP`/`NA`;
  - nested types use their own derived default;
  - arrays use the element default.

  This reuses the idea, and perhaps the code, of the assume-derived ranges already used for
  Rust proptest strategies.
  Derivation only proposes a candidate. Validity comes from the Verus proof of the complete
  recursive invariant below.
- **Checked, not trusted: one witness, below every consumer** (revised after Codex review).
  - `data` holds the single literal: `pub const <T>_WITNESS: T = T { .. }`. Verus accepts this
    for `Default`, for the spec witness and for the `const` API initializers (Codex probe).
  - `impl Default for T` returns it and `ensures r == <T>_WITNESS`. My earlier note was wrong:
    Verus *does* accept `ensures` on this `Default::default` impl. Codex verified it with the
    pinned binary.
  - `data_inv` holds the proof:
    `pub proof fn lemma_<T>_witness_inv() ensures D_Inv_T_spec(<T>_WITNESS)`.
  - Every use (`Default`, ghost initializers, harnesses) refers to the same constant, so proving
    the lemma proves all of them.
- **Both generators of initial values must switch to the witness.** Today the ghost initializers
  in `init_api()` / `compute_api()` don't call `Default`; they come from a separate
  literal-generation path (`CRustApiUtil.scala` ~172, `MicrokitTypeUtil.scala` ~103).
- **Fallback.** For relational invariants the derivation can't solve (e.g.
  `low.degrees <= high.degrees` combined with bounds), codegen warns and emits the witness
  literal into a user-editable file **in `data`** (`<T>.witness.rs`, written once, never
  overwritten; step 2 chose a separate file over a marker region in the do-not-edit type file).
  The lemma in `data_inv` checks it, and calls an editable proof hint there in case Verus needs
  help. An earlier draft put the editable values in `data_inv`, but then `data::T::default()`
  could not see them without a reverse dependency.
- **What this does not fix:**
  - The initial value a consumer actually *receives* comes from the C transport (W3, item O3),
    not from the Rust default.
  - A valid default does not improve the distribution of proptest-generated inputs.
- Types without a D-Inv keep today's zero/first-literal defaults, so expected outputs don't change
  (G5).

### 4.3 Where the predicates are used (Verus contracts)

| Site | Generated by | Clause added | Role |
|---|---|---|---|
| in-port getter `get_p` (data port) | `CRustApiPlugin` + `GumboRustPlugin` | `ensures D_Inv_T_spec(res)` | assume (trusted, like `I_Assm`) |
| in-port getter (event data port) | same | `ensures D_Inv_Guard_T_spec(res)` | assume |
| out-port setter `put_p(value)` | same | `requires D_Inv_T_spec(value)` | prove |
| `initialize` | `GumboRustPlugin.handleInitialize` | `ensures D_Inv_T_spec(final(self).sv)` per state var of an inv type | prove |
| compute entry points (`timeTriggered`, handlers) | `handleCompute` | `requires D_Inv_T_spec(old(self).sv)`, `ensures D_Inv_T_spec(final(self).sv)` | assume / prove |
| compute entry points, in-port ghost fields | `handleCompute` | `requires D_Inv_T_spec(old(api).p)` (Option-guarded for event data) | assume (added after Codex P2: contracts may mention `old(api).p` without calling the getter) |
| out-port ghost fields | `handleInitialize` / `handleCompute` | see below | prove |

**Out-port ghost fields** (Codex P2). The setter `requires` only covers values actually put. An
entry point that never calls `put_p` leaves `api.p` at whatever it was before: initially the
witness, later the last value put. Two parts are needed for the sys-VC (§4.5) to be able to rely
on "out port satisfies D-Inv":
- **Initialization:** the initial ghost value satisfies D-Inv. The witness (§4.2a) gives this.
  The real transport value needs W3/O3.
- **Preservation:** compute `requires D_Inv(old(api).p)` and `ensures D_Inv(final(api).p)` for
  each out port of an invariant type.

This is narrower than B3: only out-port D-Inv, only on entry points, not on every API method.

Notes
- This is precisely the Slang GUMBOX D-Inv-Guard placement (IEP-Post: state vars + out ports;
  CEP-Pre: state vars + in ports; CEP-Post: state vars + out ports), moved into the Verus
  contracts. The getter/setter split replaces "in ports in CEP-Pre / out ports in CEP-Post".
- Insert inside the existing `BEGIN/END MARKER` regions, with a `// D-Inv <T>` comment line in the
  style of the existing `// assume <id>` lines.
- Ghost initial values in `init_api()` / `compute_api()` may violate a D-Inv today (e.g.
  `SetPoint_i` with `low.degrees = 0` against `low.degrees >= 70`). §4.2a fixes this: they
  become the witness.
- The getter `ensures` and the setter `requires` are only as strong as the bridge: see W1 and W2
  (§1.4) and items O1 and O2 (§6.3).

### 4.4 Rust GUMBOX

- Replace the three `halt`s in `GumboXRustPlugin` (IEP-Post, CEP-Pre, CEP-Post) with calls to the
  exec `D_Inv_<T>` / `D_Inv_Guard_<T>`. The section text (`D-Inv-Guard: ...`) is already there.
- `GumboRustContributions.datatypeInvariants` (today always empty) becomes the hand-off from
  `GumboRustPlugin` to `GumboXRustPlugin`.
- Proptest strategies: CEP-Pre already filters through `prop_assume`-style rejection, so D-Inv
  inputs are rejected automatically once CEP-Pre checks them. Rejection rates for tight
  invariants (e.g. a 263-value window over `i32`) are high. Optionally reuse the "assume-derived
  ranges" machinery (Rust proptest strategies work) to derive field ranges from simple D-Inv
  clauses.
- **Absent event values (fixed 2026-12-25; the bug predates this design).**
  - *The bug.* An event (data) port is an `Option` parameter of the GUMBOX functions (both
    the Rust components' test harnesses and the runtime observers use them). GUMBO's `.get`
    on the port renders as `.unwrap()` (`SlangExpUtil.convertSlangMethodsToRust`). So a clause
    that read an event the component didn't send, or one that didn't arrive, panicked instead
    of evaluating to false.
  - *Effect in a monitor.* The panic faults the monitor's protection domain, and checking
    stops for the rest of the run.
  - *Found* in QEMU boots of temp-control's `gumbo_monitor.mk` and `sys_nominal_monitor.mk`
    builds, while checking O3's startup barrier. tsp_tst's C stub sends nothing, so
    `initialize_initializes` panicked on `api_currentTemp.unwrap().degrees == 72i32`.
  - *The fix: `GumboXRustUtil.presenceGuarded`.* It guards these clauses:
    - initialize guarantees;
    - compute assumes and guarantees;
    - each side of a compute case.

    For each optional parameter that a clause reads with `.unwrap()` and whose presence it
    doesn't test itself, the clause gets a `<p>.is_some()` guard, e.g.
    `(api_currentTemp.is_some() && (api_currentTemp.unwrap().degrees == 72i32))`. The result:
    - a guarantee on an event that wasn't sent is violated;
    - an assumption on an event that didn't arrive doesn't hold, so a case whose assumption
      reads one doesn't apply.
  - *Clauses left as they are.* A clause that tests the parameter's presence (`is_some()` or
    `is_none()`, e.g. the firewall's `implies!(RxIn.is_some(), .. RxIn.unwrap() ..)`) handles
    absence itself. A first version guarded every unwrapped parameter, which made such vacuous
    implications false when there was no input.
  - *Matching* is on whole names (`GumboXRustUtil.mentions`, with a unit test in
    GumboExpRenderingTests).
  - *Results.* After the fix, both monitors report "tsp_tst IEP_Post not satisfied" and keep
    checking (45 s, no panic). The only golden change is temp-control's observer
    `tsp_tst_GUMBOX.rs`, in its 3 MicrokitTests variants.

- **Messages that say what failed (2026-12-26; plan `13/plan-observer-messages.md`, revised after
  Codex's plan review, R1-R6).**
  - *Before.* A runtime monitor printed the thread, the check and the checked state
    (`*** CONTRACT VIOLATION: tcp_tct CEP_Post not satisfied ***`), as did the test controller.
    The unit-test harness named a value that broke its data invariant, but otherwise said
    "incorrect output behavior" or "invalid input combination".
  - *The companion `<contract>_failing`* (`GumboXRustPlugin.failingFn`), for IEP-Post, CEP-Pre and
    CEP-Post, with the contract's parameters. It returns the names of the contract's false parts as
    `([&'static str; N], usize)` (N its number of parts: no allocation, no_std): `guarantee <id>`,
    `assume <id>`, `case <id>`, `integration assume|guarantee <id> on <port>`.
    - It evaluates exactly the parts the contract evaluates, in its order, and stops where the
      contract stops (R1). IEP-Post evaluates every integration guarantee (`&`) and then the
      initialize guarantees as an `&&` chain, so the companion names the first false initialize
      guarantee and goes no further: a later one may rely on an earlier one (`x != 0`, then
      `100 / x > 0`). CEP-Pre and CEP-Post bind every part with `let`, so every false one is named.
    - A data invariant that fails stops it before any part, as it stops the contract; the
      `_DInv_failure` companion names the value. So the companion names nothing exactly when the
      contract holds or a data invariant broke.
    - Its locals are names none of its parameters has (`failing_names`, `failing_n`, with underscores
      appended as needed): a first version's `n` shadowed a state variable `n`, and the SysML
      frontend accepts names like `__n` as well (Codex's implementation review). The harness calls
      its message helper as `self::failing_message`, since it keeps each state variable in a local
      of the variable's name.
    - The same held for the combining contracts' own locals (`let r0: bool = ..` in CEP-T-Assm,
      CEP-T-Guar, CEP-T-Case, CEP-Pre and CEP-Post), from before this work: a state variable named
      `r0` was shadowed by the first part's result, which the later parts then read in its place, a
      silently wrong verdict for a Boolean one. Their prefix is now one no parameter's name extends
      with digits (`freshPrefix`; `r_0`, .. for model `sysml-failing`'s Shadow); other models'
      output is unchanged.
    - An audit of the other places where generated locals and helpers meet model names
      (2026-12-26, `13/name-audit.md`): the observers, monitors and system assertions reach model
      values only through fields and getters, and the checkers' quantifier helpers already take
      fresh names. Fixed: the unit-test harness calls its getters and putters as `self::get_..()`
      when a state variable is named `get_..`/`put_..` (it would shadow one); an inlined library
      call's argument locals in the data-invariant checkers are fresh against the quantified
      variables (an outer one, a parameter of a nested helper, named `arg__0` was read as the
      local). Rejected with an error at the name (`MicrokitLinterPlugin.checkNames`, when Rust is
      generated): a Rust keyword, or one of the Verus words that break `verus!` code as a name
      (`ensures`, `invariant`, `ghost`, `tracked`, `int`, `nat`, `assert`, `when`, ..; probed with the
      pinned Verus; `requires`, `spec`, `proof`, `old`, `forall` are fine), naming a port of a Rust
      component, a GUMBO state variable, function or parameter, or a field of a data type; a Rust component's port named `api` or
      `r2u2_monitor`, which its generated code uses; a state variable named like a function of
      its thread's GUMBOX module (`GumboXRustUtil.gumboxFunctionNames`). Models `sysml-failing`
      (Getter, Paired) and `sysml-badnames`.
  - *Observers* (`ContractObserverPlugin`): `IepPostViolation`, `CepPreViolation`, `CepPostViolation`,
    `StateDInvViolation` and `CepPreSkippedInvalidPre` carry a `Why { dinv, failing }` (R2: an input
    that broke its data invariant is named on the skipped CEP-Pre; a broken state variable is named
    by its own `StateDInvViolation` just before, which an expectation may take, and not again). `components.rs` evaluates the
    companions only when the sink's `explain(thread, check)` says so, so a sink that bounds its
    output also bounds that work (R4). `Why::lines` gives one line per value or part, at most 8
    parts and then `.. and N more` (R5: the test controller's lines are cut at 256 bytes).
    - The monitors print `<thread>: guarantee TC_Req_01 is false` between the headline and the
      state, for the first 3 violations of each thread's check in a run; then once that later ones
      are reported without explanation (`RunSink::explain`).
    - The test controller prints them as `TEST | INFO` lines, for unexpected violations only (like
      their pre/post values), the first 3 per thread and check in a test. `TestSink::explain`
      decides this before the companions run, from the same expectation match `violation` makes,
      so an explanation that isn't shown isn't worked out either.
  - *Harness* (R3): `RejectedPrecondition(String)` carries CEP-Pre's false parts as proptest's
    rejection reason (`Precondition failed: assume a1 is false`); a failed postcondition names
    them (`Postcondition failed: guarantee TC_Req_01, guarantee X are false`); a broken data
    invariant is named as before.
  - *Tests.* Model `DataInvariants/sysml-failing` (guarded initialize guarantees, integration
    constraints on event ports, an absent event read, pre/post state, cases, a contract with no
    named parts, ten guarantees, an integration-only contract, state variables named like the
    companion's locals and the harness's helper, a state variable with a data invariant);
    DataInvariantTests: the generated text, cargo tests that the companions agree with their
    contracts and name the parts in order (and never divide by zero), the harness's messages, and
    the observers' `Why` through `on_init`, `on_dispatch` and `on_complete` with a recording sink
    (explained and declined, pre- and post-state at completion, a broken input, a broken state
    named once, the 8-line cap). SystemTestingTests checks that the test controller's `explain`
    decides on the window, the expectations and the budget. SystemTestingTests' QEMU test: the
    unexpected violations name `echo` and `nonNegative`, the expected ones nothing. QEMU:
    temp-control's monitors explain the first 3 violations of each check and keep checking with no
    overrun; the test scheduler's verdicts are unchanged.

### 4.5 sys-VC / system verification

- If every producer of a port is Verus-verified, D-Inv on the consumer side follows from the
  producer's setter `requires`. Unlike integration constraints, D-Inv is a property of the
  *type*, and both ends of a connection have the same type. So no per-connection VC is needed.
  The sys-VC serializer carries D-Inv as premises the same way it carries integration
  assumes (`integrationExps(..., wantAssumes = T)`), plus a guarantee on out ports.
  - That guarantee is only justified with the out-port initialization and preservation
    obligations of §4.3, with W1 closed (no bypassing the setter), and with W3 closed (the
    first received value).
  - Until then, the sys-VC must not list out-port D-Inv as a component guarantee.
- If a producer is C/C++ or otherwise unverified, the consumer's D-Inv assumption is a trust
  assumption. Testing can only support it (C GUMBOX D-Inv already exists); the opt-in receive
  diagnostics of §4.6 detect and count violations at Rust readers but deliver the value, so they
  do not discharge it either (corrected 2026-12-26: this said a runtime check would). The sys-VC
  report marks these connections, analogous to how integration VCs name the sender guarantee or
  `true`.
- **As implemented (step 6, §7).** D-Inv enters the system VCs only where the integration
  constraints do; there is no global system invariant. A component's D-Inv guarantees hold only
  when its preconditions held, and the VCs prove those (its Pre-Assert) only for components the
  property covers, so a property-independent invariant proved from every component's
  guarantees would be unsound (Codex's step-6 plan review, P1, with a counterexample).
  - Init-State: the D-Inv of every channel and state variable (initialize has no
    preconditions).
  - Next-Assert of a covered component: its D-Inv assumes at `pre` (step 3's compute
    `requires`: in ports, state variables, out data ports) and its D-Inv guarantees at `post`
    (state variables and out data ports by initialize / compute `ensures`; an out event data
    port carries only values its setter checked, or nothing).
  - Integration VCs: the carried value's D-Inv, so an assume the D-Inv implies needs no sender
    guarantee.
  - The D-Inv assumes rest on the same basis as the integration assumes: every component meets
    its contract, each producer's D-Inv guarantee justifying its consumers' assumes.
  - What that basis leaves open (Codex's step-6 implementation review, P1). A producer's
    guarantees, its D-Inv and its integration guarantees alike, hold only if its GUMBO compute
    assumes held when it was dispatched, and a property checks those (Pre-Assert) only for the
    components it covers (contract projection, `VCGenerator.coversTransition`). A sparse property
    that covers a consumer but not its producer therefore assumes values the unchecked producer
    dispatch may not have made valid: Codex's probe, a producer that requires `gate` and writes an
    invalid value when `gate` is false, verifies every VC and still has a nominal trace that ends
    in a violation. This is not new with step 6; the integration assumes have had the same gap
    since contract projection. The D-Inv adds no other dependency: if every compute assume holds
    at every dispatch, the step-3 contracts keep every D-Inv by induction over the dispatches
    (initialize establishes them, each dispatch preserves them, trusted writers and the
    environment by assumption). So a property's proof holds relative to the compute assumes of the
    components it does not cover, at each of their dispatches. A property that binds every place
    discharges them all. Closing the gap for sparse properties is sys-VC work outside this plan
    (e.g., one obligation per composition that every compute assume holds, or listing the projected
    assumes as trusted).
  - Trust: every writer of a D-Inv field that is not a Verus-verified Rust component (C, VM, a
    Rust component whose profile turns Verus off) and the environment (in ports no component
    writes) get `assumed_<writer>_dinv_holds` / `assumed_dinv_of_environment_inputs` markers, a
    section of `TRUSTED_ASSUMPTIONS.md` / `.json`, and the Makefile's trust notice. Every write
    frame keeps the environment's inputs unchanged, so the proof is about a constant
    environment. The system proof is about nominal executions: injected components (the test
    controller's direct enqueues) are not in its model.

### 4.6 Runtime check on receive (implemented 2026-12-26, opt-in: receive diagnostics)

Plan `14/plan-dinv-receive.md`, revised after Codex's plan review (R1-R5). Decided by the user: a
received value that breaks its data invariant is **counted and logged only**, and still delivered
(port semantics unchanged); the check is switched on per build by a **make variable**,
`DINV_CHECKS=on`, without regenerating; the ledger wording is Codex's (below).

- **Where.** Each in data / event data port of a Verus-verified Rust component whose type has a
  data invariant (`GumboRustDInvContracts.ReceiveCheck`): the bridge getter `unverified_get_<p>`
  (`external_body`, its contract unchanged) binds the FFI result to a local and passes it to
  `extern_api::note_dinv_<p>` before returning it. Only `get_*` returns are checked: `peek_*` (and
  R2U2's peeks, evaluated before the get) are not, since a later get may see another element.
- **What.** In the plain-Rust `extern_c_api.rs` (no `verus!`, so no `cfg` in Verus code), built with
  `--cfg hamr_dinv_checks`, `note_dinv_<p>` evaluates `data_inv_exec`'s `D_Inv_Failure_<T>` (event
  data on `Some`), counts a failure in an `AtomicU64` (relaxed; host tests may call from several
  threads), and logs the first 3 per port
  (`<thread>: in port <p> received a value that breaks the data invariant <clause> (field ..)`),
  then once that further ones are counted only; without the cfg it is an empty function. The
  helpers are `pub(crate)`. The count is `get_<p>_num_dinv_failures()` on the API (0 when off),
  next to `get_<p>_num_invalid`; a port named like another port's count accessor
  (`<q>_num_invalid`, `<q>_num_dinv_failures`) is a linter error.
- **The switch.** A rustc cfg rather than a cargo feature (R1): the generated `system.mk` (overwritten
  on regeneration) exports `RUSTFLAGS += --cfg hamr_dinv_checks` when `DINV_CHECKS=on`, only for a
  model with data invariants. The crate Makefiles set no RUSTFLAGS and there is no cargo config, so
  existing projects' crate Makefiles and `Cargo.toml`s need no migration. Cargo fingerprints
  RUSTFLAGS: switching rebuilds the crates (core and alloc included). A RUSTFLAGS of the user's
  own goes in the environment, where the cfg is appended to it; given as a make argument, make
  would hand it to the crate builds unchanged, so `DINV_CHECKS=on` then stops with an error.
- **The ledger** (`TRUSTED_ASSUMPTIONS.md`, `TRUSTED_ASSUMPTIONS.json`), per field and reader (R2): a
  trusted field read by such a getter lists them (`receiveDiagnostics`), fields only C reads and
  state variables stay plainly trusted, and the section says: "**Trusted; optional receive
  diagnostics available.** When built with `DINV_CHECKS=on`, calls to the listed Rust input getters
  count data-invariant failures and emit rate-limited diagnostics. Invalid values are still
  delivered. This does not discharge the proof assumption. This ledger records generated support,
  not whether diagnostics were enabled or executed." (Claude had proposed "checked at run time";
  Codex disagreed, and the user's condition was Codex's agreement.)
- **Overlap.** With runtime monitoring generated, the observers already check a dispatch's inputs
  against their data invariants (`CepPreSkippedInvalidPre`); the receive diagnostics are in the
  component itself, so production images without monitors have them.
- **Not covered.** C readers (no data-invariant checks in C yet); integration assumes in the same
  getters (also trusted; the same mechanism could check them later).
- **Checked.** QEMU (`14/qemu/`): temp-control with a C sender of an invalid value (switched
  off/on/off/on without cleaning; one bad event then none; nothing; the GUMBO-monitor and
  test-scheduler configurations, a second port's count staying 0), and an Isolette data port holding
  an invalid value (counted per read, delivered); DataInvariantTests: the generated text, the count
  through the getter and the API with and without the cfg on the host, the make propagation, the
  linter, the ledger. Codex's implementation review (atomic counters, the RUSTFLAGS make argument,
  the accessor collision, the host test through the getter) was folded in.

### 4.7 Nested data invariants in component contexts (2026-12-30)

**Problem.** A component's contracts state the D-Inv of a port or state type whole, and
`D_Inv_<T>_spec` conjoins the D-Invs of T's fields and elements, recursively. In `sysml-indexed`,
Grid -> Rows (2 x Reading) -> Reading brings Reading's dozen quantified clauses into every
component that reads or writes a Grid. No single clause loops, but together they feed each
other new terms (Sorted's `temps[i]` -> `temps[i + 1]`; each instance of a forall/exists clause
makes a fresh witness `temps[j_k]`), so a goal that needs search runs away. A wrong consumer
assertion ran to the rlimit after 9 minutes; a producer's put of a valid constructed Grid after
9.5 minutes (with more such clauses Z3 crashed in about 100 s). A loop-free trigger for Sorted
alone changes nothing; hiding the nested D-Inv in the component turns the wrong assertion into an
ordinary failure in about 20 s.

**Design.**
- *Loop-prone.* A type whose D-Inv has a GUMBO quantifier: in its own clauses, in a GUMBO library
  function they call (transitively; a library `spec` function counts, since its Verus realization
  is the developer's), or in a type it contains. The `forall` over an array's elements that codegen
  writes doesn't count by itself.
- *Wrapper.* For a loop-prone N that another type's D-Inv contains (and only then, so other models'
  output is unchanged), `data_inv` gets `#[verifier::opaque] pub open spec fn
  D_Inv_Nested_<N>_spec(value) { D_Inv_<N>_spec(value) }` with `lemma_D_Inv_Nested_<N>_elim`
  (wrapper -> D-Inv), `_intro` (D-Inv -> wrapper), `_eq` (both, no precondition) and
  `lemma_<N>_witness_nested` (the wrapper for N's witness). They work on one value: no `broadcast`,
  which would undo the opacity wherever it is in scope. A record field and an array element of type
  N are stated through the wrapper; `D_Inv_<N>_spec` itself stays open, for N's own ports.
- *Contracts.* The split forms (a setter's `requires`, the `ensures` of initialize and compute)
  state a loop-prone field as the same wrapper atom, so `D_Inv_<T>_spec(v)` from a getter or a
  checker discharges them without unfolding. Getters keep the combined form.
- *Codegen's own proofs.* Witness lemmas keep §7 step 9d's hides, reveal the wrappers of the
  loop-prone types their literal writes out, and call `intro` for each referenced witness constant
  of a wrapped type (a written-out `Outer2 { a: Line_WITNESS, .. }` needs Line's atom) and, last,
  for each wrapped part. Checkers call `eq` per wrapped field, and per element before an array's
  element check, so `r == spec` holds both ways (a failing field or element included). Library
  functions and their quantifier helpers (at the start and again in the loop body, which sees only
  its invariants) reveal the wrappers their parameters' and result's D-Invs reach; the Init-State,
  Next-Assert and integration VCs reveal those their own D-Inv premises reach. Revealing there,
  instead of `elim` per path, keeps those generated proofs as they were before the wrappers: a nested
  argument's D-Inv, an index or arithmetic a nested clause makes safe, a VC's nested premise.
- *Developers.* A nested fact: `elim` per value and level (`lemma_D_Inv_Nested_Rows_elim(g.rows);
  lemma_D_Inv_Nested_Reading_elim(g.rows[1]);`), not `reveal`. A put of a constructed value: guard
  it with the generated checker (`if data_inv_exec::<Pkg>::D_Inv_<T>(v) { api.put_p(v) }`, which
  may skip the put), or prove the value's D-Inv in a small proof fn that ensures only the wrapper.
  Calling a lemma whose `ensures` is a loop-prone type's open D-Inv (its witness lemma) in an entry
  point brings the clauses back (the outer type's witness lemma is fine: its D-Inv keeps the atom).
  A witness hint file written before the wrappers may need `intro` calls for the parts of a
  loop-prone type its values write out. The generated `data_inv` README says this when a wrapper
  exists.

**Limit, accepted.** Where a loop-prone type's own clauses are visible, a false obligation can take
several minutes (the rlimit; reported at the function, not at the obligation) or crash Z3 instead
of failing: at the type's own ports and parameters (out of scope here, as before), after `elim`,
and in the generated library functions and VCs that reveal the wrappers. There it is not only an
obligation that reads through the nested type: the outer type's own clauses can bring the nested
terms in (Grid's `Corner` mentions `rows[1]`), so in `sysml-indexed` a library function
`plusOne(gr: Grid, x) := x + 1` that can overflow ran to the rlimit (318 s), as did a false
integration assume through Reading (228 s) and a false system property's Init-State VC (no result
within 600 s), while the true versions verified (22 s and 107 s) and failed without the reveals.
Exposing less doesn't help: with `elim` for row 1 only, a false library obligation still timed out,
since one Reading's own clauses suffice. This is not a regression: by construction those proofs
see what they saw before the wrappers. Making such failures fast is about clause sets like
Reading's themselves (triggers of own clauses that loop, or opacity per clause), a follow-up, as is
slicing a VC's reveals by the fields its goal connects to. A true obligation verifies as before
(or, as before, may not: before the wrappers, the valid constructed put ran to the rlimit too).
Tests don't assert heavy-chain false obligations in library functions or VCs (slow, and dependent
on the seed and the Z3 version).

**Tests.** `sysml-nested-dinv` (light chains: a loop-prone Line in records, arrays and three levels,
a field written out beside one by reference, an edited candidate with a hint, Outer2/Top4, a port-only
quantified type and a quantifier-free nested type as controls, a library with nested arguments,
results, arithmetic made safe by a nested clause and a nested call in a quantified helper),
`sysml-nested-vc` (a composition whose integration assume and property need nested clauses), the
`sysml-indexed` client checks (a wrong consumer assertion fails within a bound, a nested fact
through `elim`, the checker-guarded put, a static put through small proof fns with a failing
control); DataInvariantTests asserts the wrappers, lemmas, contracts, checkers and reveals, and
that models without a loop-prone nested edge are byte-identical.

## 5. Part B: integration constraints as API invariants

### 5.1 What Slang has and Verus lacks

Slang's `<port>_Inv` makes the constraint hold over the API's *spec state* at all times, not just
for the value a getter returns. Verus has only the getter `ensures` / setter `requires`. Gaps:

1. A compute contract or proof that mentions `old(api).in_port` without calling the getter can't
   use `I_Assm`. Users must call the getter first.
2. Nothing states that an out data port's ghost value satisfies `I_Guar` at entry. That value is
   whatever was last put, possibly in an earlier dispatch.

### 5.2 Options

- **B1 (recommended, cheap).** Add `I_Assm` on in-port ghost fields to every compute entry point's
  `requires` (`old(api).p`, Option-guarded for event data ports). This is sound for the same
  reason the getter `ensures` is: the sys-VC already treats it as a dispatch premise
  (`VCGenerator.integrationExps(..., T)`), discharged per connection by `IntegrationVC`. It
  closes gap 1 and aligns the component contract with the sys-VC premises.
- **B2.** Generate an aggregate predicate per component,
  `spec fn <comp>_api_inv(api) -> bool`: `I_Assm` over in ports, `I_Guar` over out ports, D-Inv
  over all ports. Do not thread it through the API methods. System tests, system monitors and
  sys-VC can call one function per component state, which is where it helps system testing
  and verification. It is cheap and does not change any existing contract.
  - The exec twin can't take the API. All port state there is ghost and is erased at run time
    (Codex P2).
  - So the twin takes explicit port values (or an exec snapshot struct), the same way the
    GUMBOX functions do.
- **B3 (full Slang parity).** `inv(&self)` on `<comp>_Application_Api`, required and ensured by
  every API method and entry point. This closes gap 2 but grows every getter/setter contract and
  depends on Q3 (default ghost values must satisfy it, or `init_api` must be special-cased). It
  is more SMT load for little gain: gap 2 is already covered by the setter `requires` at the
  moment of writing.

Recommendation (Codex agrees): do B1 together with Part A, offer B2 if a system-testing
consumer actually wants it, and skip B3 unless a concrete proof needs gap 2 closed. The
out-port D-Inv obligations of §4.3 cover the part of gap 2 that the sys-VC needs for data
invariants.

## 6. Decisions and open items

### 6.1 Decided

- **Q1 (2026-12-18): a `data_inv` crate** (§4.2). Codex agrees, with changes: manifest
  migration, a direct system-proof dependency, and the verification policy (§4.2).
- **Q3 (2026-12-18): defaults are built from the data invariants when present** (§4.2a). Codex
  agrees, with changes: one witness constant in `data` that `Default` ensures equality with,
  the proof lemma in `data_inv`, the editable fallback in `data`, and both initial-value
  generators updated.
- **Not `#[verifier::type_invariant]`** (§3). Codex agrees.
- **Part B: B1 now, B2 on demand, no B3** (§5.2). Codex agrees.
- **O1 (2026-12-18): Codex's encapsulation design** (§6.3, O1, "Recommended design").
  - Port ghost state goes behind a private `Ports` field with an immutable verified `Deref`, so
    contracts keep `api.p`.
  - `init_api()` / `compute_api()` become `#[verifier::external]`.
  - The phase types become non-copyable.
  - The low-level functions become private, with one private seal per capability.
  - Not in 0b (decided 2026-12-18): a precondition on the trusted raw getter's ghost argument.
    The rest of the design already keeps component code from choosing the ghost value;
    reconsider it with B1 (§7 step 4). Closed there 2026-12-20: not added.
  - This also closes O1b and O2 (§6.3). It ships as its own change, before the invariant
    work, because it hardens today's integration guarantees as well.
- **O10 / Q5 (2026-12-18): option (b), verified exec library functions, with the common
  contract-crate layout** (§6.3, O10, "Layout for (b)"). It includes all of Codex's
  changes. Library functions whose result has an invariant type also `ensures` that
  invariant on the result (`Inv(res)`), matching Logika and making nested calls `g(f(x))`
  verify. G5 is narrowed accordingly (§2).
- **O7 (2026-12-18): diagnostics** (§6.3, O7 table). Split clauses where the component proves
  the invariant, plus a combined summary on split `ensures`; the combined form where it assumes
  it; one combined `requires` per library parameter; `--expand-errors` opt-in; `proof_note`
  deferred until verus-lang/verus#3583 is fixed.
- **O3 (2026-12-18): AADL output-data-port initialization is enforced.** Per-port `<p>_put` ghost
  flags, and a generated `initialize` `ensures` for every output data port (§6.3, O3). Builds on
  O1's `Ports`. Reviewed by Codex (`codex-o3-review.md`). Also decided:
  - C producers are held to the rule by a Frama-C proof, once the GUMBO-to-C translation (another
    session) lands. A boot-time check in the C bridge may be added later.
  - A startup barrier: no component enters its compute phase until every component has exited
    its initialize phase. A fault in `initialize` is not an exit.
  - The requirement that a consumer's first `get` on an incoming data port returns a value its
    producer put. An unconnected incoming data port is a linter warning (an environment input,
    whose first value is assumed). An
    incoherent first read of a data port is ruled out by the schedule's timing assumption (one
    core, no overruns). C `initialize` must not call getters (Frama-C). Generated
    `initialize` stubs put the initial values that GUMBO `initialize` guarantees fix, and a TODO
    otherwise. A VM component's VMM is held to the rule like a C component; until then, VM
    components with output data ports are rejected.

### 6.2 Q5: data invariants as preconditions of GUMBO library functions (DECIDED 2026-12-18: (b), see O10)

Logika assumes D-Inv on library-function parameters. What Verus offers:

- **`recommends` gives no facts and imposes no obligation.** Verus checks recommendations only
  as diagnostics: automatically after some other failure, or when asked (`spec(checked)`).
  They are never assumed, in the body or at call sites.
- **Spec code needs no `requires`.**
  - Spec arithmetic is unbounded.
  - The translator inserts `as <machine type>` casts at spec-fn returns and arguments
    (`SlangExpUtil.castExpToType` ~219, `GumboRustUtil` ~328). Verus models these casts as an
    uninterpreted clip that is the identity in range.
  - A caller that read the value from a port already has D-Inv from the getter.
- **The exec versions are where it matters.** Verified code calls them through the trusted
  `assume_specification`. Today the generator restricts that link to arithmetic-free,
  call-free bodies (§1.3), so the overflow gap does **not** exist in current output.
- **Overflow scenario (hypothetical: what would go wrong if the screening were lifted).** Demo
  in `~/devel/archive/gumbo-verus-invariants/libinv-demo.rs`, verified with the pinned Verus.
  - Library `tooHot(t: Temp_i) -> bool { t.degrees * 1000 > 100_000 }` with D-Inv
    `-128 <= degrees <= 134`.
  - A verified component builds `Temp_i { degrees: 3_000_000 }` itself and calls `tooHot`.
  - Verus proves the result `true`. The exec version wraps and returns `false`. (The demo uses
    `wrapping_mul` explicitly; a plain `*` would panic with overflow checks on.)
  - Panic-freedom has the same shape: `sum / count` with D-Inv `count > 0`, or an index bounded
    by a D-Inv.
- **D-Inv alone does not make exec and spec agree** (Codex P2).
  - The casts are the identity only when *each* cast sub-expression is in range, and a
    parameter's D-Inv need not bound intermediate expressions.
  - Spec signed `/` is Euclidean, while Rust truncates toward zero. So `sum / count` differs
    for negative `sum` even with `count > 0` and no overflow. Codex's exec proof of that case
    failed.
  - A trusted link restricted by D-Inv (option (a)) still needs its own justification.
- **Non-arithmetic scenario: firewall-simple.**
  - `StructuredEthernetMessage_i`'s D-Inv says TCP ⇒ `arpType == NA` and ARP ⇒
    `arpType ∈ {REQUEST, REPLY}`.
  - The (commented-out) library's `isTCP` / `isARP` / `isARP_Reply` presume that invariant.
  - A TX filter parses a `RawEthernetMessage` (no D-Inv) into a local `m` and routes on
    `isARP_Reply(m)`.
  - A parser bug leaves a stale `arpType = REPLY` on a TCP frame, so the frame takes the ARP
    path and bypasses the whitelist.
  - Exec and spec agree, so nothing is unsound, but the proved contract no longer means what its
    author intended.
  - `m` never crosses a port, so Part A never checks it. With `requires D_Inv(m)` on the exec
    `isARP_Reply`, the bug becomes a verification error. Codex reproduced both halves.
  - In general, the `requires` moves the check to the first library use of a component-local
    value, and gives the caller D-Inv as a fact afterwards. Limits: it covers exec calls only,
    and inline field reads bypass it.
- **Options:**
  - (a) `requires D_Inv_T_spec(arg)` on the `assume_specification`. This is still trusted.
  - (b) Verified exec versions inside `verus!`, with `requires <D-Inv of params>` and
    `ensures res == f_spec(..)`. This exposes overflow, division, indexing and semantic
    mismatches.
  - (c) Accept the difference.
- **Codex recommendation:** (b) as the destination; restricted (a) only as an interim step, and
  only where the restricted equality has been independently justified. Keeping unsupported
  functions unavailable (today's screening) is fine. Restoring unrestricted trusted
  specifications and merely documenting the gap is not.
- **Ways out of the dependency cycle** (library crates → `data_inv` → library crates). Codex
  suggests:
  1. Split invariant layers. This needs a classification of transitive field and library
     dependencies; a binary "calls no library" split doesn't cover every model.
  2. Checked library facades above `data_inv`. Spec definitions and checker helpers stay below
     it; invariant-requiring exec wrappers sit above it. No unrestricted trusted route may remain
     around the wrappers.
  3. A common contract crate above `data` holding the library specs and invariant predicates;
     exec libraries depend on it. This is the most general, but means broader generation and
     naming changes.
- **Checker circularity, independent of Cargo.** If invariant `I` calls library `f`, and exec `f`
  requires `I`, then the exec checker for `I` can't establish `f`'s precondition. Helpers used
  *inside* invariant evaluation must be separate from the wrappers that demand the completed
  invariant.

### 6.3 Open items

Bridge weaknesses (§1.4). These predate this design and must be closed for its guarantees to
hold:
- **O1 (P1, W1). DECIDED 2026-12-18, see §6.1. `unverified_put_*` reachable from verified code.** Affects today's
  integration guarantees too. Proposed fix, probed with the pinned Verus 2026-12-18 (probes in
  `~/devel/archive/gumbo-verus-invariants/o1-probe*.rs`).
  - **Threat model.** Verified component code may bypass a contract only through Verus's
    standard trust escapes, which can be searched for (`assume`, `admit`, `external_body`,
    `external`, `assume_specification`). Anything else that bypasses one is a hole.
  - **Rejected: making the `api` field private.** It blocks `api.api.unverified_*`. But any
    private field makes `<comp>_Application_Api` opaque to Verus outside its module, and then
    every `old(api).p` / `final(api).p` in the GUMBO contracts is rejected
    ("field expression for an opaque datatype").
  - **Level 1 (closes O1 and O2's exploit route; no change for user code).**
    - Turn `<comp>_Api` / `_Put_Api` / `_Get_Api` / `_Full_Api` into *marker* capability traits
      with no methods, sealed by a private `sealed::Sealed` supertrait.
    - Make the low-level `unverified_put_*` / `unverified_get_*` module-private free functions
      in the bridge module, called only by the high-level `put_*` / `get_*`.
    - Give `<comp>_Initialization_Api` / `<comp>_Compute_Api` a private unit field, so only the
      bridge's `init_api()` / `compute_api()` can construct them.
    - Probed and rejected by Rust or Verus: calling the low-level function, constructing a
      phase struct, implementing the marker trait on a user type, calling `extern_api::*` from
      verified code (Verus refuses functions outside `verus!`), and a high-level put that
      violates its `requires`.
    - No INSPECTA model uses `api.api` or `unverified_*` outside the generated bridge, so user
      code is unaffected.
  - **O1b, a hole found while probing: ghost port fields are writable.** With `pub ghost` fields,
    user code can write `proof { api.p = v; }` and then prove any guarantee about `api.p`. The
    probe verified `ensures final(api).x == 9` after `put_x(3)`. Level 1 does not close this.
  - **Level 2 (closes O1b).**
    - Make the ghost fields private and expose them through `pub closed spec fn p(&self) -> T`
      accessors. (An `open` spec fn can't reveal a private field.)
    - Every contract then says `old(api).p()` instead of `old(api).p`. That affects the GUMBO
      compute/initialize contracts, the API method frames, the sys-VC serializer, and any
      hand-written proof that mentions `api.p`.
    - Probed: contracts and reasoning through the accessor verify; writing the field and
      building an `Application_Api` literal are both rejected.
    - This is a breaking change for user proofs outside the generated markers.
    - A cheaper but weaker alternative: a codegen/CI lint that flags assignments to API ghost
      fields in component crates.
  - **Codex O1 review (2026-12-18, `codex-o1-review.md`): neither level is enough.** I
    reproduced the key results with the pinned Verus (`o1-probe4-deref-view.rs`).
    - **Second handle (P1).** Component code can call `compute_api()` (or `init_api()`) to get
      a second `Application_Api` that drives the same physical ports. Then `api.put_x(9)`
      followed by `second.put_x(3)` still proves `final(api).x == 9`. This verifies even under
      Level 2. `*api = second` and `mem::swap` do the same.
    - **Copy (P1).** The bridge and the component are modules of one crate, so component code can
      write `impl Copy`/`Clone` for the generated types despite their private fields. That again
      gives two handles.
    - **O2 survives Level 1 (P1).** With writable ghost fields, `proof { api.x = 99; }` followed
      by the *public* getter derives `false`, because the getter passes the ghost value into the
      trusted `res == value@` equation. So O1b is a soundness hole, not hygiene, and a lint that
      only flags assignments is not enough (it misses reconstruction, copying, replacement).
    - **Per-capability seals (P2).** Sealing only the base trait lets component code write
      `impl X_Get_Api for X_Initialization_Api {}`. Use one private seal per capability
      (`sealed::CanGet`, `sealed::CanPut`).
    - **Soundness criterion (P2).** Restated: with the generated bridge and runtime assumptions
      fixed, every component accepted without *additional* trust escapes satisfies its
      generated port contracts. Every trusted bridge contract must hold for all calls the public
      API admits, including construction, ownership and phase rules. Generated
      `external_body` functions don't excuse an abstraction that can be misused.
  - **Recommended design (Codex; reproduced):**
    - Port ghost state moves into a `Ports { pub ghost p: T, .. }` struct held in a *private*
      `state` field of `Application_Api`. A verified, immutable `Deref<Target = Ports>`
      (`#[verifier::when_used_as_spec(deref_spec)]`, `pub closed spec fn deref_spec`) and **no
      `DerefMut`** exposes it.
    - **Contracts keep `old(api).p` syntax.** Writing `proof { api.x = 9; }` is rejected
      (E0594).
    - The phase types (`_Compute_Api`, `_Initialization_Api`) hold a non-copyable field (an
      `external_body` zero-sized struct). `impl Copy` is then rejected (E0204).
    - `init_api()` / `compute_api()` are `#[verifier::external]`. Verified code can't call them;
      the outside-`verus!` `static` initializers in `lib.rs` still can. `external_body` would
      not be enough, because it leaves them callable.
    - Level 1 stays as part of the design: private low-level functions, per-capability seals.
    - Defense in depth: give the trusted raw getter a precondition on its ghost argument (the
      admissibility predicate, i.e. the port's integration assumption), established at the
      public getter. DEFERRED 2026-12-18 to B1 (§7 step 4), not in 0b; CLOSED there
      2026-12-20, not added (§7 step 4):
      - The raw getter's `ensures res == value@, I_Assm(res)` is a trusted claim about the
        caller's ghost argument; `requires I_Assm(value@)` would make it conditional.
      - The public getter could then only call it with a generated `requires I_Assm(old(self).p)`
        of its own, which every caller inherits: the compute entry point (from B1's `requires`)
        and any helper that takes `api` and calls the getter. This is generated plumbing, not a
        GUMBO clause: in-port integration constraints stay assumptions that become `ensures`.
      - Without it the rest of the design still closes O2: component code can't write, build or
        copy the ghost state, or obtain a second handle, so the public getter always passes the
        bridge-maintained `self._hamr_state.p`.
    - Costs and limits:
      - Destructuring or building `Application_Api` values in user code stops working (intended).
      - `lib.rs`, `test_apis.rs`, `cb_apis.rs` and the GUMBOX predicates need no changes
        (Codex checked, including under `--cfg test`).
      - The sys-VC serializer uses its own flat `SystemState`, so its syntax is unaffected.
      - What stays trusted is the dispatch-state correspondence: ghost state vs. real retained
        port values, the init→compute handover, input refresh and event reset. O3/O4 remain
        prerequisites for §4.5.
- **O2 (P1, W2). Getter ghost-argument contradiction. CLOSED 2026-12-18 by the O1 design
  (§6.1).**
  - The problem: a writable ghost field, passed to the public getter, entered the trusted
    `res == value@` equation, so user code could derive `false` (Codex O1 review, "O2 survives
    Level 1").
  - The O1 design removes every route:
    - the low-level getter is module-private (Level 1);
    - the ghost state sits behind a read-only `Deref`, so user code can't write it;
    - no way to obtain a second handle, and no copies;
    - so the public getter always passes `self._hamr_state.p`, which only the bridge sets.
  - Whole-object moves stay legal (Codex 0b review, `codex-0b-review.md`, P3): a function given
    two handles can `core::mem::swap` them, or assign one from an owned handle it was given
    (both verify). That doesn't create authority: the component can't get a second handle in
    the first place. It is the dispatcher's obligation to hand each entry point the single
    handle for its phase (`lib.rs`'s `init_api` / `compute_api` statics).
  - Not chosen: dropping the caller-supplied `Ghost` parameter. Deferred to B1 (§7 step 4): a
    precondition on the raw getter's ghost argument, as defense in depth.
  - What stays trusted is the bridge's own assumption that the ghost value matches the real
    port value: the dispatch-state correspondence listed under O1's "Costs and limits".
- **O3 (P1, W3). First received value. DECIDED 2026-12-18:** enforce AADL's rule that a
  component initializes every **output data port** in its initialize entry point.
  - **What it gives.** With the setter `requires` (D-Inv and `I_Guar`), the value each
    producer puts during initialization satisfies the invariants.
  - **First-get guarantee. Requirement DECIDED 2026-12-18:** a consumer's first `get` on an
    incoming data port must return a value that port's producer put. A put alone doesn't give
    that (Codex O3 review, `codex-o3-review.md`, P1): the data getter returns its retained
    payload, initially zero, whenever dequeue fails (`QueueTemplate.scala` ~300). The guarantee
    is the conjunction of these obligations:
    1. **The producer puts in `initialize`.** Verus for Rust, Frama-C for C and for the VMM
       of a VM component (below).
    2. **Every initialize finishes before any compute.** The startup barrier (below).
    3. **No component gets before the barrier.** Rust already can't: the initialization
       phase type implements the put capability but not the get one (`CRustApiPlugin` ~269).
       C: the Frama-C contract of `initialize` must rule out calls to the getters (DECIDED
       2026-12-18).
    4. **Every incoming data port has a producer, or is an environment input. DECIDED
       2026-12-18, revised 2026-12-19:** an unconnected incoming data port is a linter
       *warning*, for C and Rust consumers alike. Such ports are legitimate environment inputs:
       Isolette's C temperature sensor `air` (fed only by the top system's boundary port), and
       the SystemTesting model's Rust inputs `mode` and `cfg`, which system tests inject. For
       them the first-get guarantee doesn't hold from the model; their first value is assumed
       to come from the environment, and the system-level proof must mark them so. Generated
       threads (injected monitors, the test controller) are exempt from the warning: they
       read through the infrastructure. This is about data ports only; event and event data
       inputs hold no value.
    5. **The first dequeue succeeds.** This concerns data ports, and only their first `get`.
       - A data port is a one-element queue. Its getter (`getClientDataGetter_C_Method`
         ~278) dequeues, and on failure returns the retained `last_<p>_payload`, a global
         that starts at zero. After one successful read the fallback is the last valid value,
         which is AADL's data-port semantics. Before it, the fallback is zero.
       - Event data ports aren't affected: they keep no value, and a failed dequeue just means
         "no message" (the getter returns false / `None`).
       - The first dequeue fails if the queue is empty, if the consumer's representation check
         rejects the value (~760), or if the read is incoherent (~883).
         - Empty: ruled out by obligations 1, 2 and 4.
         - Rejected representation: the producer must put only valid representations. Rust's
           types give that; for C the Frama-C proof must cover it.
         - Incoherent: the producer wrote the element while the consumer was copying it.
           DECIDED 2026-12-18: covered by the schedule's timing assumption, with no retry.
           On one core under a static schedule, the producer can't run while the consumer
           runs. So an incoherent read needs the consumer to be preempted mid-copy (its domain
           slot or MCS budget ends), and the producer's next dispatch to put meanwhile. The
           static schedule already assumes every compute finishes within its slot or budget.
           The first-get guarantee states that assumption as a premise: one core (the
           generated systems place no PD on another core) and no overruns.
    6. Optional run-time backstop, not a proof: a per-in-port "received" flag in the bridge,
       with the getter reporting a read before the first successful receive.

    For D-Inv, the value must also satisfy the invariant, which the producer's setter
    `requires` (Rust) or Frama-C contract (C) gives.
  - **Startup barrier. DECIDED 2026-12-18:** no component enters its compute phase until every
    component has exited its initialize phase.
    - Each bridge signals once `<comp>_initialize()` has returned. The scheduler dispatches no
      compute until it has every component's signal.
    - Today (Codex checked the generators):
      - **Domain scheduler: no barrier.** The MON's `init()` notifies the pacer without
        waiting for its child, and compute starts in the component's next domain slot. The
        ordering holds only if each `init()` finishes within its domain's first slot. Needs
        the child → MON → pacer signal and a pacer that waits for all of them.
      - **MCS: nearly there.** The scheduler already waits for each thread's "initialized"
        signal (`SystemDescriptionProvider_MCS` ~946). But with `HAMR_MON_FAULTED_COMPLETES`,
        which the user-land monitor variant turns on, the MON sends that signal for a thread
        that faulted while initializing (`CComponentPlugin_MCS` ~409). A fault is not an exit:
        the barrier must count only real returns from `initialize`.
      - **Test scheduler:** waits for readiness and clears the MON flags; check it against the
        rule.
    - Consequence: a component whose `initialize` faults never exits it, so no component
      computes. The MON's fault handler already names the thread.
    - Implemented in step 0c. Domain scheduler: each component's bridge notifies its _MON
      once `<comp>_initialize()` returns, the _MON forwards that to the pacer (its `init()` no
      longer notifies the pacer), and the pacer answers no _MON until all have reported, then
      all at once. Generated threads (the domain monitor) are not counted: they are in some
      system variants only (`DomainMonitorPlugin` strips the domain monitor from the normal
      system description, and both variants link the same `pacer.elf`), so the pacer holds
      their first notification until the barrier opens (Codex 0c review, P1). MCS: the _MON
      fault handler no longer reports ready for a thread that faulted in initialize.
  - **Enforcement in Verus (Rust components).**
    - `Ports` (O1's design) gets `pub ghost <p>_put: bool` per output data port.
    - `init_api()` sets the flags to `false`, and `put_<p>` sets `<p>_put = true`.
    - The generated `initialize` contract (the codegen-owned INITIALIZATION ENSURES marker)
      `ensures final(api).<p>_put` for every output data port, whether or not the component has
      GUMBO contracts.
    - Event and event data ports are exempt: they hold no value between dispatches.
    - The flags are visible through the read-only `Deref` and can't be set any other way (O1).
    - Checked by Codex with O1 probe 4 extended by an `x_put` flag: `ensures final(api).x_put`
      verifies, compute preservation still verifies, and setting the flag without a put is
      rejected (proof-block write, fabricated `Ports`, second handle, `Copy`, private raw put).
    - **Frame clauses.** Every other API method must `ensures` that it leaves each flag
      unchanged. Without that on `put_y`, the `x_put` postcondition fails. The frame generator
      (`CRustApiUtil` ~325) lists only the port-value fields today.
    - The `ensures` goes on both initialize-contract paths, including the no-GUMBO placeholder
      (`GumboRustPlugin` ~1036).
    - Only application output data ports get flags. The synthetic state-variable output ports
      are excluded from the application API and published by generated hooks.
    - That a ghost flag means a real C put still rests on the trusted raw bridge.
    - This formalizes the gap the Isolette MMI developer note describes ("HAMR infrastructure
      ... requires that all output data ports are initialized. This is not currently
      formalizable in the GUMBO", `thermostat_mt_mmi_mmi_app.rs` ~39).
  - **C producers. DECIDED 2026-12-18: a static proof with Frama-C.** Another session is
    translating GUMBO to C contracts. Once that lands, the generated C `initialize` contract
    requires a put on every application output data port, and Frama-C proves it, as Verus does
    for Rust. It also carries obligations 3 and 5 of the first-get guarantee for C (no gets in
    `initialize`, only valid representations put). This step waits for the GUMBO-to-C work.
    - **Possible future addition: a boot-time check in the C bridge**, e.g. for C components
      that aren't run through Frama-C. Sketch:
      - one `static bool <p>_written = false;` per application output data port, set by the
        bridge's `put_<p>` after all its enqueue entries (`CComponentPlugin_DomainScheduler`,
        `CComponentPlugin_MCS`);
      - right after `<comp>_initialize();` and before the barrier signal, `init()` reports every
        unset flag by thread and port, and then fails startup.
      - Codex (`codex-o3-review.md`, P2) on where it would go: `QueueTemplate`'s `isEventPort`
        can't tell data from event data ports, so pass the data-port kind in explicitly. The
        state-variable ports replace `put_<p>` (`StateVarPortsPlugin` ~263), so a flag added in
        `QueueTemplate` alone would be lost there. The user-land scheduler's own puts are not
        application ports.
      - It would only detect a missing put at boot, not prove the rule.
  - **Generated `initialize` stubs. DECIDED 2026-12-18: puts from GUMBO initial values, a TODO
    otherwise. REVISED 2026-12-24 (user): a default put under that TODO, for Rust and C.**
    Before, the C stub only printed and the Rust stub only logged, so every newly generated
    component with an output data port failed the rule (Rust components failed Verus).
    - **Now** every application output data port of a newly generated stub is put: the GUMBO
      initial value where a guarantee fixes one (below), else the port type's default under
      `// TODO: the type's default, not an initial value from the model: choose the initial
      value of output data port <p>`.
      - Rust (`GumboRustPlugin.initializeStubPuts`, Verus components): the type's default
        (`MicrokitTypeUtil.getCRustTypeDefaultValue`): for a type with a D-Inv, its witness
        (`<T>::default()`, `<A>_default()` for an array), after
        `proof { data_inv::<mod>::lemma_<T>_witness_inv(); }`, so the setter's D-Inv `requires`
        holds. Components without Verus are fully generated (monitors) and keep their bodies.
      - C (`CComponentPlugin.initializeStubBody`, both schedulers): zero for every port, since
        C has no GUMBO initial values yet (the TODO says zero), each in a block of its own:
        `{ static const <T> value = {0}; put_<p>(&value); }`. Static, because a port's value may
        not fit the thread's stack (Microkit's default is 8 KiB; a 64 KiB array would fault
        before the barrier); a block, because a function-level name could hide a C type another
        port needs (e.g. a type `init_p`; Codex's review). Not for a Rust component's C user
        file (it isn't built) nor a VM's (`VmUser`; the linter rejects VM components with output
        data ports).
      - Tests: DataInvariantTests on `DataInvariants/sysml-stubs` (C under both schedulers,
        compiled; Rust: array and cross-package witnesses, a GUMBO-fixed port, an excluded event
        data port, and a default an integration guarantee rejects, which Verus reports until a
        value is chosen).
    - Codex's objection to it (P2, 2026-12-18) still holds in part: a developer who never chose
      an initial value passes O3. What remains caught: a default that breaks a port's `I_Guar`
      or an `initialize` guarantee fails Verus; a C zero may break D-Inv, which C doesn't check
      yet. The TODO marks every default. Example of the old gap: the C structs/arrays
      producer's `initialize` was empty (`producer_producer_user.c` ~5).
    - **Where the initial values come from.** HAMR has
      no initial-value property for ports today (no `Initial_Value` in the AADL, SysML or codegen
      sources). The model already states initial values in GUMBO `initialize` guarantees,
      e.g. Isolette's `REQ_MMM_1`: `monitor_mode == Monitor_Mode.Init_Monitor_Mode`, and
      `REQ_MA_1`: `alarm_control == On_Off.Off & lastCmd == On_Off.Off`.
      - Rust only, so far (a C stub puts zero; see above). Split each `initialize` guarantee at
        `&`. A conjunct of the form
        `<out data port> == <expression without ports or state variables>` gives that port's
        initial value, and the stub gets `api.put_<p>(<expression>)`, translated the way GUMBO
        expressions already are for Rust (C later).
      - Implemented in step 0c, for executable values only: literals, names (enum elements,
        constants), selects of them, operators other than implication, and `if`. Calls
        (component GUMBO functions are spec-only), quantifiers and implications (rendered as
        Verus macros) get a TODO instead (Codex 0c review, P2).
      - A port whose guarantees only constrain it (e.g. `x >= 0`), or that has none, gets the
        default put under a TODO (since 2026-12-24; before, a TODO and no put, which Verus
        reported until the developer picked a value).
      - The generated put satisfies the guarantee by construction. If it breaks a data
        invariant, the model is inconsistent, and Verus says so.
      - Alternatives not supported today: an AADL property on the port (the Data Model annex's
        `Data_Model::Initial_Value`; not checked whether it may apply to ports) with a SysML
        equivalent, or a new GUMBO construct (it would repeat the guarantee).
      - Stubs are written once, into editable files, so this helps only newly generated
        components.
  - **VM components. DECIDED 2026-12-18: the VMM is held to the rule like a C component;
    until then, VM components with output data ports are rejected.** (Codex, P2.)
    - A VM component is one protection domain running the VMM (generated C, `VmUser`, in an
      editable file) and a guest. The VMM has the usual C bridge with `put_<p>`; nothing
      generated connects the guest to the ports (the developer's VMM code would copy between
      guest memory and the ports).
    - The VMM's `initialize` starts the guest and returns without putting anything. The guest
      is still booting, so neither puts the output data ports before the barrier.
    - Decided: the VMM's `initialize` puts every output data port, like a C component's. The
      same Frama-C proof applies, and the `VmUser` stub gets the puts from GUMBO initial values
      (TODO otherwise). libvmm calls get simple trusted contracts; only the puts need proving.
      The guest's outputs replace these values once it runs, as AADL expects.
    - Until the Frama-C step lands, the linter rejects VM components with output data ports. No
      INSPECTA model has one today: every VM there only receives (e.g. `vmR_data`).
    - Rejected: a guest-ready protocol (the VMM signals the barrier only once the guest has
      booted and sent its first outputs). Every component's compute would wait for a guest
      boot, it needs a driver in the guest, and the guest isn't verified anyway.
  - **System verification** (§7 step 6; Codex, P2). Report each connection as statically
    proven, checked at run time, or assumed. Mark non-Verus Rust producers as unverified unless
    otherwise discharged, and C and VMM producers too until the Frama-C step lands. Values a
    guest produces later rest on trust. Count every
    writer, including the test
    controller's direct enqueues (`TestSchedulerPlugin` ~798), which skip the producer's put.
    A boot check or a logging monitor is not a producer guarantee.
  - **Existing models break.** A scan of INSPECTA's `hamr/microkit/crates` found two Rust
    components that don't put an output data port in `initialize`:
    - `isolette/.../thermostat_rt_drf_drf`: `internal_failure`;
    - `isolette/.../thermostat_mt_dmf_dmf`: `internal_failure`.

    Their `initialize` only logs. Both would fail Verus once this is enforced, so the model
    owners must choose the initial values. Other output folders (`microkit_mcs`,
    `microkit_sysml`) were not scanned yet.
  - **Rejected alternative:** seeding the C retained payloads with the D-Inv witness. It would
    mask missing initialization in producers that Verus doesn't check.

Part A design:
- **O4. Out-port ghost D-Inv initialization and preservation** (§4.3): exact contract shape, and
  when sys-VC may list it as a guarantee (§4.5). **Contract shape DECIDED and implemented in step
  3 (§7):** an out data port's D-Inv is an inductive invariant of its component (initialize
  ensures it, compute assumes it at entry and ensures it at exit); an out event data port has no
  entry-point clause (every value it carries was put, and its setter requires D-Inv); initialize
  has no `requires`. When sys-VC may list it as a guarantee stays with step 6.
- **O5. `this` → `value` normalization** for invariant receivers, including indexed fields
  (§4.1). This replaces the old Q6: the SysML invariant-index model needs it. DONE in step 1:
  a field-name → `<param>.<field>` substitution plus `this` → `<param>` in the invariant
  context, with a parameter name fresh against the clause's identifiers (no binder capture).
  The indexed form `(this).a(i)` is handled but not tested: the sireum.jar used to make the
  test model's AIR rejects indexing inside a data invariant.
- **O6. Exec checker evaluation safety** (§4.1): short-circuit operators, supported-expression
  set, diagnostics. Moved to step 5, with the exec checkers (`data_inv_exec`). **DECIDED and
  implemented in step 5 (§7):** each checker is verified equal to its spec, so Verus proves it
  safe on any value; checker rendering short-circuits and computes integers in i128; what can't
  be rendered as a safe, equal checker is a positioned codegen error.
- **O7 (was Q2). Diagnostics. DECIDED 2026-12-18** (Claude, reviewed by Codex,
  `codex-o7-review.md`; probes `o7-probe-*.rs`):

  | Site | Rule |
  |---|---|
  | Setter `requires` | the type's own clauses one per line (`// D-Inv <T>::<id>`); one combined clause per nested field/container |
  | `initialize`/compute `ensures` (state vars, out-port preservation O4) | same split, **plus the combined `D_Inv_T_spec` summary** per value |
  | Getter `ensures`; compute `requires` on old/input values | combined only |
  | Library parameter `requires` (O10) | one recursive combined `Inv` per parameter |
  | Library result `ensures Inv(res)` (O10) | split plus combined summary; keep `res == f_spec(..)` |
  | Checker calls to checked library fns | prove the call's preconditions from facts already established on that path; a failure is a checker-generation bug |
  | GUMBOX / runtime checks (O6) | per-clause evaluation, reporting type, clause, field path and array index (step 5: per-clause checkers; step 7: `D_Inv_Failure_<T>` and the GUMBOX companions name the value, clause, field and first 4 indices in the harness messages; since 2026-12-26 the `_failing` companions name a contract's false parts, in the harness's, the runtime observers' and the test controller's messages, §4.4) |

  Why:
  - **Plain errors name the clause.** A combined `requires` reports only
    `failed precondition: D_Inv_T_spec(value)`; a split one names the failing clause.
  - **The combined summary on split `ensures` keeps callers' proofs working** (Codex P2,
    reproduced). Splitting is logically equivalent but changes triggers: with
    `ensures lower(r), upper(r)`, a caller relying on `forall|t| #[trigger] inv(t) ==> good(t)`
    fails; adding `inv(r)` restores it. The cost is a duplicate diagnostic when the value is
    bad.
  - **`--expand-errors` stays opt-in and documented**, not on by default. It drills into combined,
    nested and `Option`-guarded predicates, but it expands only one failure per function. For
    arrays it reaches the quantified element without naming the index.
    - It already works through the generated Makefiles:
      `make verus SMT_OPTS='--rlimit 100 --smt-option smt.random_seed=7 --expand-errors --multiple-errors 10'`.
      Keep the existing rlimit and seed when overriding.
    - Use `CARGO_VERUS_OPTS='--fwd-verus-args-to roots'` to restrict it to the root crate.
  - Keep `Option` guards on every split contribution, and keep arrays as one quantified clause
    (not one per index).
  - **`proof_note` stays deferred** until verus-lang/verus#3583 is fixed. A noted `ensures` is
    still hidden from callers (reproduced again by Codex).
    - After the fix, the note text is `<clause id>::invariant::<fully qualified declaring type>`,
      using the resolver's canonical qualified identity (SysML namespaces too).
    - Define the escaping, because the type itself contains `::`.
    - Field and index location comes from source spans or runtime reports, not the note.
    - Before enabling notes on `ensures`, add a regression test that callers can still use them.

- **O8. Witness details** (§4.2a): the derivation rules, the shape of the editable fallback
  region in `data`, and switching both initial-value generators. Decided and implemented in
  step 2 (§7): the fallback is a separate editable file per type, not a region, plus an editable
  proof hint in `data_inv`. The harness sites that mirror a never-written port keep mirroring
  zeros (§7, step 2).
- **O9. Manifest migration** for existing projects, the system-proof crate dependency, and the
  lemma-verification policy (§4.2). Step 2 settled the verification policy for the system and
  system-proof targets; step 3 the component manifests: a `GUMBO CARGO DEPENDENCIES` marker
  region holds `data_inv`, and an existing manifest without it gets codegen's missing-marker
  error and a `Cargo.toml_fixme` (§7 step 3). Step 7: the writer now adds the missing region
  itself where that is certain to be right (§7 step 7). Step 8a: the library-crate manifests
  get the same region (`data_inv` and the callee libraries), and the developer's functions move
  out of an existing library `lib.rs` into preserved files (§7 step 8).
- **O10. Q5. DECIDED 2026-12-18 (§6.1):** option (b) with the layout below.
  - **Layout for (b), DECIDED 2026-12-18** (Claude's proposal reviewed by Codex 2026-12-18,
    `codex-o10-review.md`). Codex picks its option 3, a common contract crate, with `data_inv`
    in that role. Dependencies (A → B: A depends on B):
    ```
    data           → (nothing generated)
    data_inv       → data          all library spec fns (namespaced data_inv::libraries::<Lib>),
                                   developer spec bodies (preserved files), D-Inv predicates,
                                   witness lemmas; spec/proof only
    <Lib> (exec)   → data, data_inv, exec callee libs
                                   verified exec fns: requires Inv(params), ensures res == f_spec;
                                   editable exec bodies; ghost-gated spec re-exports
    data_inv_exec  → data, data_inv, exec libs it calls
                                   exec checkers + private evaluators; only when a runtime
                                   consumer (GUMBOX, monitors) needs it
    components     → data, data_inv, exec libs used (+ data_inv_exec if runtime checks)
    system proofs  → data, data_inv   (no longer the exec library crates)
    ```
    Codex's changes to the proposal:
    - **Re-exports must be ghost-gated.** Verus erases spec items in an ordinary (non-Verus)
      build, so `pub use data_inv::..::f_spec` fails there (E0432). Use
      `#[cfg(verus_keep_ghost)] pub use ...`. Under Verus, re-exported `open` spec fns verify
      and match triggers.
    - **`when_used_as_spec` doesn't follow re-exports.** It looks for a function with the same
      name next to the exec fn. Keep emitting explicit `_spec` names, as the translator already
      does (`SlangExpUtil` ~412).
    - **Move the whole spec dependency closure.** That covers spec-to-spec calls across
      libraries, callees and developer helpers, through the resolved package mapping, including
      SysML libraries (crate names like `GumboLib`). Moving only what invariants call directly
      would recreate the cycle.
    - **Recursive parameter predicate.** `Inv(T) = D_Inv_T`,
      `Inv(Option<T>) = None or Inv(payload)`, `Inv([T; N]) = every element`; conjoin it over
      all parameters. Also decide whether results of invariant types must satisfy D-Inv (an
      extra `ensures`), since `res == f_spec(..)` alone doesn't give it. Without it, `g(f(x))`
      lacks `g`'s precondition.
    - **Developer items.** Editable developer spec bodies (`f__developer_verus`, called by the
      generated `f_spec`) move into preserved files in `data_inv`. Editable exec bodies stay in
      the exec library. Checker-only implementations go in a preserved, private module of
      `data_inv_exec`.
    - **Retire `LibraryBodyScan` as the gate for a trusted link.** Attempt verification instead;
      keep the scan for unsupported constructs and diagnostics. Verified lowering is needed for
      quantifiers and traversals: today's SysML `(range).all(|i| a[i] <= a[i+1])` doesn't verify
      as is. Failures are errors, never `assume_specification`.
    - **Checker rule replaces the self-reference rule.** A checker may call a checked library fn
      only after proving all its preconditions from facts already established on that path,
      never assuming the invariant being established. Otherwise it uses a *private evaluator*
      verified against the same `f_spec` under weaker assumptions. The rule applies
      transitively across calls, parameters, types and containers. Codex's probes:
      - indirect calls fail;
      - two types whose invariants each call a function requiring the other's invariant fail;
      - `&` instead of `&&` fails.

      Keep the full D-Inv contract on public library fns.
    - **G5 conflict.** Library specs live in `data_inv`, so models *with libraries but no
      invariants* also get the crate. DECIDED: G5 is narrowed to models with neither (§2).
    - **Result invariants. DECIDED:** a library fn whose result type has an invariant (through
      `Option`/arrays too) also `ensures Inv(res)`, proved like the rest of its contract.
    - **Migration (O9) grows.** Relocate editable spec bodies preservingly, detect ambiguous
      edits, drop obsolete `assume_specification`s, update every affected manifest.
      Verification targets, including partial ones, must cover the witness proofs, library
      implementations and evaluators.

- **O11. B2 exec twin signature** (explicit port values), if B2 is wanted (§5.2).
- **O12 (was Q4). MOOT after the O3 decision.** GUMBOX harness ghost state from D-Inv-satisfying values: moot once the
  witness is in place, unless O3 picks an explicit-absence representation.
- **O13 (P3, was Q7). FIXED 2026-12-18 (codegen `37c9e7d5` in this checkout, `858887bb` in
  the main checkout; same patch, unpushed). Float lint typo** `BaseTypes::Float_64` →
  `Base_Types::Float_64`
  (`GumboRustPlugin` ~366). This is an independent one-line fix. After it, check whether
  float-typed invariants (`GumboTest/data-invariants`) need anything beyond the lint error.
- **O14 (P3, 2026-12-29). Explicit `this` in GUMBO before type checking.** `ArrayIndexRewriter`
  (`GclResolverUtil`) runs before the Slang type checker and has no `Exp.This` case: a raw `this.a(0)` gets no
  index helper and no field type. The rewriter our step 9 had handled it; the rebase took upstream's rewriter,
  which resolves bare invariant fields through the `AadlData` context instead. No producer in this checkout
  supplies an explicit `Exp.This` there: the SysML front end rejects `this` in an invariant, with or without an
  index ("Could not resolve 'this'"), and the type checker's own `this` receivers come after the rewriting.
  AIR from outside this checkout (e.g. OSATE's GUMBO translator) could still contain one. If needed: a
  `pre_langastExpThis` that clears `currType` and pushes `d.typ` for `context = Some(d: AadlData)`, with a
  raw-AIR regression (Codex, `codex-widen-review.md`). The O5 rendering normalization is a later stage.

## 7. Plan (tentative)

0. Independent of the invariant work, each its own change:
   - **0a. O13:** the float lint typo. DONE 2026-12-18 (codegen `37c9e7d5`; `858887bb` in the
     main checkout; unpushed). Type-checks; no test or INSPECTA model is affected.
   - **0b. O1 bridge encapsulation** (decided design, §6.1). Codegen changes in
     `CRustApiPlugin` / `CRustApiUtil`:
     - the `Ports` struct and private `state` field, with the verified immutable `Deref` and no
       `DerefMut`;
     - the setters' ghost updates go through `self._hamr_state.p` (the private fields are
       `_hamr_state` / `_hamr_phase`, names no AADL port can have; Codex 0b review, P2);
     - marker capability traits with per-capability seals (`CanGet`, `CanPut`);
     - module-private `unverified_*` functions;
     - non-copyable phase types;
     - `#[verifier::external]` on `init_api()` / `compute_api()`.

     The ghost-argument precondition on the raw getter is deferred to step 4 (B1).

     Verify:
     - regenerate and run Verus on every INSPECTA Rust model;
     - add negative tests for the second-handle, `Copy`, ghost-write and phase-upgrade cases;
     - check `lib.rs`, `test_apis.rs`, `cb_apis.rs` and the GUMBOX harnesses still build and
       run, including `--cfg test`.

     The goldens change, and you need to see the diffs before they are accepted.
   - **0c. O3 output-data-port initialization** (decided design, §6.3), after 0b:
     - the `<p>_put` ghost flags on application output data ports, the frame clauses that keep
       each flag unchanged in every other API method, and the generated `initialize` `ensures`
       on both contract paths (with and without GUMBO);
     - the startup barrier: each bridge signals once `<comp>_initialize()` returns, and no
       compute is dispatched before every signal is in. New for the domain scheduler (MON and
       pacer); for MCS, stop counting the MON's fault-completion signal as an exit; check the
       user-land and test schedulers;
     - confirm the ordering on a real run, under both the domain scheduler and MCS;
     - scan all INSPECTA models (`microkit`, `microkit_mcs`, `microkit_sysml`), Rust and C
       components alike, and fix or ask about the components that don't initialize their output
       data ports (known so far: Isolette `drf`, `dmf` `internal_failure`; the C components
       weren't scanned yet);
     - linter checks (`MicrokitLinterPlugin`): unconnected incoming data ports (a warning),
       VM components with output data ports (an error),
       and a port named `<p>_put` next to an output data port `<p>` of a Rust component (an
       error: it would clash with the generated flag); fix or ask about the INSPECTA models
       they reject;
     - Rust `initialize` stubs: a put for each output data port whose value a GUMBO
       `initialize` guarantee fixes (`<port> == <expression without ports or state>`), and a
       TODO for the others. The C stubs follow with the Frama-C step.

     Not in 0c: C producers (a Frama-C proof, after the GUMBO-to-C translation lands; §6.3,
     O3; with it the C and `VmUser` stubs, the no-getter rule, and lifting the VM output-port
     rejection).

     Verify:
     - the goldens change for every Rust component with an output data port and for the
       scheduler/MON code; show the diffs first;
     - negative tests: a Rust component that skips one output data port in `initialize`, and an
       API method whose frame clause drops another port's flag; Verus rejects both;
     - a run in which one component's `initialize` is slow or faults: no component computes.
1. Predicates: generation in `GumboRustPlugin.handle` (replacing the TODO warning), `data_inv`
   crate, spec + safe exec checkers (O6), `this` normalization (O5), composition, Option guard.
   **DONE 2026-12-19, as revised after Codex's review of the plan (`codex-step1-review.md`):**
   - `data_inv` (`GumboRustDataInv`): spec functions only, depends on `data` only, one module per
     package; per-clause predicates, `D_Inv_<T>_spec` (own clauses, struct fields' D-Invs,
     array elements via `forall|i: int| 0 <= i < N ==> D_Inv_U_spec(#[trigger] value[i])`, the
     trigger on the element so callers get its clauses), `D_Inv_Guard_<T>_spec`; its own
     Makefile (`verus`, `check`) and toolchain, verified by the system `verus` target; generated
     whenever a touched type has an invariant, with or without GUMBO libraries.
   - What was generated is recorded (`GumboRustDataInv.DataInvStore`) apart from GUMBOX's
     `datatypeInvariants`, for steps 2, 3 and 5.
   - An invariant that calls a GUMBO library function is a positioned codegen error until step 8.
   - Exec checkers and O6 move to step 5 (`data_inv_exec`).
   - Tests: `DataInvariantTests` (models `DataInvariants/sysml`, `sysml-libcall`, `sysml-names`,
     `sysml-clash`).
   - Codex's review of the implementation (`codex-step1-impl-review.md`), fixed: library calls are
     found in the resolved AST (a method owned by `<Pkg>::GUMBO__Library`), not in the rendered
     text, where an enum path such as `Shared::Kind::Good` looked like one; a record field named
     `size`, `get`, `isEmpty` or `nonEmpty` is rendered as a field, not a collection or `Option`
     method (`SlangExpUtil.convertSlangMethodsToRust`); colliding predicate names (e.g. a type
     `Guard_T` next to `T`, or `T` + clause `a_b` vs `T_a` + clause `b`) and a GUMBO library named
     `data_inv` are positioned codegen errors.
2. Witness defaults (O8): the constant in `data`, `Default` `ensures`, lemma in `data_inv`, both
   initial-value generators.
   **Implemented 2026-12-19, as revised after Codex's review of the plan
   (`codex-step2-review.md`):**
   - Derivation (`GumboRustWitness`, in `CRustTypePlugin.handle`, only when the GUMBO Rust
     plugin's init ran, so `data_inv` is generated to prove the witnesses): every type with a
     D-Inv gets `<T>_WITNESS`. It reads the clauses' resolved AST: integer bounds (`path op lit`,
     either side), relations between two integer fields (`x op y`), enum and bool equalities,
     `not path`, `&`/`&&`, `|`/`||`, as a DNF per clause (at most 64 alternatives), with one
     disjunct per clause chosen by a backtracking search over all clauses together (at most 10000
     steps). Relations are met after the bounds, by moving one side onto the other within its
     bounds (temp-control's SetPoint, `(low.degrees >= 50) & (high.degrees <= 110) &
     (low.degrees <= high.degrees)`, gets low = high = 50). A clause can be recognized in part:
     the recognized conjuncts of `a & b` still constrain the value, and a recognized disjunct of
     `a | b` still solves it when it is complete, but then a failed search no longer proves the
     invariant unsatisfiable. A record field keeps its type's witness unless
     the type's own clauses constrain a path under it; then that type's clauses (recursively)
     join the problem. A leaf takes 0 if allowed, else the bound nearest 0 (within the Rust
     type's range); an enum its fixed literal, else the first; a bool its fixed value, else
     false. Outcomes: solved (the constant in the do-not-edit type file); candidate (a clause not
     recognized: the value satisfies the others, a positioned warning, and the constant goes to
     the editable `data/src/<Pkg>/<T>.witness.rs`, written once, `include!`d only while the type
     is a candidate); infeasible (the recognized clauses admit no value: a positioned error).
     Arrays are written out element by element (`[E_W; N]` is exec, not allowed in a `const`).
   - `data`: `impl Default for T { fn default() -> (r: Self) ensures r == T_WITNESS {..} }`; an
     array (an alias) gets `pub fn A_default() -> (r: A) ensures r == A_WITNESS` instead. `data`
     gets a Makefile (`verus`, `check`) when it has witnesses.
   - `data_inv`: `lemma_<T>_witness_inv() ensures D_Inv_<T>_spec(data::<Pkg>::<T>_WITNESS)`,
     calling the lemmas of the witnesses its value uses (after hiding their D-Invs, steps 9d and
     the 2026-12-29 fix below) and, for a candidate, the editable
     `lemma_<T>_witness_hint` (`src/<module>/<T>.witness_hint.rs`, written once) where the
     developer adds proof help. `TypeInv.witness` records the constant; `CRustTypePlugin`'s
     finalize reports an error if a witness has no lemma.
   - Initial values: the ghost initializers use the constants; executable defaults
     (`getCRustTypeDefaultValue`) use `T::default()` / `A_default()`, not the constant, since
     callers borrow them mutably and `&mut` of a `const` is a rustc warning.
   - Verification: the system `verus` target runs `make -C data verus` then `data_inv`; the
     system-proof crate's `all` and per-property (`cargo-verus focus`) targets depend on a
     `verify-witnesses` target (a hyphen, so no property target, a lowercased identifier, can take its name) that does the same, since cargo-verus doesn't verify dependencies.
     Component crates get them with their `data_inv` dependency in step 3 (`cargo-verus
     verify` verifies `verify = true` path dependencies).
   - Harness sites that read a never-written data port (`TestSchedulerPlugin` ~3655, ~3727,
     `ContractObserverPlugin` ~294) mirror the zero-initialized value the thread itself reads
     (decided 2026-12-19 by the user): `ContractObserverInfo.zeroValueOf` gives
     `unsafe { core::mem::zeroed() }` for a type with a witness, whose `Default` is no longer
     zeros, and `Default::default()` for the others. The other harness `Default` uses are
     scratch buffers a getter overwrites.
   - Tests: `DataInvariantTests` (new models `DataInvariants/sysml-witness`,
     `sysml-witness-infeasible`): each derivation rule, the candidate files and their survival
     across regeneration, Verus on `data` and `data_inv` with a bad edited witness and a bad
     `Default` body rejected, the infeasible error, no witnesses without the GUMBO Rust plugin,
     and the system-proof Makefile's `verify-witnesses` target.
   - Regression run: only the models with invariants change (Isolette AADL and SysML,
     isolate-ethernet, temp-control and its test-scheduler variants); their generated `data` and
     `data_inv` verify with Verus (Isolette, isolate-ethernet, temp-control checked), none of
     them needing a candidate.
   - Codex's review of the implementation (`codex-step2-impl-review.md`), fixed and tested
     (model types Top3, Wide): constrained paths are inherited down every level, so a clause on
     `child.grand.n` brings in Grand's clauses; the values that meet an enclosing type's
     relations no longer leak into an array element's same-named fields; the helper target is
     `verify-witnesses`, which no property target can be named. Untested still: candidate ↔
     solved transitions and renamed types across regenerations, a bad witness failing an actual
     per-property target, an array type's own invariant (this jar rejects indexing in
     invariants), and the zero-mirror sites end to end (no system-testing model with
     invariants).
3. Contracts: getter `ensures`, setter `requires`, state-var and in-port ghost clauses, out-port
   init/preservation (O4) (§4.3).
   **Implemented 2026-12-20, as revised after Codex's review of the plan
   (`codex-step3-review.md`; plan `3/plan-step3.md`):**
   - Clauses (`GumboRustDInvContracts`, woven in `GumboRustPlugin.handle` for every Rust
     component Verus verifies, with or without a GUMBO subclause), over `data_inv`'s predicates
     with fully qualified paths:
     - in ports: the raw and public getter, and an R2U2 input peek, ensure D-Inv of the value
       (combined; `D_Inv_Guard` for an event data port); compute assumes it of `old(api).p`;
     - out ports: the setter requires it, split per O7 (own clauses one per line, one combined
       clause per field with a D-Inv; an array is one combined clause), after any integration
       guarantee;
     - out data ports (O4): initialize ensures D-Inv of `final(api).p`, compute requires it of
       `old(api).p` and ensures it of `final(api).p` (split + summary); out event data ports
       nothing beyond the setter;
     - state variables: initialize ensures it; compute, `notify` and the R2U2 verdict handler
       require it at entry and ensure it at exit (Codex P1: `notify` and the verdict handler
       can change state between or inside dispatches). The verdict handler, called once per
       property from the unverified monitor glue after compute, also requires the in-port
       D-Inv and ensures it again for the next call.
     - The clauses go into the existing marker regions after the GUMBO / AADL ones; a
       placeholder becomes a block when there are clauses. `notify` gets new markers NOTIFY
       REQUIRES / NOTIFY ENSURES.
   - Witness proofs: a component crate's `cargo-verus verify` also verifies its path
     dependencies with `verify = true` (probe, `3/probe-cargo-verus-deps.log`), so the
     `data_inv` dependency makes a component's `make verus` check `data`'s `Default` ensures and
     `data_inv`'s witness lemmas. No Makefile change.
   - Manifests (O9): `data_inv = { path = "../data_inv" }` in a new `GUMBO CARGO DEPENDENCIES`
     region of the component's `Cargo.toml` (a placeholder when the component needs nothing).
     An existing user-editable manifest without the region gets the writer's missing-marker
     error and a `Cargo.toml_fixme`; the same for an app file without the notify markers. Both
     only in models that have `data_inv` at all, so models without data invariants are
     unchanged (G5, Codex P3).
   - Writer fix (Codex P2): when an expected marker is a placeholder and the existing file
     still holds that id's BEGIN/END block, the block is replaced by the placeholder line
     (`StringUtil.collectSectionsR`), so a region whose clauses went away (e.g. the last
     invariant removed, or a removed GUMBO compute clause) no longer keeps stale content.
     Remaining gap: a model that drops its last invariant generates no placeholders at all, so
     its old blocks stay and fail to compile, pointing at the removed predicates.
   - Found while testing: a verified helper function that takes `&mut api` must say it keeps
     the out data ports (or their D-Inv), or compute can't re-establish their D-Inv at exit.
   - Tests: `DataInvariantTests` (model `DataInvariants/sysml-contracts`: a GUMBO producer with
     a state variable and an integration guarantee, a consumer without GUMBO, an R2U2-monitored
     watcher): each clause site and port kind, the manifests, regeneration (a stale region is
     replaced; an old manifest gets the error and `_fixme`), the writer's demotion and
     promotion, and Verus on the producer and consumer crates: valid puts, an out data port
     kept without a put and a helper getter verify; a bad put (the error names the clause), a
     compute or `notify` that leaves a state variable invalid, and an initialize that doesn't
     set it are rejected. The watcher crate is not run through Verus (its R2U2 build needs the
     r2u2 tools).
   - The DataInvariants models' checked-in AIR had absolute local `file:///` URIs (steps 1 and
     2 too); all now use `/<dir>/<file>.sysml` and `/sysml-aadl-libraries/...`.
   - Regression: only the 7 MicrokitTests models with invariants change (additions only, plus
     compute `requires` placeholders that become blocks). INSPECTA component code, regenerated
     regions merged in (`3/verify_3.py`): Isolette (AADL and SysML) and temp-control verify
     exactly as before (only Isolette drf/dmf fail, O3), so every component already meets the
     new obligations; temp-control's tcp_tct has an `assume(low <= high)` that the compute
     `requires` now provides. MicrokitBehaviorTests, which regenerates INSPECTA in place, now
     also fails isolate-ethernet and temp-control with the missing-marker `_fixme` (as Isolette
     already did): regions INSPECTA's app files lack are TIME TRIGGERED REQUIRES (Isolette
     mmm, mrm, oip_oit; isolate-ethernet ArduPilot, LowLevelEthernetDriver) and tcp_tct's
     NOTIFY markers. ArduPilot and LowLevelEthernetDriver are plain Rust (an older template
     without `verus!`), so they can't take the clause as is. INSPECTA's component manifests are
     fully generated, so they get `data_inv` without a `_fixme`.
   - Codex's review of the implementation (`codex-step3-impl-review.md`) found no contract
     soundness defect; fixed and tested: an xml placeholder's id no longer keeps the comment's
     `-->` (it crashed the writer once demotion looked for xml blocks); a block without its
     end marker is an error instead of being kept silently; the writer doesn't write a file
     whose existing and generated sections don't match (was a `None.get`), and on inverted
     resources a placeholder the user deleted keeps the generated line; the initialize
     negative test now fails only on the D-Inv; the R2U2 verdict handler has a Verus test (a
     handler that breaks the state variable is rejected).
4. B1: in-port `I_Assm` in compute `requires`. Reconsider here the precondition on the raw
   getter's ghost argument (§6.3, O1, "Defense in depth").
   **Implemented 2026-12-20** (no plan review, decided with the user as a small step):
   - Each in port's integration assume also becomes a compute `requires` on `old(api).p`
     (`old(api).p.is_none() || ..` for an event data port), after the AADL requirement and the
     GUMBO compute assumes and before the D-Inv clauses (`GumboRustPlugin.
     integrationComputeAssumes`). Rendered like the getter's `ensures`, with the port
     substituted by its ghost state. Sound for the same reason: sys-VC already takes
     integration assumes as dispatch premises, discharged per connection.
   - The raw getter's ghost-argument precondition: **not added, item closed (decided
     2026-12-20 by the user).** Since O1, component code can't write, build or copy the ghost
     port state or get a second handle, so the public getter always passes the
     bridge-maintained value, and a helper can't derive `false` from the getter's trusted
     `ensures` (integration assume or D-Inv). The precondition would add plumbing to every
     helper that reads a port for almost no protection.
   - Not extended to the R2U2 verdict handler, which gets only the D-Inv of the in ports
     (step 3): the getters give it the integration assume when it reads a port.
   - Tests: `DataInvariantTests` (the contracts model's watcher gets an integration assume on
     its in event data port: the clause and its place in the region; Verus proves the assume
     on `api.alarm` in compute without calling the getter). MicrokitTests: 8 models change,
     additions to compute `requires` only (Isolette AADL/SysML/sys_assert, temp-control and
     its test-scheduler variants, the gumbo-verus `pure_event_port` and `structs_arrays`).
     INSPECTA component code verifies exactly as at step 3.
   - Codex's review of the implementation (`codex-step4-impl-review.md`): no defect; the
     clauses match the getters' and the sys-VC's rendering of the same assumes, and closing the
     raw-getter precondition holds. Follow-ups done: the producer of the watcher's alarm now
     guarantees what the watcher assumes (`HotAlarmSent`). Left for step 6: a test that the
     connection's integration VC discharges such an assume (and fails without the guarantee).
5. Rust GUMBOX: replace the `halt`s and wire `datatypeInvariants`. With them, the exec
   checkers in `data_inv_exec` under the O6 safety rules (moved here from step 1).
   **Implemented 2026-12-20, as revised after the plan review (`5/plan-step5.md` §7; the review
   is a Claude subagent fallback, `codex-step5-review.md`, since Codex was out of credits):**
   - `data_inv_exec` (`GumboRustDataInvExec`, generated with `data_inv`): per type with a D-Inv,
     a checker per clause (`<T>_<clause>`), `D_Inv_<T>` and `D_Inv_Guard_<T>`, each
     `ensures r == <spec>` (arrays: a loop whose invariant is the spec's element quantifier),
     verified by the system `verus` target and, as a dependency, by every component's
     `make verus`.
   - Its own rendering of the resolved clause: `&` / `|` / implication short-circuit; integers
     in i128 with each subexpression's range computed at codegen; a product of two non-literals
     gets a generated `nonlinear_arith` bound. Positioned codegen errors (this is the O6
     screen): signed `/` and `%` (Verus specs divide Euclidean, Rust and Slang truncate: the
     spec in `data_inv`, step 1, would give them a different meaning for negative operands),
     a subexpression that may exceed i128 (u64 × u64), equality of records or arrays,
     quantifiers (loop lowering later), calls, and anything else not rendered.
   - GUMBOX (`GumboXRustPlugin`, the four `halt`s gone; `datatypeInvariants` stays empty, the
     checks come from `data_inv`'s store): IEP-Post checks post-state state variables and out
     ports; CEP-Pre the in ports; CEP-Post post-state state variables and out ports (Slang's
     CEP-Post also re-checks the inputs, which CEP-Pre covered: a deliberate deviation); each as
     an early return before anything else is evaluated. The pre-state state variables are in a
     separate `compute_CEP_Pre_State_DInv`, so the test scheduler's CEP-Pre check
     (`pre_failed`, which blames the sender) doesn't include them; the harness that takes the
     state from initialize fails on it, the one that generates it rejects. Out data ports'
     pre-state needs no parameter (inductive, step 3). The runtime monitors' copies (`observers`)
     check the same, so they flag an invalid value from an unverified producer.
   - Test generators (`generators.rs`, regenerated in finalize once the D-Invs are known): the
     default strategy of a record type with a D-Inv is built from `GumboRustWitness`'s plans
     (up to 8 alternatives of the recognized clauses, integer bounds per path, nested paths
     too, tightened through the recognized relations; enum / bool values fixed;
     `prop_oneof!` across alternatives), then filtered when every clause was recognized and
     otherwise repaired with the witness. temp-control's `SetPoint` gets both fields in
     [50, 110]. `_strategy_cust` is unchanged (the developer's ranges; CEP-Pre still rejects).
   - Manifests: components with a port or state variable of a D-Inv type get `data_inv_exec`
     next to `data_inv` in the GUMBO CARGO DEPENDENCIES region; `observers` gets both.
   - Tests: `DataInvariantTests` 40/40 (contracts model: `Ratio`, a division guarded only by a
     short-circuit `|`, and `Band`, temp-control's SetPoint shape, as a producer state variable;
     model `sysml-unsupported`: signed division, u64 × u64, record equality are positioned
     errors): the checkers' text, Verus on `data_inv_exec` (and a non-short-circuit guard
     rejected), the GUMBOX sections and harness checks, the generators, and `make test` on the
     producer and consumer with hand-written bodies (no rejection exhaustion). Fresh
     `data_inv_exec` of Isolette, isolate-ethernet and temp-control verify. MicrokitTests: the 7
     invariant models change, the other 32 don't.
   - Codex's review of the implementation (`codex-step5-impl-review.md`; its in-memory runs of
     the generated data, specs and checkers verified for Isolette, isolate-ethernet and
     temp-control), fixed and tested:
     - the runtime observers now check the pre-state state variables
       (`compute_CEP_Pre_State_DInv`, reported as the thread's own `StateDInvViolation`, never
       the sender's) and don't evaluate CEP-Post on inputs or state that broke their D-Inv
       (`compute_CEP_Pre_Inputs_DInv` gates it; `CepPostSkippedInvalidPre`); the two events
       exist only in models with data invariants (G5);
     - generators never filter: each alternative is repaired through its relations (an
       equality copies one side, a violated ordering swaps the two, which stay in range after
       the tightening), then a value that still fails becomes the witness; `x == y` over full
       ranges no longer exhausts proptest;
     - a product's nonlinear bound is proved where the product is evaluated, under its guards;
     - an integer-valued conditional is a positioned error (step 1's spec renders its branches
       with different types, which Verus rejects);
     - a GUMBO library named `data_inv_exec` is rejected like one named `data_inv`;
     - a generator whose plans cover only part of the invariant (an unrecognized disjunct, or
       the alternatives cut at 8) says so in a comment.
   - Not done: per-clause / field-path / index reporting in the harness messages (O7 row);
     quantified clauses; C threads without a GUMBO subclause and VM threads get no monitor
     check of their own outputs; a fresh `tcp_tct`'s GUMBOX tests fail as before step 5 (the
     generated stubs don't meet temp-control's GUMBO guarantees).
6. sys-VC: D-Inv premises; out-port guarantees only once O1, O3 and O4 are closed; mark
   unverified producers.
   **Implemented 2026-12-21, as revised after the plan review (`6/plan-step6.md` §7,
   `codex-step6-review.md`):**
   - The plan's single system invariant, proved inductive from every component's D-Inv
     guarantees, was unsound: those guarantees hold only when the component's preconditions did,
     which the VCs prove only for components a property covers (Codex P1, with a Verus
     counterexample). D-Inv now enters only where the integration constraints do (§4.5):
     Init-State, a covered component's Next-Assert (assumes at `pre`, guarantees at `post`) and
     the integration VCs. Pre-Assert, Post-Pre, NonBlocking, Preservation and Commutativity are
     unchanged. `VCGenerator` is unchanged: the premises are `data_inv` predicates, added by
     `VerusVCSerializer` (`SystemDInv`, `buildSystemDInv`).
   - Trust (`DInvTrust`), from the SystemState fields and their writers, independent of the
     copied contracts: a C or VM component, a Rust component whose profile turns Verus off, and
     the environment (in ports no component writes). Markers in `trusted_assumptions.rs`, a
     section in `TRUSTED_ASSUMPTIONS.md` and `.json`, lines in the Makefile's trust notice, a
     codegen warning. Output is unchanged where nothing is trusted (G5).
   - The proof crate depends on `data_inv` when a field's type has a D-Inv.
   - Tests: `DataInvariantTests` 46/46. New model `sysml-sysvc` (a C sender on an event data
     port, a Rust producer with an integration guarantee, a Rust consumer with an environment
     input and a state variable; `LevelLoop` binds every place, `ConsBest` only the
     consumer's): the premises' text, the sparse property's uncovered producer, the integration
     VCs, the trust files; Verus verifies the crate, and removing the Init-State D-Inv, the
     producer's post D-Inv, the event data port's guard in its integration VC, or the
     producer's guarantee (the step-4 leftover) gives exactly those 4 errors; `make levelloop`
     sees its 2. MicrokitTests: 6 models change, in `sys_nominal_proof` only (Isolette AADL,
     SysML and sys_assert, temp-control and its two test-scheduler variants). Their proofs still
     verify with Verus (temp-control 20 -> 22 verified, Isolette sys_assert 1862 -> 1864, 0
     errors).
   - Not done: repeated dispatches of one component and multiple compositions in the test
     model; a non-Verus Rust writer in a test (the classification is shared with the
     components' weaving, `ComponentGenProfile.verusVerified`); per-property targets still
     don't run the property-independent integration VCs (unchanged).
   - Implementation review (`codex-step6-impl-review.md`): P1, a sparse property's consumer
     assumes values its uncovered producer made valid only if the producer's compute assumes
     held. The integration assumes already had this gap (contract projection), so it is
     documented in §4.5 rather than fixed here. P2, a component aliased `environment` would
     redefine the environment's marker: that is now `assumed_dinv_of_environment_inputs`. P3,
     the Verus test removes each premise alone (exactly 1 error, in that file) before all four
     (exactly 4, `make levelloop` exactly 2), counting Verus's result lines. P3, the property
     targets depend on the trust notice too. Also fixed: with D-Inv trust but no trusted
     contract (Isolette), the headers of `trusted_assumptions.rs` and `TRUSTED_ASSUMPTIONS.md`
     no longer describe "the components below".
7. Manifest migration and diagnostics (O9).
   **Implemented 2026-12-22, as revised after the plan review (`7/plan-step7.md` §7,
   `codex-step7-review.md`):**
   - Migration (`microkit/util/MarkerMigration`, called by the writer in `CodeGen` before it
     falls back to a `_fixme`): an existing user-editable file that lacks a region codegen now
     emits gets the region inserted when its slot is certain, read off the generated content.
     Only an allowlist: the component `Cargo.toml`'s GUMBO CARGO DEPENDENCIES (appended to
     `[dependencies]`; a manifest with a multiline string, a `[dependencies.x]` subtable, a
     dotted `dependencies.` key or two headers falls back; a key the user declared by hand is an
     error naming the line, without a `_fixme`), and the contract regions TIME TRIGGERED
     REQUIRES/ENSURES, NOTIFY REQUIRES/ENSURES and INITIALIZATION ENSURES, in the file's own
     syntax (`verus!` or `#[verus_spec]`, whatever `verusAttributeSyntax` is now), reusing a
     `requires`/`ensures` keyword the file has (a deleted placeholder leaves it), before any
     handwritten clauses. The fn must occur once, be Verus code (a plain-Rust component falls
     back with a message to move it to a Verus template; since 2026-12-25, a file with no Verus
     code at all, no `verus!`, `#[verus_verify]` or `#[verus_spec]`, whose missing regions are
     all such contract clauses, is left as it is with a warning naming them instead: nothing
     verifies it, so they would constrain nothing; `MarkerMigration.plainRustSkippable`.
     isolate-ethernet's ArduPilot and LowLevelEthernetDriver regenerate again), have balanced
     generics and no `where`,
     and a contract with only requires/ensures, each keyword on its own line; comments,
     literals and the existing marker blocks are masked before scanning. The result must
     collect with every expected region exactly once. A warning names the regions and lines
     added; a second run changes nothing.
   - Retired regions: a block of NOTIFY REQUIRES/ENSURES or GUMBO CARGO DEPENDENCIES that the
     model no longer generates at all (its last invariant went away) is an error naming its
     lines, and the file is left alone (the collector only knows current markers, so it used to
     keep them silently).
   - Diagnostics (O7): `data_inv_exec` has `DInvFailure` (clause `<Pkg>::<T>::<id>`, static field
     path with `[]` per array level, the first 4 indices) and per type `D_Inv_Failure_<T>`, the
     checker flattened through the nested types (no strings composed at run time, no alloc),
     verified safe; agreement with `D_Inv_<T>` is tested, not proved. The name is claimed in
     `data_inv`'s collision check. GUMBOX gets a companion per D-Inv site
     (`initialize_IEP_Post_DInv_failure`, `compute_CEP_Pre_DInv_failure`,
     `compute_CEP_Pre_State_DInv_failure`, `compute_CEP_Post_DInv_failure`); the harness messages
     name the value and clause ("Postcondition failed: out port alarm breaks the data invariant
     Contracts::Temp::Bounds"), and a generated input or state that breaks its D-Inv is rejected
     with that reason without indices (`HarnessResult::RejectedDInv(String)`, only in components
     with data invariants, so the other models' harnesses are unchanged). `data_inv/README.md`
     (overwritten, so it reaches existing projects, whose Makefiles codegen doesn't rewrite)
     explains the messages and the `--expand-errors` override.
   - Tests: new `MarkerMigrationTests` (17, fixtures from INSPECTA's mmm, tcp_tct and
     ArduPilot app files; the `verus!` results are checked with Verus), `DataInvariantTests`
     49/49 (the old-manifest test now expects migration; new: the harness names the value and
     clause, `D_Inv_Failure_<T>` agrees with `D_Inv_<T>` on a grid, a failing GUMBOX test names
     the bad output). MicrokitTests: the 7 models with data invariants differ only in
     `data_inv/README.md`, `data_inv_exec`, GUMBOX and `cb_apis.rs`. MicrokitBehaviorTests
     20/1 (was 18/3): Isolette and temp-control are migrated in place, with no `_fixme`;
     isolate-ethernet's ArduPilot and LowLevelEthernetDriver fall back (plain Rust). On copies
     of the migrated INSPECTA projects, `make verus` and `make test` pass for all 15 Isolette
     and temp-control component crates except drf/dmf's `verus`, the known O3 initialize
     put-flag failure (`internal_failure_put`).
   - Codex's implementation review (`codex-step7-impl-review.md`) found that migration could
     insert a region inside a block comment (P1), misread other TOML spellings of the table and
     keys, take a block in a contract for the fn body, and treat a `#[verus_verify]` elsewhere
     in the file as making the fn Verus code, and that a package named `DInvFailure` collides
     with the failure type (P2s). Fixed: no insertion at a line that starts inside a comment or
     literal; headers and keys compared in any spacing and quoting (or a fallback), unique keys
     afterwards; the body `{` must end the item; `#[verus_verify]` must be on the fn or on an
     item enclosing it; an error for packages named `DInvFailure`/`DInvFailureKind`. With
     regressions for each, attribute-syntax tests that run Verus, and a bad state from
     initialize reported as a named failure (MarkerMigrationTests 22/22, DataInvariantTests
     50/50, MicrokitTests 39/0/0/4, MicrokitBehaviorTests 20/1 as before).
8. O10 (decided layout, §6.3):
   - move every library's spec closure and the developer spec bodies into `data_inv`
     (namespaced `data_inv::libraries::<Lib>`);
   - verified exec library fns with `requires Inv(params)` and `ensures res == f_spec(..)`,
     plus `ensures Inv(res)` for results of invariant types;
   - ghost-gated re-exports of the spec functions;
   - retire `LibraryBodyScan` as a gate, add verified lowering for quantifiers and traversals,
     and drop `assume_specification`;
   - `data_inv_exec` with private evaluators under the per-call-site checker rule;
   - system proofs depend on `data_inv` only;
   - preservation-aware migration (O9).

   The current SysML `structs_arrays` `GumboLib` quantifier is a known failing case to fix
   first.

   Plan `8/plan-step8.md` splits the step into 8a (layout and migration, no change to what is
   trusted), 8b (verified exec library fns) and 8c (checkers that call libraries), each with its
   own commit and review. Codex's plan review (`codex-step8-review.md`: keep the split, 9 P2s and
   1 P3) is folded in as the plan's §5 revisions R1-R13.

   **8a implemented 2026-12-23** (plan §2 8a with R1-R7):
   - **Specs in `data_inv`.** Every library's spec fns are in `data_inv::libraries::<Lib>`
     (`src/libraries/<Lib>.rs`, overwritten). Each GUMBO `spec` method's
     `<f>__developer_verus` is a preserved file of its own,
     `src/libraries/<Lib>/<f>.developer_verus.rs`, next to a preserved `helpers.rs` for the
     developer's own helpers and `use`s; the module `include!`s them. A spec method added later
     now gets its file. `data_inv` is generated when the model has data invariants or libraries
     (G5 narrowed), and data_inv no longer rejects invariants that call libraries;
     `data_inv_exec`'s checkers still do (8c). A package named `libraries` with data invariants
     is a positioned error.
   - **Library call paths by context** (R1; `SlangExpUtil.libraryCallPrefix`, chosen through the
     store): components, monitors and GUMBOX write `::<Lib>::f` / `::<Lib>::f_spec`, which also
     fixes the shadowing of a library crate by `use data::*;` when a package holds both data
     types and a library (rustc probe: E0425 before); inside `data_inv`,
     `crate::libraries::<Lib>::f_spec`; system proofs `data_inv::libraries::<Lib>::f_spec`.
   - **The library crate** keeps both regions of its `lib.rs`. The VERUS region holds
     `#[cfg(verus_keep_ghost)] pub use data_inv::libraries::<Lib>::{<the f_spec>, <the
     f__developer_verus>};` and the same `assume_specification`s as before (now through the
     re-export); the RUST region the exec fns and `include!`s of the preserved
     `src/<f>.developer_gumbox.rs` files (R5). Its `Cargo.toml` gets a `GUMBO CARGO DEPENDENCIES`
     region with `data_inv` and the callee libraries (R6), and it gets a `Makefile`; the system
     `verus` target runs `data_inv`, then the libraries in dependency order (R7).
   - **System proofs** depend on `data` and `data_inv` only (R2).
   - **Migration** (R3, R4, R6): a `RelocateResource` per library asks the writer, before it
     writes anything, to move each developer function still in an existing `lib.rs` into its
     file (`MarkerMigration.relocate`, pure). A function moves only if it is defined once outside
     the regions, inside the file's `verus!`, with a signature that starts its line and a `}`
     that ends the item; its docs and one-line attributes go along, and a comment naming its new
     file replaces it. One moving to `data_inv` may use nothing the file defines or imports (and
     the file may have no glob `use` but the generated ones). A function in both places is an
     error. If any move of a library fails, none of its affected files is written (above all
     no default `true` stub), and the error says what to move by hand. `codeMask` now reports an
     unterminated comment or literal. In manifests, an entry exactly as the region declares it
     (an older codegen's callee entry) moves into the region instead of being a hand-key error.
   - **Tests**: `GumboLibraryTests` (layout, paths, Makefile order, Verus on `data_inv`, the three
     libraries and a component, `make check`/`make build`; migrating the pre-step-8 `GumboLib`
     `lib.rs` of structs_arrays with developer edits, the region adoption in `Local`'s manifest,
     an idempotent rerun, and the failure cases with byte-for-byte preservation),
     `MarkerMigrationTests` (relocate's rules, the adoption), and `DataInvariantTests` (the
     library-calling invariant now fails only in `data_inv_exec`).
   - **Codex's implementation review** (`codex-step8a-impl-review.md`: 1 P1, 5 P2, all fixed;
     `8/review-fixes-8a.md`): a move is refused when an attribute or doc comment would stay
     behind (across blank lines or comments, or spanning lines), so a trust attribute can't pass
     to another item (P1); invariant clauses call `crate::libraries::<Lib>::f_spec`; the closure
     check reads aliased imports and refuses absolute paths to crates `data_inv` doesn't depend
     on and calls through a library crate's path; the writer preflights the regions of the moved
     source and the library manifest before any write; a failed move blocks every file that
     relies on it (the library's manifest and Makefile, `data_inv`'s library module and the
     declarations above it); TOML adoption keeps blanks inside quotes significant. Tests after
     the fixes: MarkerMigrationTests 30/30, GumboLibraryTests 15/15, DataInvariantTests 51/51,
     MicrokitTests 39/0/0/4.
   **8b implemented 2026-12-23** (plan §2 8b with R8-R10, R13):
   - **Verified library functions** (`GumboRustLibraryExec`). Every function of a library
     crate is, inside its `verus!` block, `pub fn f(..) -> (res: R) requires <D-Inv of each
     parameter> ensures res == f_spec(..), <D-Inv of res, split + summary>`, and Verus proves
     it. `assume_specification`, `LibraryBodyScan` and its selection are gone, so nothing about
     a library function is trusted. A body is the GUMBO expression in the machine types (R8):
     each arithmetic operation of the model is one in the program, so Verus reports an
     overflow, a division by zero or an out-of-range index that the parameters' invariants and
     the guards don't rule out. `&`, `|` and implications short-circuit. Sizes, indices and
     quantified variables are computed in i128. A GUMBO spec method's function delegates to the
     developer's `f__developer_gumbox`.
   - **Quantifiers** over an integer range are calls of a generated helper with a `while` loop.
     The helper takes every variable in scope, and requires, and keeps as a loop invariant, the
     function's `requires` plus the guards and enclosing ranges that dominate the quantifier
     (R9). Its `ensures` and loop invariant are the quantifier as `SlangExpUtil` renders it for
     the spec, the invariant over the part of the range done so far.
   - **Not verified, with a warning** (8b.4, Q1): a function the translation can't render
     (signed division and remainder, record or array equality, other quantifiers, unbounded
     integer parameters or results, floats, characters, strings, calls of anything but library
     functions and conversions), a recursive one, and one that calls such a function, keep
     GUMBOX's plain-Rust rendering in the RUST region, outside `verus!`.
   - **The developer's `__developer_gumbox` stub** of a library spec method gets `requires` the
     parameters' D-Inv and `ensures` the result's (R9). An existing stub keeps its contract; one
     whose result type has a D-Inv fails Verus until it ensures it.
   - **The observer** checks a dispatch's input and state D-Inv before its CEP_Pre, whose library
     calls require them; when they fail, CEP_Pre isn't evaluated (`CepPreSkippedInvalidPre`)
     (R10). Arguments that a contract builds or transforms are not covered: in unverified
     run-time code, such a call may break `f`'s `requires` (a run-time limitation of 8b).
   - **Standalone verification** (R13): a library's `make verus` runs `cargo-verus verify`, which
     also verifies the crates it depends on that are marked for verification (`data`,
     `data_inv`, the callee libraries), as the step-3 probe showed for components. No stamp
     files were needed.
   - **Tests**: `GumboLibraryTests` (20 before the review fixes): the verified functions and their paths, a guard
     that makes arithmetic safe (Collision's `Foreign::f`), the result name; new models
     `GumboLibrary/sysml-exec` (D-Inv-typed parameters and result, a quantifier whose body needs
     the D-Inv, a guarded unsigned division, a spec method's stub, signed division and its
     caller not verified) and `GumboLibrary/sysml-overflow` (Verus rejects `x + 1` on an
     unbounded i32); Verus on the library crates, and on a component that calls `next` with a
     port value (verifies) and with a value it built that breaks the D-Inv ("precondition not
     satisfied").
   - **Codex's implementation review** (`codex-step8b-impl-review.md`: 3 P2, 1 P3;
     `8/review-fixes-8b.md`): a quantifier's helper allocates its loop variable, bounds, result
     and own name fresh against the model's names; an integer-valued conditional whose branches
     the spec renders at different types is not verified; an inclusive range returns at its
     last value instead of incrementing past it (i128::MAX); inside a nested helper, quantified
     variables in scope render as `(<v> as int)` in spec text. Quantifiers over array elements
     stay unsupported: the spec rendering has none either. Tests: `GumboLibraryTests` 22, new
     codegen-only model `GumboLibrary/sysml-mixed`.
   **8c implemented 2026-12-23** (plan §2 8c with R11, R12):
   - **Checkers inline library calls** (R11; `GumboRustDataInvExec.renderClause`). A call of a
     GUMBO library function in an invariant is rendered as the function's body, its parameters
     bound to the arguments' checker values (i128 for integers, with their ranges), recursively
     through the functions it calls. The guards that dominate the call stay in force, so
     `count == 0 or per(count) <= 100` with `per(x) := 100 / x` verifies. An integer argument or
     result must fit its machine type, where the spec's cast is the identity; one that may not
     is a positioned error, as is a recursive library function. A record parameter's fields are
     selected through its type. `data_inv_exec` still depends only on `data` and `data_inv`.
   - **Spec methods** (R12): a call of a library spec method calls the developer's checker
     realization `crate::libraries::<Lib>::<f>__developer_checker(..)`, which `ensures res ==
     data_inv::libraries::<Lib>::<f>_spec(..)`, in a preserved file
     `data_inv_exec/src/libraries/<Lib>/<f>.developer_checker.rs` (default body `true`, right only
     for the default spec), included by an overwritten module per library. Only methods some
     invariant reaches get one, and only with a boolean result (the default body is `true`). A
     project whose developer edited `<f>__developer_verus` fails Verus on `data_inv_exec` until the
     checker realization matches it; nothing is trusted.
   - **Not in 8c:** quantifiers in checkers, in an invariant or in an inlined body (R11 mentions
     R9's helpers; the step-5 renderer has no quantifiers at all yet), and the optimization of
     calling the public library function where its `requires` holds.
   - **Tests**: `DataInvariantTests` (54 before the review fixes): model `DataInvariants/sysml-libcall` extended (a call
     inlined through another library function, a library function's own guard and the invariant's
     guard over an inlined division, a spec method's checker realization); Verus on `data_inv` and
     `data_inv_exec`, `make test` on a component (the harness runs the checkers), the inlined
     division without its guard fails ("division by zero"), and the library's own unguarded
     `per` fails Verus on its crate (8b); new codegen-only model `sysml-libcall-bad` (an argument
     that may not fit its parameter, a recursive library function: two positioned errors). The
     test-only reporter that downgraded the checker's call error is gone.
   - **Codex's implementation review** (`codex-step8c-impl-review.md`: 3 P2, 1 P3;
     `8/review-fixes-8c.md`): an argument that computes something is evaluated once into a local
     at the call site (`arg__<n>`), so a product's bound proof stays exec code; library parameter
     and result types are looked up normalized (`getTypeByPathOpt`, also in 8b's renderer); the
     invariant's `this` renders as `value` (no model: the SysML frontend doesn't resolve `this`
     in an invariant). New tests: a product argument, a developer checker realization that doesn't
     match an edited spec fails Verus until it does, the realization survives a rerun, and
     `D_Inv_Failure` names a library-calling clause. DataInvariantTests 55/55, GumboLibraryTests
     22/22, MicrokitTests 39/0/0/4.
9. Tests and models: `GumboTest/data-invariants` (floats: expect the lint error); Isolette
   (`Temp_i` etc.; run Verus on all components); firewall-simple
   (`StructuredEthernetMessage_i`, enum-only invariant); a SysML model with an indexed
   invariant; a nested-type model (SetPoint-over-Temp style, integer version) to exercise
   composition and the relational-witness fallback.

   **Done 2026-12-23** (plan `9/plan-step9.md`):
   - **Floats** (9a): `GumboTest/data-invariants` stays the JVM test it is: its system is empty,
     so under Microkit no type is touched and nothing is linted. New model
     `DataInvariants/sysml-floats` (a `Float_32` field with an invariant, carried by a port):
     the float lint error and no other error. The error points at `Float_32` in the AADL
     library, not at the field or the invariant.
   - **firewall-simple** (9b): in the INSPECTA model every port that carries
     `StructuredEthernetMessage_i` is commented out, so codegen never touches the type. New model
     `DataInvariants/sysml-firewall` with the same enums and the exact enum-only invariant on an
     event data port of a Rust producer and consumer: predicate, checker and witness, Verus on
     `data`, `data_inv`, `data_inv_exec` and both components, `make test` on the consumer.
   - **Isolette** (9c): Verus on every component at steps 7 and 8b (`7/inspecta`, `8/b6`): all
     verify except `thermostat_mt_dmf_dmf` and `thermostat_rt_drf_drf`, whose user code doesn't
     put its output data ports in `initialize` (O3's postcondition): a fix of the INSPECTA
     model's user code, not of codegen.
   - **Indexed invariants** (9d; plan section 9d with revisions V1-V14 after two plan reviews: a
     Claude subagent's in place of Codex, out of credits, then Codex's):
     - *Resolver.* `visitInvariant` now runs `ArrayIndexRewriter` like the other contracts, with
       the invariant's own type for its fields and `this`; quantified variables are scoped (two
       quantifiers may bind one name); an index yields its element's type, and a field selection
       keeps a rewritten receiver (`a#(i).f`, `(a#(i)).b#(j)`). Symbol collection skips the
       indexing types' fingerprint helpers, takes an index into an own array field like a field
       (the added `this` stripped) and visits only the receiver and index of one into a record
       value's field. An invariant on an array type is a positioned error, not a halt (a SysML
       model reaches it since plan step 32: the front end had dropped a GUMBO block on an Array
       part def without a message). A
       selection on an array other than `size` (e.g. `nonEmpty`) goes to the type checker; it had
       tripped an `assert`, and an unknown one (`temps.foo`) is the type checker's positioned error.
     - *Spec.* `value.temps[i]`, `.len()`, per-quantifier triggers, as before. An array operation
       other than `size` is a positioned error for Microkit (SlangExpUtil had asserted); the JVM
       platform takes it. An array's witness lemma hides its element's D-Inv before calling the
       element's lemma: Z3 otherwise unfolds the element's quantifiers (rlimit exceeded on
       `sysml-indexed`'s Rows). Fixed 2026-12-29: a record's lemma does the same for its fields'
       types. A doubly quantified clause on Grid over Rows' Readings (`AllCells`, now in
       `sysml-indexed`) left `lemma_Grid_witness_inv` with Rows' D-Inv unfolded down to Reading's
       dozen quantified clauses: rlimit exceeded or a Z3 crash ("Got too many empty lines!"),
       which failed every crate that depends on `data_inv`. Every nested witness's D-Inv is now
       hidden once, before the calls, except for a type the witness also writes out
       (`Witness.inlinedWitnesses`: a clause constrains a path into it, e.g. `sysml-witness`'s
       Parent `third.n >= 7` gives `third: Child { n: 7, k: 2 }`), whose D-Inv no lemma gives:
       hiding Child's there fails Parent's lemma (postcondition not satisfied). A candidate's
       editable `<T>.witness.rs` can write out such a value too, which codegen can't see (Codex's
       review): the hide stays (Grid's witness is a candidate), and the value's D-Inv is the
       developer's to give through `lemma_<T>_witness_hint`'s `ensures`, where it is visible; the
       lemma's comment lists the hidden types and the hint file says so (`sysml-witness`'s Wrapper:
       the Verus test writes out `Child { n: 7, k: 2 }`, which fails until the hint ensures its
       D-Inv). Still open: `data_inv_exec`'s record checkers don't hide their fields' D-Invs (they
       verified on the probe; Codex: a robustness follow-up).
     - *Checkers.* An index is `<array>[(<i128>) as usize]`, Verus proving it in bounds from the
       guards and ranges (O6); a literal one outside the array is a positioned error (rustc would
       reject it). `size` is the array's dimension. A field of any rendered record can be selected.
       A quantifier over an integer range directly in an invariant is a helper per quantifier
       (8b's loop shapes, i128), taking `value` and the enclosing quantified variables, requiring
       and keeping as loop invariants the guards and ranges that dominate it, its contract the
       quantifier as data_inv states it. Positioned errors: a quantifier in an inlined library
       body (V1), a quantified variable shadowing an enclosing one (V10: its bound would be
       captured) or named `value`, and a quantifier whose variable is in no index or library call
       outside nested quantifiers (V12: the generator's rule, not Verus's; since 2026-12-31 such a
       quantifier may get a root trigger instead, see "Nested quantifiers" below), and a range whose bounds aren't of type `Z`
       (V14; data_inv's variable is an `int`, which a machine-typed use would mistype). A helper's
       name extends the clause checker's, made unique among the module's functions (V9; e.g. a
       clause `X__q0` beside a quantified `X`). An array's checker hides its elements' D-Inv
       (`hide(..)`): element clauses like `a[i] <= a[i + 1]` otherwise send Z3 into a matching loop.
     - *Limits.* Quantifier ranges over `Z` only (literals, `size`; others are a positioned error):
       a machine-typed field can't bound one (`S32` - `Z`, `.toZ` rejected for Microkit). Of the
       array operations only `size`. (The SysML parser dropped the first index and the field of an
       unparenthesized `a#(i).b#(j)`, so the models wrote `(a#(i)).b#(j)`; it keeps both since the
       hamr/sysml update of 2026-12-26, and `sysml-indexed` writes `rows#(1).temps#(2)` since plan
       step 32.) A quantifier needs an index or call on its own variable (V12), or a root trigger
       (below).
     - *Tests.* Models `sysml-indexed` (constant and quantified indices, `size`, `exists`, a guard
       keeping the index in bounds, an empty range, sibling binders, a nested quantifier, an index
       into an array in an array's element, a record declared before its array, guards from `|`
       and both branches of `if` that nested helpers require, an indexed field in an inlined
       library function, a clause named like a helper), `sysml-indexed-bad` (the six checker
       errors, and `nonEmpty` and `isEmpty`) and `sysml-array-inv` (an array type's invariant,
       the annex moved there in memory), their AIR from this checkout's frontend (the old
       sireum.jar rejects them before writing AIR); DataInvariantTests: data_inv, checkers,
       `D_Inv_Failure`, Verus on `data`, `data_inv`, `data_inv_exec` and a component, `make test`,
       an unguarded index failing Verus ("index in bounds"), JVM-platform runs of both models.
     - *Implementation review* (Codex, `codex-step9-impl-review.md`): array selections other than
       `size` crashed the resolver; helper names could collide with clause checkers (V9 had
       promised otherwise); machine-integer ranges weren't rejected (V14); four acceptance cases
       were missing. All fixed as above; the richer model then exposed the witness lemma's rlimit.
   - **Nested types and the relational witness** (9e): covered by `sysml-witness` (Band, Parent,
     Top3), `sysml-contracts` (Band over Temp) and `DataInvariants/sysml` (Reading over an array
     of Temp).

After the plan: nested data invariants in component contexts (2026-12-30), §4.7.

**Nested quantifiers (2026-12-31, plan step 25).** A data invariant's quantifier whose variable
is indexed only inside a quantifier nested in it, `(0 .. 1) -> forAll {in i; (0 .. 2) -> forAll
{in j; rows#(i).cells#(j).v <= 50 [i32]}}`, used to be a positioned error (V12: Verus can't infer
its trigger, and the redundant outer conjunct `rows#(i).x >= ..` was the workaround). It now gets
a generated root trigger, the same in `data_inv` and in `data_inv_exec`'s helper contracts:
`forall|i:int| #![trigger value.rows[i]] 0 <= i <= 1 ==> forall|j:int| ..`.
- *Selection* (`SlangExpUtil.nestedTriggerOpt`). Only for a quantifier in a data invariant (Verus)
  that has no trigger at its own level (`ownLevelTrigger`, today's `TriggerScan`), so every shape
  accepted before renders as before. The candidate is the first *path* indexed last by the
  variable itself: `this` or a field, then field selections and indices by integer literals, the
  variable, or an enclosing quantifier's variable (in a helper's contract, the cast `(x as int)`
  of one, which the caller names), after unwrapping the indexing type's fingerprint call. No
  calls, no arithmetic (`temps#(i + j)` gives none), no variable of a quantifier nested in the
  body.
- *Where the candidate may be (term availability, D6').* The search walks boolean positions only
  where every branch that refutes the outer `forall` (or witnesses the outer `exists`) at an index
  evaluates them, so the candidate becomes ground there: a nested quantifier of the same kind
  (its bounds, then its body; its variable is skolemized along with the outer one); under
  `forall` the right operand of `implies` and `|`; under `exists` both operands of `&`; an `if`
  whose branches give the same candidate. Anything else that is not logical is a leaf, searched
  through comparisons, arithmetic, unary minus, field selections and indices, but not into a
  quantifier, a logical operator, `!`, an `if` or a call. Not accepted, so still the positioned
  error, now "has no trigger the generator supports": mixed `forall`/`exists` (also below a
  same-kind prefix: negating the outer one leaves the candidate under the inner binder),
  `forall` over `A & N`, `exists` over `A | N` or `A implies N`, a one-sided `if`, an inner
  quantifier under `!` or in an antecedent, no path.
- *Rendering.* A binder with a root trigger gets no inline trigger (R2): its trigger and body are
  rendered with inference at its level off, so the bounds of a nested quantifier (rendered in
  that state) don't wrap the nested quantifier in `#[trigger]`. Inside such a body, a nested
  quantifier's inline trigger goes only on an operand that is a path indexed by that
  quantifier's own variable (D5, `isInlineTriggerTerm`). Otherwise Verus would give
  `#[trigger] value.rows[i].cells[0].v` to the outer binder and infer none for `j`. The check
  resolves the index, so an array field that only shares the variable's name doesn't count. A bare
  variable, a comparison or a `size` would not be a valid trigger: in `(size(rows#(i).cells) > j)
  implies ..`, the trigger goes on the consequent's cell. The index may be arithmetic over the
  variable (`cells#(j + 1)`). Verus takes arithmetic in a manual trigger, but its automatic choice
  skips such a term, so this one needs the manual trigger. A quantifier whose variable reaches a
  GUMBO library or subclause function call only through a conversion or arithmetic
  (`f((j + 1).toS32)`) gets the call as its root trigger (plan step 28, "Calls as triggers" below). A
  call whose arguments use the variable only inside an index (`Lib::f(rows#(j + 1))` as a data
  invariant's whole body, or under `!` or an `if`) still gets none: no inline trigger (it is not an
  operand) and no call trigger, and Verus finds none. The operand alone decides, not the
  inference flags of the enclosing rendering, so a checker helper that states such a nested
  quantifier on its own picks the same operand. That helper is told it is inside a root-triggered
  body, and its contract then matches data_inv's text.
- *Proofs.* `data_inv`, the checkers' helpers (three levels included), components and getter
  clients verify with only the root triggers. Existential clauses still need a ground term for
  their witness (P-A, a separate problem): in a witness lemma the developer names a cell in the
  hint's `ensures`, and a client constructing a value asserts one. Step 26's wrappers keep a
  loop-prone inner type opaque at the outer type's ports, so a false client assertion about the
  outer type's own nested clauses fails as an ordinary assertion.
- *Tests.* `sysml-nested-quant` (every accepted shape, D5's cases: both operand orders, guards that
  are not triggers in both orders, an inner variable named like the array field it indexes,
  arithmetic in its index with each of `+ - * / %`; empty outer and inner ranges; three levels; a
  loop-prone inner type), `sysml-indexed-bad` (the shapes that get none). GUMBO's ranges are inclusive; the exclusive bounds of the checkers' loop
  invariants carry the root triggers too. DataInvariantTests: every Grid clause's text, the helpers'
  contracts, that no inline trigger is on a bare variable or a comparison, Verus on every crate
  and on client edits (getter facts, a false assertion within a bound, a statically proved put and
  its failing control, a checker-guarded put), the host checkers.
- *Later, explicit GUMBO triggers* (D7): a written trigger would replace the generated one for its
  binder (and suppress that binder's inline triggers), with one representation and validation for
  both crates; it would not make a clause checkable that the walk rejects.

**Calls as triggers (2026-12-31, plan step 28).** A quantified variable is a Z (`int` in Verus). In a
Microkit model it reaches a GUMBO function only through a conversion: a machine-typed parameter can't take
it, and an unbounded `Integer` parameter is rejected for Microkit. The conversion renders as a cast, `f_spec(((j + 1) as i32))`, and Verus's automatic
trigger choice skips a term with a cast, as it skips one with arithmetic, so such a quantifier had no trigger
("could not automatically infer triggers"), even for a plain `j.toS32`. One library function body like that
made the whole `data_inv` crate fail. Data invariants can't have the shape (their checker rejects a conversion
of a Z); thread contracts, integration constraints and library and subclause function bodies can.

- *Rule* (`SlangExpUtil`, the QuantRange case of `rewriteExpHL` and `callTriggerOpt`). A Verus quantifier
  over `v` gets `#![trigger (<call>)]` when (Z1) it has no root trigger and no inline trigger placed while its
  body was rendered, at any depth, names `v` (Verus gives an inline trigger to the innermost quantifier whose
  variable it names, so one in v's body that names only an outer variable is that variable's); (Z2) at its own
  level (its body without the bodies of nested quantifiers, their bounds included) every occurrence of `v`
  inside a call's or an index's argument lies under arithmetic or a conversion, so Verus has no term of its own
  (an index `a#(j)`, or a plain argument of any call, keeps today's rendering); and (Z3) a GUMBO library or
  subclause function call at that level has an argument that uses `v` (through conversions too) and only
  arguments that may be in a trigger: integer literals, `v`, the enclosing quantifiers' variables, a function's
  own parameters, arithmetic and conversions to a machine type over these, and, in a data invariant only, paths
  from the value. The first such call in source order is the trigger, rendered as the body renders it.
- *Rendering.* The trigger is parenthesized: Verus reads `#![trigger ::CallLib::f(..)]` as the path
  `trigger::CallLib::f`. Z fires only where today's output has no manual trigger for `v` and no term Verus would
  choose, so everything Verus accepted before renders as before.
- *Limits.* A quantifier whose variable occurs, at its own level, only inside the bodies of nested quantifiers
  (`forall i; forall j; f((i + j).toS32)` in a thread contract: `j` gets the call, `i` nothing; step 25's root
  triggers are for data invariants); an argument outside Z3's list (an `if`, a comparison, a nested call, an
  enum or Boolean literal), although Verus would take some of these; a path in a thread contract (it renders as
  `self.x`, `old(self).x` or a port's substitution) or from a function's parameter; a call of a function other
  than a library's or the thread's own; a call whose arguments use the variable only inside an index. A library function with such a quantifier gets no verified exec version, as before. Found while
  testing: a library's conversions of a Z (`(j + 1).toS32`) resolved only if a library signature named an array
  type ("'toS32' is not a member of type 'Z'" otherwise); fixed by plan step 29, below.
- *Tests.* `sysml-call-trigger`: a library's function bodies (one with the function's parameter in the trigger),
  a producer's guarantees (every arithmetic operator, unary minus, a plain conversion, two calls, an operand, a
  guard, a subclause function, a call inside a call's argument, an enclosing variable in the inner quantifier's
  trigger, siblings), a consumer's assumes (exists, an empty range, a spec function a client relies on) and
  controls that keep today's rendering (an index by the variable, an inline trigger that names it, Verus's own
  term outside any operand, same-named siblings of which the first keeps its inline trigger, an inline trigger
  that names only the outer variable), integration constraints with a port substitution, and a limits thread. DataInvariantTests: every clause's text; Verus on the library and both threads; a client that
  proves a fact through the call trigger and a false one that fails as an assertion; the limits thread still
  fails trigger inference.

**Conversions without arrays (2026-12-31, plan step 29).** Slang's Z and machine integers have no widening or
narrowing members (S8 has no `toS16`, Z no `toS32`; only `toZ` is native), so the resolver writes a GUMBO
conversion of a typed operand as a call:
`v.toS16` becomes `conversions.S8.toS16(v)` and `(j + 1).toS32` becomes `conversions.Z.toS32(j + 1)`
(`ArrayIndexRewriter`, which also wraps bounded indices in their helpers). It used to run only once a model had
built an array type (`modelContainsBoundArrays`, set as a side effect), so in a model without arrays every
conversion but a native `toZ` failed with "'toS32' is not a member of type 'Z'" (thread contracts, integration constraints,
library and subclause function bodies, data invariants). The SysML front end also resolves every library in
each root it instantiates, including `System_Instance` (the library's `HAMR::System`, with no parts), whose
types are only the base types and the types library signatures name: there a library body's conversion failed
unless a signature named an array type, and the error aborted the run.

- *Rule* (`GclResolver.rewriteIndicesAndConversions`, formerly `rewriteArrayIndices`). The rewriter runs on
  every expression of every model; the flag is gone. Its type lookups are total: a parameter, quantified
  variable or function result whose type the model does not have leaves no type (no conversion of it is
  rewritten, and the type checker reports it), and still shadows a port or state variable of the same name. A
  quantified variable takes its range's type from the lower bound where the rewriting can tell it: an identifier
  (a port, state variable, parameter, datatype field or enclosing variable) of a base type (`lo .. hi` over S32
  ports binds an S32), a conversion's target (`v.toS64 .. ` binds an S64), a typed literal's; else a Z, as before
  (a compound bound such as `size(nm)` or `a + b` need not have the type its rewriting leaves).
- *Behaviour changes* (no checked-in model has one): in a model without arrays, a typed operand's `x.toZ`
  becomes `conversions.S32.toZ(x)` (the JVM text changes, same meaning; Microkit reports its positioned
  "Unbounded integer string interpolates" error rather than halting), and every other conversion now resolves.
  A quantified variable whose range starts at an identifier of a base type or at a conversion is no longer a Z.
- *Limits.* Composition property bindings bypassed the rewriter (`visitPropertyBinding`), so conversions (and
  bounded indices) there failed in every model; fixed by plan step 30, below. `System_Instance` resolves the libraries against the types their
  signatures name, so a library body that names another type may still fail there. The ROS2 GUMBOX translators
  and SysVC were not traced for conversions in array-free models (the resolver failed before them, so this is no
  regression). The SysML front end writes any `Array_Size_Kind` as `Fixed`; an unbounded array is one with
  neither Dimensions nor Array_Size_Kind.
- *Tests.* DataInvariantTests: `sysml-widen-noarray` (a port's, a field's, a quantified variable's as a library
  call's argument, a library call result's, a state variable's pre-state and MustSend's conversions, a subclause
  function, library bodies, a target no port or field uses, an integration assume): Microkit and GUMBOX text,
  Verus on the library and both threads with a bound the conversion doesn't give failing, and the JVM text;
  `sysml-widen-noarray-inv` (data invariants): the JVM text and Microkit's positioned errors;
  `sysml-unbounded`: indices of unbounded arrays, and variables over a port range, a conversions' range and a
  String's sizes (JVM). `sysml-call-trigger`
  no longer needs an array-typed library function. hamr/sysml TestFrontEnd_GumboResolverCrashes
  (`conversion-noarray`): a library body and a thread's assumes in a model without arrays resolve in every root.

**Conversions and indices in composition properties (2027-01-01, plan step 30).** A composition property's
binding expressions were type checked directly (`visitPropertyBinding`), without the rewriting every other GUMBO
expression gets, and the rewriter could not have typed their names anyway: they are the composition's aliases
(`p_lvl = prod.lvl`, `c_best = cons.best`), which are vars of the system, not ports, state variables, parameters,
quantified variables or function results. So every conversion but a native `toZ` ("'toS64' is not a member of
type 'S32'"; a quantified variable's, "'toS32' is not a member of type 'Z'") and every bounded index ("Expecting
type 'NestedVC.Cells.I', but 'Z' found") failed there, in every model: in a SysML model the front end failed, and
from AIR, codegen (Microkit and JVM).

- *Rule.* While declaring a system's aliases the resolver records each one's AADL type
  (`compositionAliasTypes`, by system classifier, since aliases live in their system's namespace): a data or
  event data port alias's payload type, a state variable alias's type; an event port alias has none.
  `visitPropertyBinding` rewrites the expression first (`rewriteIndicesAndConversions` with those types, into a
  reporter of its own as `visitInvariant` does, returning the binding unchanged on a rewriting error), then type
  checks it. `ArrayIndexRewriter` looks a name up among the aliases after parameters and quantified variables,
  which shadow it as in the type checker. An event data port alias's payload reference is unwrapped after type
  checking (`alias.get`), so the unwrapping lands inside the conversion: `c_ext.v.toS64` renders as
  `((st.c_ext.unwrap().v) as i64)`.
- *Behaviour changes.* A quantified variable spelled like an event or event data port alias stays the variable:
  symbol collection (`SymbolFinder.isOptionalAlias`) takes an identifier for such an alias only if it resolved to
  the system's var, not a local, where it used to match the spelling alone and render `c_ext.unwrap()`. An alias
  named like another declaration of its system, such as one of its GUMBO functions (declared first), is an error
  ("Alias 'level' in composition 'nominal' has the name of another declaration of system ..."); it used to be
  left undeclared, so a property naming it resolved to the function. Symbol collection for a binding gets the
  system's own functions too (`gclMethods`, as for a thread's clauses); the rewriter already found them by scope.
- *Limits.* The resolver's other composition state was not kept by system: a component alias name kept its
  first binding across systems (`resolvedComponentAliasMap`), and the event-alias sets
  (`optionalCompositionAliases`, `outgoingCompositionAliasPorts`) were by name; fixed by plan step 31, below.
  The JVM platform renders no composition property; the resolver accepting them is all it needs.
- *Tests.* DataInvariantTests: `sysml-sysvc-conv` (a port's field, a quantified variable as a library call's
  argument, a library function's and a system function's results, a state variable's field, an incoming event
  data port's payload, MustSend's value on an outgoing one, indices with and without a conversion, a quantified
  variable's indices, and a quantified variable spelled like an event data port alias): the system assertions'
  and the observers' text, Verus on the system proof (with Level's and Row's bounds edited, one failing VC each)
  and `cargo-verus verify` on the observers, and the JVM. hamr/sysml TestFrontEnd_GumboResolverCrashes:
  `composition-conversion` (without arrays: the same kinds of alias, an alias reused by a second composition, a
  subsystem whose composition gives an alias name another type) and `composition-alias-clash` (the error).

**Composition aliases of two systems (2027-01-01, plan step 31).** Aliases live in their system's namespace,
but the resolver kept three tables of them across systems. A component alias name kept its first binding
(`resolvedComponentAliasMap`), and a port or state variable alias path resolves through the component aliases,
so when a subsystem's composition reused the root's component alias name (`prod`), the root's port aliases
resolved through the subsystem's thread and failed ("Could not resolve port alias 'p_lvl' to a port at path
sub.sprodp.sprod.lvl"), or, were the thread types the same, bound silently to the subsystem's ports. The event
and event data port alias names (`optionalCompositionAliases`) and the outgoing ones with their ports
(`outgoingCompositionAliasPorts`) were sets over every system, so a root data port alias named like a
subsystem's event data port alias was unwrapped (`st.p_lvl.unwrap().v`, which does not compile: the field is no
Option), and `MustSend` on a root alias of an incoming port was accepted when a subsystem gave that name to an
outgoing one.

- *Rule.* `buildInfoObjectForSystem` resolves a system's port and state variable alias paths through that
  system's own component aliases (a local table; a name's first binding, as before). The event-alias tables are
  by system classifier, like `compositionAliasTypes`, and `visitPropertyBinding` passes symbol collection its
  system's entries. The store (`putResolvedComponentAliasMap`) gets the root system's component aliases only:
  its readers, the Microkit system proof, observers and linter, cover the root system's compositions only
  (`VCGenerator.getCompositions`).
- *Names in the system proof.* A thread's name there (its contract module, write frames, actions, fire predicate,
  trusted records and integration VCs) is the root's component alias of it; else its identifier, unless another
  unaliased thread has that identifier or a name generated from it (`n_fire`, `n_action_<entry>`, the write
  frames', the trusted records') is another thread's, in which case its component id path (`sub_sprodp_prod`),
  with a numeric suffix until none of its generated names is taken (`VerusVCSerializer.componentNames`, the
  allocation itself `allocateComponentNames`). The generated names of the aliases are taken first; the aliases
  themselves are kept even should theirs overlap. The proof used to name an unaliased thread by its identifier
  unchecked, and, through the leaked aliases, a subsystem's thread by the subsystem's alias of it: without this
  rule, a subsystem thread named `prod` that the subsystem aliases `sp` would have given a second `prod_fire` next
  to the root's alias `prod`, and a fallback name could have given a fire predicate named like another thread's
  action (both found by the Codex reviews).
- *Behaviour changes.* Each case above now resolves as written; `MustSend` checks the port its own system's alias
  names. The root's proof names a subsystem's thread by the rule above, no longer by the subsystem's alias of it
  (`sp_fire` becomes `sprod_fire`, or `sub_sprodp_prod_fire` when its identifier is taken). Over the 89 checked-in
  GUMBO AIR files (Microkit with runtime monitoring, and JVM), the output is byte-identical to the previous
  core's, and the same 37 runs fail on both (models that are not Microkit models, or are meant to fail).
- *Limits.* A subsystem's composition gets no system proof, observer or lint on Microkit (as before). State
  fields are named as before (an alias, a unique port or state variable name, or a prefixed one made unique).
- *Tests.* DataInvariantTests: `sysml-sysvc-subsys` (the subsystem reuses the root's component alias name `prod`
  for its own thread, itself named `prod`, and gives `p_lvl` an event data port): the root's assertions and
  observers read its data port alias directly, its proof names the subsystem's thread `sub_sprodp_prod` (one
  `prod_fire`), Verus verifies the system proof (with Level's bound edited, one failing VC) and the observers,
  and the JVM generates; `allocateComponentNames` on its own: no collision, a thread named like a root alias, a
  fallback whose fire predicate would be a root alias's action, and two unaliased threads with one identifier, each
  checked for generated names shared between threads. hamr/sysml TestFrontEnd_GumboResolverCrashes
  (`composition-per-system`: a reused component alias name, and `a` and `e_out` each a data port alias in one
  system and an event data port alias in the other, resolved text by system) and TestFrontEnd_GumboLints
  (`composition-send-other-system-alias`: MustSend on an incoming alias whose name a subsystem gives an outgoing
  port, rejected).

**GUMBO on an Array part def (2027-01-01, plan step 32).** The SysML front end dropped a GUMBO block on an AADL
Array part def without a message (`Instantiate`: an array's component got its array properties and no annexes), so
a data invariant written there was silently lost, where an AADL model gets GclResolver's positioned error (plan
step 9d).

- *Rule.* Every component's GUMBO annexes, an array's included, come from one place (`Instantiate.gumboAnnexes`: the
  part def's and its ancestors' GUMBO blocks, as structs and other components had them), so an array keeps its
  block as its GUMBO annex. The exception is an enum-wrapping data def (below; an error since plan step 33). The data types `processDatatype` is
  instantiating are recorded (`datatypesInProgress`, by the outermost instantiation of each), and a block that names
  one of them (its own type, or a type that holds it) counts it as resolved instead of instantiating it again.
  Without that, a block naming its own type (a function's parameter or result, a state variable) instantiated the
  type again until the stack overflowed: a struct's already, and an array's once its block was kept (found by the
  Codex review).
- *Behaviour changes.* A GUMBO block on an Array part def is now GclResolver's positioned error at the part def ("A
  data invariant on the array type ... is not supported; put it on a record that holds the array"), reported by the
  front end, which then gives no AIR. A data type's block that names its own type is GclResolver's positioned error
  (for a struct's function "Not expecting a data component to have GUMBO methods"), no longer a stack overflow. Of
  the 938 SysML files under hamr/ (the INSPECTA models and both test trees included), only the two new test models
  (`array-invariant`, `self-typed-subclause`) have a block on an array, so no other model changes.
- *Limits.* An enum-wrapping data def (`processEnumWrapper`: AIR names one with no property of its own by its enum
  def) still dropped its GUMBO blocks without a message; GclResolver would reject them ("GCL subclauses cannot be
  attached to enum definitions"). Since plan step 33 such a block is the front end's error (next entry). A data type that contains itself still recurses
  without end, as before: an array whose base type holds the array overflows the stack, and a struct with a field
  of its own type runs for minutes without ending (each level lengthens the instance path that
  `getActualProcessorBindings` walks). The front end does not check data types for cycles
  (`TypeHierarchy.checkCyclic` is a TODO); the record above covers only the names in GUMBO blocks, so that such a
  type is not given AIR silently (the follow-up review).
- *Tests.* hamr/sysml TestFrontEnd_GumboLints (`array-invariant`: exactly that error, at the part def) and
  TestFrontEnd_GumboResolverCrashes (`self-typed-subclause`: an array's state variable and functions naming its own
  type and a struct that holds it, reached through that struct's field, and a struct's function naming its own
  type; exactly the two positioned errors). DataInvariantTests' `sysml-array-inv` still moves the annex in memory,
  as an AADL model could have it (its comment says why). `sysml-indexed`'s Corner drops its parenthesized
  workaround; both models' AIR regenerated (equal to the previous AIR but for positions).

**GUMBO on an enum-wrapping data def (2027-01-01, plan step 33).** A data def whose only member is a `value`
typed by an enum def (`Instantiate.wrappedEnumH`) is that enumeration in AIR: one with no property of its own is the
enum def itself (its classifier is the enum def's), one with properties of its own (e.g. Native_Name) a data
component of its own. Either way its component had no annexes, so a GUMBO block on it was dropped without a message,
where an AADL model gets GclResolver's error for a GCL subclause on an enumeration.

- *Rule.* A used enum wrapper with a GUMBO block, its own or an ancestor's, in any section (invariants, functions,
  state), is the front end's error at the wrapper's part def: "A GUMBO block on P::Data_E is not supported: it wraps
  the enum def P::E, and GCL subclauses cannot be attached to enum definitions", with "(inherited from P::Base)" after
  the wrapper's name when a block comes from an ancestor (`Instantiate.checkEnumWrapperGumbo`, called first in
  `processEnumWrapper`). It is reported once per wrapper (`enumWrappersChecked`, kept over all system roots, since
  each root instantiates the wrapper again) and only for a wrapper that is used, like the array error; the check
  only reads the part defs (`gumboBlocks`, the ancestor walk that `gumboAnnexes` also uses), so nothing a block names
  is instantiated. The instantiation error stops the front end before it resolves the models: no AIR.
- *Rejected.* Keeping the block on the component for GclResolver to report: a wrapper with no property of its own is
  the shared enum def, so the block would land there and the error would blame the enum def (and enum components have
  no source position); a block stopping the wrapper from collapsing into its enum def would give it an AIR name of its
  own only for GclResolver to reject; invariants on enums would be a new feature, which AADL does not have either.
- *Behaviour changes.* None for a model without such a block: no `.sysml` file under hamr/ but the new lint model has
  one.
- *Limits.* A GUMBO block in an enum def's own body gets only the stipe warning "Annotation attached to enums are not
  currently handled" (`GlobalDeclarationResolver`), and one in an enum value's body is dropped without a message
  (declaration resolution reads only the value's name); `TypeInfo.EnumDefinition` keeps neither, so the wrapper
  check cannot see them. Both are follow-ups. Instantiation errors print their prefix twice ("Instantiation Error:
  Instantiation Error: ...", `reportErrorH` and `reportError` both add it), this one included.
- *Tests.* hamr/sysml TestFrontEnd_GumboLints `enum-wrapper-gumbo`: wrappers with no property of their own, with
  Native_Name, with an inherited block, with functions only (naming its own type) and with a state variable only (of
  its own type), all used by two systems, an unused wrapper with a block, and a wrapper with a block that only the
  rejected blocks name (it would be reported if the check instantiated what they name); exactly five errors, one at
  each used wrapper's part def, and no models.

Each step gets a review round before the next (Claude implements, Codex reviews).
