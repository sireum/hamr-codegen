# HAMR Codegen To Do

Planned work too small to need its own design document. Each entry says what is wanted, why, and
enough of the design to start from. When an entry grows open questions that need several rounds,
move it to its own `*-design.md` in this folder and leave a one-line pointer here. Delete an entry
once it is done; the changelog records it. Add each new entry to the contents below.

## Contents

- [Should `--system-testing` gate the JVM/Slang system tests too?](#should---system-testing-gate-the-jvmslang-system-tests-too)
  (proposed 2026-10-30)
- [System tests: warn about incomplete setup, and offer isolated runs](SystemTestIsolation-design.md)
  (proposed 2026-10-30; moved to its own design document 2026-11-20, milestone 1 ready)
- [ROS 2 Python nodes: incorporating Cat's pull requests](Ros2PythonNodes-design.md)
  (design accepted 2026-12-01; milestones 1-7 done 2026-12-07; follow-ups below)
- [Tag generated Verus contract clauses with their GUMBO ids (`proof_note`)](#tag-generated-verus-contract-clauses-with-their-gumbo-ids-proof_note)
  (proposed 2026-11-10; verus-lang/verus#3583 fixed upstream, waits on the Verus bump below)
- [ROS 2 platform-provided topic remaps: follow-ups](#ros-2-platform-provided-topic-remaps-follow-ups)
  (2026-12-14; the remaps themselves are done, C13)
- [micro-ROS: an in port with several topics hears only the first](#micro-ros-an-in-port-with-several-topics-hears-only-the-first)
- [Microkit dependency updates held back by upstream](#microkit-dependency-updates-held-back-by-upstream)
  (2026-12-07; R2U2 added and every blocker rechecked 2026-12-10, none has moved)
- Toolchain findings from the RASE experiments (proposed 2026-11-18):
  - [Notices on successful runs that look like problems](#notices-on-successful-runs-that-look-like-problems)
  - [System tests: injecting a data port for one consumer of a fan-out](#system-tests-injecting-a-data-port-for-one-consumer-of-a-fan-out)
- Bugs found by the robust-parsers Phase 0 inventory (proposed 2026-12-14):
  - [Microkit Makefile: a flags assignment that make reads as a recipe line](#microkit-makefile-a-flags-assignment-that-make-reads-as-a-recipe-line)
  - [hamr/sysml: lost lexer errors, an empty-annex crash, and a tree despite errors](#hamrsysml-lost-lexer-errors-an-empty-annex-crash-and-a-tree-despite-errors)
  - [Unescaped text in generated doc comments and JSON](#unescaped-text-in-generated-doc-comments-and-json)
  - [`ReportUtil.parseAadl` misses components and mixes up library annexes](#reportutilparseaadl-misses-components-and-mixes-up-library-annexes)
  - [Rust reporting parser: positions drift after skipped constructs](#rust-reporting-parser-positions-drift-after-skipped-constructs) (found 2026-12-15 by the Phase 1 parity test)

## Should `--system-testing` gate the JVM/Slang system tests too?

### What

Decide whether the JVM/Slang (arsit) path should take its system-test scaffolding from the
opt-in `--system-testing` option, as the Microkit path now does, rather than from
`--runtime-monitoring`.

### Why

`--system-testing` (in the CAmkES/Microkit option group, off by default) replaced the
`ENABLE_TEST_SCHEDULER` experimental option and currently affects only Microkit; codegen warns
and ignores it on other platforms. On the JVM, the system-test scaffolding -- the
`SystemTestSuite`, each component's `*_SystemTestAPI` and the user-editable `SystemTests.scala`
(`GumboXRuntimeMonitoring.genSystemTestSuite` / `genSystemTest`, gated in `GumboXPlugin`) -- is
generated only under `--runtime-monitoring`, so a user who wants system tests gets the runtime
monitor as well, and vice versa. Microkit separated the two (TestScheduler-design.md, D22).

### Design

To investigate first:

- What `--runtime-monitoring` adds to a JVM deployment beyond the system-test scaffolding (the
  monitor GUI, the per-dispatch GUMBOX checks), and whether any of it is needed by the system
  tests themselves.
- Whether the scaffolding is cheap and harmless enough on the JVM to generate unconditionally,
  which would make an option unnecessary there.
- If an option is wanted: move `--system-testing` out of the CAmkES/Microkit group into the
  common options, gate `genSystemTestSuite` / the `*_SystemTestAPI` on it, and keep
  `--runtime-monitoring` for the monitor alone -- noting that existing JVM projects that rely on
  `--runtime-monitoring` for their system tests would need the new option added.

## System tests: warn about incomplete setup, and offer isolated runs

Moved to [SystemTestIsolation-design.md](SystemTestIsolation-design.md) (reviewed 2026-11-20).
Its milestone 1, exact test matching and `run-tests.cmd --isolate`, is ready to implement.

## ROS 2 Python nodes: incorporating Cat's pull requests

Designed in [Ros2PythonNodes-design.md](Ros2PythonNodes-design.md) (accepted 2026-12-01): port
the Python node generator from sireum/hamr-codegen#5 and sireum/hamr-codegen-test#2 onto master,
fixing its runtime and generation defects, so `--ros2-nodes-language Python` works. Milestones 1
to 7 are done and on master (2026-12-07); the follow-ups below remain.

**Follow-up from milestone 3: event absence in C++ periodic nodes.** A Python periodic node consumes
an event or event-data input in the dispatch that sees it, so `get_<port>` returns `None` when
nothing arrived since the last dispatch (decided 2026-12-01). The C++ periodic nodes, lax and
strict, still show the last value at every dispatch, so absence cannot be detected, and a strict
`get_<port>` on an event-data port before its first arrival reads the front of an empty queue
(`Generator.genCppGetApplicationInValue`). Incoming data ports no longer have that problem: since
2026-12-08 every node gives them a default value before `initialize()` (codegen `c7717255`). The
C++ needs the Python semantics for event and event-data ports, with an empty getter expressed as
`std::optional` or a separate has-event check.

**Follow-up from milestone 4: arrival order in lax Python nodes.** Lax handlers run on the
multi-threaded executor in one reentrant callback group, in both languages, so neither promises
that a port's arrivals are handled in order. In the milestone 4 running graphs
(`ros2-tools/topic_parity_test.py`, two publishers interleaving increasing values) the lax Python
nodes did handle one publisher's values out of order, on sporadic and fan-in consumers, while the
lax C++ nodes kept them in order; strict nodes of both keep it. If lax users are to rely on
per-port order, a mutually exclusive callback group per subscription would give it in Python
(and make the C++ guarantee explicit) without serializing different ports.

**Follow-up from milestone 6: topic names past ROS 2's limit.** A derived topic name joins the
process, component and port names, and ROS 2 rejects a topic longer than 247 characters (`255U -
8U`) when the node creates its endpoint: with 85-character names the milestone 6 stress models'
nodes, Python or C++, fail at start-up with `InvalidTopicNameException` (rclpy) or its rclcpp
counterpart. Codegen checks message and field names against rosidl's rules (milestone 2) but not
topic lengths; it should report a model whose derived topic names exceed the limit, for every
node language.

**Follow-up from milestone 6: compound-header tails in the Python line breaker.**
`GeneratorPy.pyBreakLine` splits a long `def`/`class`/`for`/`with` header after its first bracket
and keeps the rest of the header (`):`, `) -> T:`, `) as f:`, the iterable of a `for`) on one line,
which it does not split further. No generated template produces a long tail today, but a future one
could: `for (a, b) in values(<long name>):` or `def f(self) -> list[<long name>]:` would leave a line
over 99 columns that flake8 reports (E501). Split the tail in turn, or wrap such headers at their
last bracket instead.

**Follow-up from milestone 4: lax Python nodes on Fast DDS.** On Jazzy's default middleware,
Fast DDS (`rmw_fastrtps` 8.4.5), rclpy's `MultiThreadedExecutor` busy-loops while a subscription
has an untaken sample: a subscription's QoS-event waitables share the DataReader's status
condition, so `rmw_wait` keeps returning (ros2/rmw_fastrtps#929, fixed upstream; the Jazzy
backport, ros2/rmw_fastrtps#972, is still open as of 2026-12-10). A lax Python node, which runs on that executor,
then pins a core and drops most of its depth-one inputs: the datatype-examples consumer handled
22-103 of 300 messages in 15 s, against 300 on Cyclone DDS or on a `SingleThreadedExecutor`
(2026-12-03; archive `m4-lax-executor-*.log`). The generated runtime is kept, as it mirrors the
C++ lax nodes and is sound on a working middleware; the build checks run the nodes on Cyclone DDS
(`Ros2TestUtil.checkRmw`). Strict Python nodes, on the same executor, are not affected: the strict
consumer handled 281-300 of 300 at no load on Fast DDS (2026-12-07; archive `m7-strict-fastdds.log`).
Until the backport is released, the generated Makefile of a workspace with lax Python nodes exports
`RMW_IMPLEMENTATION ?= rmw_cyclonedds_cpp`, and its readme explains why (milestone 7,
`Generator.laxPythonRmw`). Once it is released: run the checks on Fast DDS again, and drop the
Makefile default, the readme's Middleware section, the note in the design doc and the notes in the
HAMR website's ROS 2 chapters (component development and build and run).

## ROS 2 platform-provided topic remaps: follow-ups

The remaps are done (2026-12-14): `HAMR::Native_Name` on a
platform-provided node's port names the executable's own topic, and a differing `Ros_Topic_Name`
yields a topic-only remap rule on the node's launch entry. Left for later:

- **Lint the preserved blocks.** A hand-written `<remap>` or `remappings=` in a node's preserved
  launch block, for a native name the model remaps, is shadowed by the generated rule, silently
  (it is documented in a generated comment). Codegen does not read preserved text when it
  generates; the merge happens later, in the resource writer. A general lint of preserved blocks
  (launch files and `node_options`) could report such shadowing. The `nodeOptionsMarker` comment in
  `Generator.scala` already describes such a report, but it does not exist.
- **Multi-node executables.** An unqualified rule applies to every node in the executable's
  process. A component container, or an executable creating several nodes, would need
  node-qualified rules (`<node>:rostopic://from:=to`).
- **Private and substitution names.** `~` and `{node}` are valid ROS but refused in a remap rule
  (`RosUtil.remapTopicNameProblem`), because the comparisons do not model the node name. Add them
  if a stock node needs one.
- **The turtle models.** `turtle-control-naming` and `-logging` declare turtlesim's own names with
  `Ros_Topic_Name` on the definition. `Native_Name` is now the recommended form for that. Moving
  them changes their AIR goldens (source offsets).

## micro-ROS: an in port with several topics hears only the first

`genMicroRosSubscriptionInits` creates one subscription per in port, for the first of
`subscriptionTopicNames`. An in port has several topics if its writers have topic names of their own
(`Ros_Topic_Name`), or with `--invert-topic-binding` if it has several writers. The messages of the others
never arrive, and nothing is reported. rclcpp and rclpy nodes subscribe to each topic.

Either subscribe to each, which also changes the executor's handle count and the entity counts in
`getMicroRosEntityCounts`, or reject such a model. The `named-fan-in-fan-out-micro-ros` tests in `Ros2Tests` generate
the case but check only that names agree.

## Microkit dependency updates held back by upstream

**Status (2026-12-07; rechecked 2026-12-10, nothing has moved).** `bin/scripts/checkVersions.sc no-update` reports these pins in
`jvm/src/main/resources/microkit_versions.properties` as behind upstream. The first two groups
are held back on purpose, the last is not; this entry says why, what each holds back, and what to
watch for. Update it, or delete it, when one moves. R2U2 was added on 2026-12-10. It is held back
too, and `checkVersions` does not check it, because the crates are not published under the `r2u2`
key.

### Verus, its crates, the Rust channel and Vest

| Pin | Pinned | Latest |
|---|---|---|
| `verus-release` | `0.2026.10.26.d17fbd0` | `0.2026.12.06.d8ac11a` |
| `rust-channel` | 1.99.1 | (follows Verus) |
| `vest_lib`, `vest` | 0.2.3 | 0.2.4 (2026-11-25) |

**Why blocked.** Verus is pinned to the release Vest builds against, since a crate that depends on
`vest_lib` must share its `vstd` and toolchain. Vest 0.2.4 pins Verus `0.2026.11.22.1ce6a59`, which
includes verus-lang/verus#3574: it rejects any local lang item, so every generated component,
monitor and test-controller crate's `#[panic_handler]` fails `make verus` ("Verus does not support
defining lang items (found `panic_impl`)"). The bump was tried and reverted on 2026-12-01. Gating
the handler on `cfg(not(verus_keep_ghost_body))` does not work: the staticlib then has no panic
handler. verus-lang/verus#3622 allows the handler again; it is in Verus `0.2026.11.29.f823b28` and
later, but no Vest release builds on one of those yet (Vest `main`, `ed481bb`, still pins `1ce6a59` as
of 2026-12-10).

**What it holds back.**

- [Tagging generated Verus contract clauses with their GUMBO ids
  (`proof_note`)](#tag-generated-verus-contract-clauses-with-their-gumbo-ids-proof_note). Notes on
  `ensures` clauses need verus-lang/verus#3590, the fix for our #3583, which is in Verus
  `f823b28` and later. Without it codegen can tag only `requires` clauses, which leaves most GUMBO
  guarantees untraced.
- Quiet builds. The pinned `verus_builtin_macros` (`0.0.0-2026-10-25-0158`) was published the day
  before Verus `d17fbd0` renamed `verifier::verify`, so every `cargo-verus build` of a crate with
  `#[verus_verify]` prints "`#[verifier(verifier::verify)]` is deprecated" warnings. They are harmless,
  but they show in CI logs and read as a problem. `vstd` pins the macros exactly, so they cannot be
  bumped alone.
- Vest 0.2.4 for the verified parsers built on `vest_lib`, such as INSPECTA's Open Platform
  MAVLink parser.

**Unblocked when** Vest releases on Verus `f823b28` or later (check its `verus.json` at the
`vest_lib-v<version>` tag), and `make verus` passes on the generated crates with it. Bump with
it, in `microkit_versions.properties`: `verus-release`, `rust-channel`, `vstd`, `verus_builtin`,
`verus_builtin_macros`, `vest_lib`, `vest`, and `z3` if it changes; and in INSPECTA-models'
`provers-env/bin/versions.sh`: `VERUS_VER`, `RUST_TOOLCHAIN_VER`, and `Z3_VER` if Z3 changes
(checkVersions checks both sides).

### Microkit SDK 2.4.0, LionsOS (sDDF, libvmm), sdfgen and rust-sel4 6.0.0

| Pin | Pinned | Latest |
|---|---|---|
| `microkit-sdk` | 2.3.1 | 2.4.0 (2026-10-30) |
| `lionsos` (sDDF, libvmm) | `7554a0f` | `3a36765` (still Microkit 2.3.1) |
| `sdfgen` | 0.35.0 | 0.35.1; sDDF has since replaced it (below) |
| `sel4`, `sel4-logging` | v5.0.0 | 6.0.0 (2026-10-30) |

**Why blocked.** Two reasons, one a choice and one technical.

- *Policy.* provers-env installs LionsOS as one bundle (`LIONSOS_VER`), and generated VM and ARINC
  builds take `SDDF` and `LIBVMM` from it by default. We move Microkit, sDDF and libvmm only to a
  LionsOS commit that builds them together on Microkit 2.4.0, and LionsOS `main` (`3a36765`, as of
  2026-12-10) still builds with Microkit 2.3.1 (`flake.nix`, `.github/workflows/examples.yaml`). The generated Makefiles do
  accept separate `SDDF` and `LIBVMM` checkouts, so this is a packaging choice, not a hard limit:
  libvmm's own 2.4.0 update (au-ts/libvmm#426, `2ad84e9`) runs Microkit 2.4.0 with the older sDDF.
  seL4 17.0.0, which Microkit 2.4.0 ships, has breaking changes for virtual machines, so VMs need
  that libvmm update; LionsOS `main`'s `dep/libvmm` (`f91042d`, as at our pin) predates it.
- *sDDF's move to Acacia.* After our pin, sDDF replaced sdfgen with Acacia, its new configuration
  tool, and changed its configuration layouts: at its 2.4.0 update (au-ts/sddf#829, `0e15664`) the
  timer config's `magic` field is 6 bytes rather than 5, which moves `driver_id`. HAMR generates
  the system description with sdfgen (`SystemDescriptionProvider_MCS`, sdfgen 0.35.0's
  `Sddf.Timer`), so an sDDF from `0e15664` on needs HAMR's configuration generation migrated to
  Acacia, or shown to still produce the layouts that sDDF reads. libvmm's 2.4.0 commit keeps the
  older sDDF for the same reason, "to avoid pulling in the new Acacia changes". LionsOS `main`'s
  `dep/sddf` (`e3fc6dc`) also predates `0e15664`.

rust-sel4 releases follow Microkit: 6.0.0 (released with Microkit 2.4.0) carries "Bump microkit to
main" and "Bump seL4 to 17.0.0", as 5.0.0 went with Microkit 2.3.0, so it belongs to the same bump.

**What it holds back.** Microkit 2.4.0 is a security and bug-fix release on seL4 17.0.0, so
generated systems go without, until the bump:

- Reply capabilities without grant permission: a server can no longer send capabilities over a
  reply.
- Protection domains no longer given their parent's fault endpoint. On 2.3.1 a PD can send its
  parent fake faults with arbitrary messages, and on 2.3.0 and earlier it could consume fault IPCs
  meant for its parent.
- Working x86-64 VMs with more than one VM per system, and in the SMP `x86_64_generic_vtx`
  configuration (seL4/seL4#1732).

Neither sDDF notice in [Notices on successful runs that look like
problems](#notices-on-successful-runs-that-look-like-problems) is held back by this pin: sDDF
`main` still has no `drivers/gpio`, and still has the unused `generic_timer_disable`.

**Unblocked when** LionsOS `main` builds with Microkit 2.4.0, with its `dep/libvmm` at or after
`2ad84e9` and its `dep/sddf` at or after `0e15664`, and HAMR's configuration generation works with
that sDDF (the Acacia migration above). Each comparison below answers `ahead` or `identical` when
the pointer includes the change:

```bash
sddf=$(gh api repos/au-ts/lionsos/contents/dep/sddf --jq .sha)
gh api "repos/au-ts/sddf/compare/0e15664...$sddf" --jq .status
libvmm=$(gh api repos/au-ts/lionsos/contents/dep/libvmm --jq .sha)
gh api "repos/au-ts/libvmm/compare/2ad84e9...$libvmm" --jq .status
```

Then move together, in `microkit_versions.properties`: `microkit-sdk`, `lionsos`, `sel4`,
`sel4-logging`, and `sdfgen` or what replaces it; and in provers-env's `versions.sh`:
`MICROKIT_SDK_VER`, `LIONSOS_VER` and `SDFGEN_VER` (or its replacement). Check the VM examples'
libvmm API and the domain-scheduling `<domains>` element against 2.4.0.

### R2U2 (`r2u2_core`)

| Pin | Pinned | Latest |
|---|---|---|
| `r2u2` (`r2u2_core`, `r2u2_cli`) | 4.2.4 | 4.2.6 (2026-12-09) |

**Why blocked.** r2u2_core 4.2.5 and 4.2.6 (both 2026-12-09) add `[package.metadata.verus]
verify = true`, so `cargo-verus` now verifies the crate when it builds as a dependency of a
generated monitor crate. That verification rejects the crate's own array lengths: `src/memory/scq.rs`
sizes `SCQ` with `R2U2_MAX_TL_INSTRUCTIONS` and `R2U2_MAX_QUEUE_SLOTS`, which `internals/bounds.rs`
declares with `const_env`'s `#[env_item]` outside `verus!`, so the build stops with "cannot use
function `r2u2_core::internals::bounds::R2U2_MAX_TL_INSTRUCTIONS` which is ignored because it is
either declared outside the verus! macro or it is marked as `external`". This is a defect in the
upstream crate, not in the generated code. Both releases also pin `vstd` exactly to
`0.0.0-2026-08-09-0044`, which is older than our `vstd` pin. The generated `Cargo.toml` said
`version = "4.2.4"`, a caret requirement, and no `Cargo.lock` is committed, so every INSPECTA-models
R2U2 build picked up 4.2.6 and failed on 2026-12-10. Codegen now emits `"=4.2.4"`
(`RustUtil.r2u2CargoDependencies`). `r2u2_cli` is not affected, because `cargo install --version`
already matches exactly.

**What it holds back.** Nothing yet. 4.2.5 and 4.2.6 otherwise change only the MLTL and
booleanizer engines.

**Unblocked when** an r2u2_core release builds with `cargo-verus` as a dependency: the bounds
constants are made visible to Verus (or `verify` is dropped), and its `vstd` pin agrees with ours.
Check that `make verus` passes on INSPECTA-models' `micro-examples/microkit/r2u2_monitor` models
with it. Then bump `r2u2` in `microkit_versions.properties` and regenerate those models.

### Not blocked

- `log` 0.4.34 to 0.4.35 and `env_logger` 0.11.11 to 0.11.13 are patch releases with nothing
  holding them back. Bumping them changes every generated `Cargo.toml` and its expected output, so
  they are best taken with one of the bumps above rather than on their own.
- LionsOS's own commits since our pin (`7554a0f` to `3a36765`: build fixes, a firewall-example
  queue fix, `lionsos.mk`, musl headers as `-isystem`) are still on Microkit 2.3.1 and the older
  sDDF, so moving the pin there is not blocked; nothing in them is needed by generated systems so
  far.

## Tag generated Verus contract clauses with their GUMBO ids (`proof_note`)

**Status:** proposed (2026-11-10); blocked on a Verus fix (2026-11-20). Fixed upstream by
verus-lang/verus#3590 (2026-11-22, in Verus `f823b28` and later); now waits on the Verus bump in
[Microkit dependency updates held back by upstream](#microkit-dependency-updates-held-back-by-upstream).

**Blocker.** In the pinned Verus, and on Verus `main` as of 2026-11-20, a `proof_note` (or
`custom_err`) on an `ensures` clause hides that clause from callers. The function is still
checked against it, but callers can no longer use it, so correct code that relies on a noted
postcondition stops verifying. Notes on `requires`, `assert` and `assume` are fine. Reported
with a fix and regression tests as
[verus-lang/verus#3583](https://github.com/verus-lang/verus/issues/3583). Until a Verus release
with the fix is pinned in `microkit_versions.properties`, codegen cannot put notes on `ensures`
clauses. Tagging only the `requires` clauses would work in the meantime but would leave most
GUMBO guarantees untraced.

### What

Put `#![verifier::proof_note("...")]` in front of every `requires`/`ensures` clause that codegen
emits from a GUMBO `assume`, `guarantee` or compute `case`. The note text identifies the
component and the clause, for example `"<thread classifier>::guarantee::<id>"`. A failed
obligation is then reported under the GUMBO id that produced it, both in Verus's diagnostics and
in its `--output-json` output.

### Why

- **Codegen already keeps the id, but only in a comment.** `GumboRustUtil.processGumboSpec` and
  `processGumboCase` emit `// guarantee <id>` / `// case <id>` (plus the descriptor) above each
  clause. Verus ignores comments, so the only way to map a failure back to its clause is by
  source position.
- **Verus has a mechanism for this.** `proof_note` attaches a string to a single
  `requires`/`ensures` clause (or an `assert`/`assume`). When that obligation fails, the
  diagnostic carries a `note: <text>` line. With `--output-json`, every function's entry under
  `func-details` lists `obligation_proof_notes` (all labeled obligations it had to prove) and
  `failed_proof_notes` (the labeled obligations that failed). That gives GUMBO-level
  requirement traceability without scraping error positions. The attribute was added in Verus in
  March 2026 (verus-lang PRs #2226 and #2233), so the pinned `verus-release=0.2026.10.26.d17fbd0`
  in `microkit_versions.properties` supports it. Documentation: Verus guide,
  `reference-attributes.md`, section "`#[verifier::proof_note("text")]`".

### Design

- **Syntax.** The inner form (`#!`) goes immediately before the clause expression, after the
  existing comment lines:

  ```rust
  ensures
      // guarantee lowerBound
      //   the output is at least the lower bound
      #![verifier::proof_note("Example_Thread_i::guarantee::lowerBound")]
      api.out >= LOWER,
  ```

  `assert`/`assume` take the outer form, `#[verifier::proof_note("...")] assert(...)`.
- **Where.** Add the attribute in `GumboRustUtil.processGumboSpecH` and `processGumboCase`, so
  every caller in `GumboRustPlugin` (initialize guarantees; compute assumes, guarantees and cases;
  the integration constraints on port getters and setters) picks it up. Also add it to the
  clauses that `VerusVCSerializer` emits from GUMBO ids (for example `srcGuaranteeId` and
  `dstAssumeId`), and to any GUMBOX/`proof fn` output that calls a `compute_spec_<id>_*` function.
- **One note per clause.** Verus attaches the note to the next clause only and rejects a second
  `proof_note` on the same clause. `getAadlRequires` (`AADL_Requirement`) and `getAlertEnsures`
  (`Monitor_Requirement`) currently emit several comma-separated clauses in one `RAST.ExprST`.
  Either split each into one clause per port, each with its own note, or join them with `&&`
  into a single clause.
- **Note text.** GclResolver reports duplicate spec names only within a subclause, so the same
  id can appear in different components. Qualify the note with the component and the clause
  kind. Verus stores notes as sets, so two clauses with the same text would be merged.
  - Decide whether the qualifier is the classifier or the instance path. A classifier shared by
    several instances generates one set of code, so the classifier is probably the right choice.
  - Decide whether to include the descriptor text. Probably not: it can be long, and it is
    already in the comment.
- **Not `custom_err`.** `#![verifier::custom_err("...")]` replaces the primary error message but
  is left out of the JSON `func-details` sets. It also cannot be combined with `proof_note`. Use
  `proof_note`.
- **Markers.** The attribute lives inside the existing contract markers
  (`GumboMarkers.initializationEnsures` and the others), so regeneration replaces it together
  with the clauses.
- **Requires vs. ensures in the JSON.** A failed `ensures` is recorded against the function
  that declares it. A failed `requires` is recorded against the *caller* that failed to establish
  it. Document this for anyone building a traceability report from `func-details`.
- **Follow-up (separate entry if wanted).** Run `verus --output-json` from the generated build
  scripts, and turn `func-details` into a per-requirement report that marks each GUMBO clause as
  verified, failed, or not exercised.

### Tests

- Expected output for the Rust/Verus Microkit test models changes. Regenerate it only after the
  diffs have been reviewed.
- A generated crate with one deliberately violated guarantee, one violated compute case and one
  violated integration constraint should fail Verus with `note: <qualified id>` for each. With
  `--output-json`, the failing function's `failed_proof_notes` should contain exactly those ids,
  and its `obligation_proof_notes` should contain every GUMBO clause in that function's contract.
- Two components that use the same GUMBO id produce distinct notes.
- The rewritten `AADL_Requirement` / `Monitor_Requirement` clauses still verify, and each port
  clause carries its own note.

## Toolchain findings from the RASE experiments

**Status:** proposed (2026-11-18).

These entries come from the RASE experiments (November 2026), in which coding agents developed
and changed HAMR Microkit systems under the HAMR agent workflows. A code such as
`t3-sonnet:HC-04` is a finding from one run's own assessment: Task 2 (`t2-`) built a new
three-component pipeline, and Task 3 (`t3-`) added a return-to-launch mode to an existing
system. The number of runs that report a problem is what measures how often it occurs.
Thirteen findings from those runs are already fixed: a bare state variable in a case assume
read as post-state (codegen `de2ec819`), `sysml tipe` exiting 0 when it reported errors
(kekinian `9941d156`), `make verus` succeeding from cargo's cache without a results line
(codegen `5ca39381`), `NoSend`/`MustSend` rejected on composition port aliases (codegen
`b0e03bb9`), `sys_assert!` being unusable in helpers that return a value (now
`sys_check!`/`sys_check_eq!`), repeated identical expected violations never all being met,
trailing whitespace in generated Makefile rules (codegen `dad81bbb`), GUMBO library
functions that verified code could not call (each executable library function now gets an
`assume_specification` tying it to its `<name>_spec` twin, unless its body uses
arithmetic, where the machine-integer and mathematical versions can disagree; codegen
`0e29c457`; after review on 2026-11-19, callees are matched by resolved owner, so a
same-named function of another library no longer passes for the library's own, and the
result is named apart from every parameter; a library crate that calls another library
also gets that library's crate as a dependency, and libraries that call each other in a
cycle are an error), regeneration rewriting `generators.rs` in crates a change does not touch
(each crate now gets strategies only for its own port and state-variable types and what
they contain; codegen `abd5de95`), `sysml tipe` accepting a property that binds a
schedule place twice (`GclResolver` now runs `ScheduleNextRel.decorate`; codegen
`74bd9408`), and, on 2026-11-18, GUMBO diagnostics that pointed away from the fix:
`In(x)` in an assume (no longer shown as `In(In(x))`), `modifies (a, b);`, `MustSend(p, v)`
on an event port, and a reserved word used as a name. The parser errors that follow a
reserved word still cascade; that would take error recovery in the grammar. Also fixed on
2026-11-18: a panic in component code aborted the whole host-test process
(t3-sonnet:HC-06, where a `test_compute` written before a new input data port did not set
it). The entry points are now `extern "C-unwind"`, so the panic fails just that test and
proptest can shrink its input, and the unset-port panic names the port and its
`test_apis::put_<port>` setter.
Fixed on 2026-11-19: host tests that call an entry point several times had to clear the
previous dispatch's event outputs themselves (t3-astra:DG-02). Each component's
`test_apis.rs` now has `dispatch_boundary()`, which clears the outgoing event and
event-data mocks and keeps component state, data ports and incoming ports; it is a
no-op for a thread without such outputs (codegen `a5a264a2`). Once `MicrokitPortSemantics-design.md` D2/D5 is
implemented, it should call the runtime's own boundary code.

### Notices on successful runs that look like problems

**What.** Successful runs print messages that agents treated as possible failures and had
to investigate. Five runs reported this (t2-sonnet:HCT-03, t2-opus:HT-03,
t2-fable:H2-TOOLCHAIN-NOISE, t2-luna:HAMR-003, t2-sol:AHE-002).

**Done (2026-11-18).** The `AM_REPOS_ROOT` provisioning notice (`AttestationPlugin.scala`)
printed on every Microkit codegen run. It is now printed only with `--verbose`, and worded
as optional.

**Not from codegen, documented instead (2026-11-19).** The other messages the runs cite:

- "info: failed to open sDDF driver directory 'drivers/gpio'" (MCS build): sdfgen's.
  `Sddf(path)` in the generated `meta.py` scans every driver class sdfgen 0.35.0 knows,
  including GPIO, and the sDDF that LionsOS `7554a0f` vendors has no `drivers/gpio`.
- "Warning: Could not infer GIC interrupt target ID, assuming 0." (QEMU boot): the seL4
  kernel's (`infer_cpu_gic_id` in `src/arch/arm/machine/gic_v2.c`). QEMU's GICv2 reports
  no target core, so the kernel assumes core 0, the only one these images use.
- "warning: unused function 'generic_timer_disable'" (MCS build): in sDDF's
  `drivers/timer/arm/timer.c`, which sDDF's `timer_driver.mk` compiles with the build's
  `-Wall`. Silencing it here would take a global `-Wno-unused-function`, hiding the same
  warning in user code.
- "Wrote: <workspace>/.slang/<System>_Instance.json" (SysML codegen): the automatic AIR
  dump in CLI `HAMR.codeGenS`. **Removed (2026-11-20)** along with the dump, which the
  explicit `--air-output <file>` option replaces.

HAMR-agent-context's `doc/system-build-and-test.md` §2.1 lists all five, the
`AM_REPOS_ROOT` notice included (pinned codegen still prints it), as messages that are not
failures (branch `system-build-and-test`, 30b1afe and 477a00f).

**Remaining (upstream).** An sdfgen release that matches the vendored sDDF, or sdfgen not
reporting a missing optional driver class; an sDDF timer driver without the unused function.

### System tests: injecting a data port for one consumer of a fan-out

**What.** A data-port injection writes the shared channel, so every consumer of a fan-out
sees the injected value, not only the one under test. t3-opus:TOOL-04 found this when
injecting the Mode Manager's output: FirewallTx's input changed as well. The system-test
documentation says injected values are per output, which is accurate, but this
consequence is not spelled out.

**Investigated (2026-11-19): documented, receiver-scoped injection deferred.** The
consumers of a connection share the producer's region; each one's cursor and retained copy
of a data value (`last_<port>_payload`) are in its own protection domain, which the
controller cannot write. D39 (TestScheduler-design.md) holds that different values for the
consumers of one connection describe no reachable state, so for most tests this is no
limitation. It is one for fault-injection tests, which feed one consumer a value its producer
did not send. Done: the generated PreState container names a field's other consumers, and
TestScheduler-design.md ("A data input is per connection outright") explains the behavior
and that such a test must expect the other consumers' reports. Injecting the consumer's own
state does not substitute when, as here, the consumer has no state variable for that input.

**Remaining.** A receiver-scoped data-input override, for fault injection, built with
`MicrokitPortSemantics-design.md` D1/D2: the override would write the consumer's private
input slot after test injections are applied and before it is frozen. Building it before
then needs a per-reader injection region, a test-variant change to every consumer's C
getter, and the checks' and latch cursors following it -- plumbing D1 replaces.

## Bugs found by the robust-parsers Phase 0 inventory

**Status:** proposed (2026-12-14).

The Phase 0 inventories for `RobustParsers-requirements.md` (`RobustParsers-phase0-*.md`)
turned up these defects in existing code. They are independent of the parser work, which
only has to tolerate them; fix them separately.

### Microkit Makefile: a flags assignment that make reads as a recipe line

`MakefileTemplate.scala` (the `all:` rule, about line 180) emits

```make
all: $(IMAGE_FILE)
	CHECK_FLAGS_BOARD_MD5:=.hamr_flags-$(shell echo -- ${CFLAGS} ${MICROKIT_BOARD} ${MICROKIT_CONFIG}| shasum | sed 's/ *-//')

${CHECK_FLAGS_BOARD_MD5}:
```

with the assignment indented by a tab. GNU make reads a tab-indented line after a rule as a
recipe line of `all`, not as an assignment, so `CHECK_FLAGS_BOARD_MD5` is never set at parse
time and the following rule's target expands to empty (reproduced with GNU make 4.4.1). It is
in 23 generated `system.mk` files inside the expected-result bundles and 22 on disk in the test
models (19 with the current header, 3 older copies), e.g.
`INSPECTA-models/isolette/hamr/microkit/system.mk:45-46`. It is probably latent only because
the top Makefile builds `loader.img` rather than `all`; not yet confirmed with a full build. The test-scheduler template's copy of the same assignment (about line 351) is at top
level and correct. Fix: drop the tab, then check that the flags-change rebuild works.
Regenerating the expected outputs needs the owner's approval.

### hamr/sysml: lost lexer errors, an empty-annex crash, and a tree despite errors

In hamr/sysml (`hamr/sysml/parser/jvm/.../SysMLParser_Ext.scala`, `SysMLAstBuilder.scala`):
- The lexer keeps ANTLR's console error listener, so lexer errors go only to stderr and the
  offending character is dropped; the reporter never sees them. Verified with a stray
  character in a model.
- `language "GUMBO" /*{ }*/` (an empty annex) throws `IllegalArgumentException` in
  `toPosOpt`: the rule's stop token precedes its start, so the length is negative.
- `SysMLAstBuilder.build` returns `Some(root)` while forwarding builder errors, and `parseH`
  returns `None()` whenever the passed reporter already holds errors (even unrelated ones).
- `toPosOpt` uses 0-based columns and a length that excludes the last token
  (`stop.startIndex - start.startIndex`), so every rule position is short.

Fix: install a lexer error listener that reports, guard empty contexts in `toPosOpt`, make
`build` return `None()` (or a flagged result) on errors, check only errors added during the
parse in `parseH`, and decide whether to correct the position convention (a change visible to
every consumer of SysML positions).

### Unescaped text in generated doc comments and JSON

- GUMBO descriptors are copied into Rust doc comments (`GumboRustUtil.processDescriptor`, used
  by `GumboXRustPlugin`) without escaping, so a descriptor containing `*/` ends the comment
  early and breaks the generated crate. None in the corpus.
- Some JSON is built from string templates that interpolate names and paths without escaping
  (`VerusVCSerializer.scala` around lines 497-500, `AttestationPlugin.scala` around lines
  113-126): a `"` or `\` in an id or path produces invalid JSON.

Fix: escape (`*/` → `*\/` or similar in doc comments; JSON string escaping), or generate the
JSON with the JSON printer.

### `ReportUtil.parseAadl` misses components and mixes up library annexes

The AADL scanner behind the Microkit report's AADL links
(`microkit/plugins/reporting/ReportUtil.scala`) records only lower-case `system`, `thread`,
and `data` types and implementations, and only an exact `annex GUMBO`; matches `end <name>`
as a substring; starts each component's span one line before its header; can take a GUMBO
annex's end line from a following non-GUMBO annex; keeps `libraryAnnexes` in one global map
(keyed only `"GUMBO"`) and stores in each package a snapshot holding the last library seen
*so far* in an unsorted walk, so earlier packages miss later libraries; and halts on two assertions (`package ` substring, more than one GUMBO subclause).
The robust AADL parser (`RobustParsers-requirements.md` §7.1, §8 step 6) replaces it; fix it
here only if the reports need to be right sooner.
Fixed on 2026-12-25 by the Phase 9 switch-over (`RobustParsers-phase9-aadl-plan.md`): the report
reads AADL only with the robust parser (every category and spelling, a subclause ending at its own
`**};`, ambiguities reported, no halt); the old scanner is deleted.

### Rust reporting parser: positions drift after skipped constructs

The legacy Rust scanner (`microkit/plugins/reporting/RustParser.scala`) loses line and offset
count over some constructs it skips, so later function positions point too early: in the Isolette
Microkit `domain_monitor/src/lib.rs` it puts `panic` at line 44 (offset 1748) where it is at
line 83 (offset 2962), and `logging.rs`'s `init_logging` at line 24 instead of 32 (attributes and
`use`/`static` items precede it). The Phase 1 GUMBO parity test (`RustParserSpikeTest`) finds 829
of 51,120 matched functions skewed this way. Not investigated further: the report's source links
for those functions are wrong today, and the robust parser replaces the scanner (§8); the
compatibility matrix (§8) must not reproduce this.
Fixed on 2026-12-23 by the Phase 9 switch-over (`RobustParsers-phase9-rust-plan.md`): the reporter
reads Rust only with the robust parser, whose projection gives the legacy extents from the parser's
own spans (Phase 3 matrix, D1 (a)), so these positions are now correct; the old scanner is deleted.

