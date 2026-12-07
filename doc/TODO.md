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
  (design accepted 2026-12-01; milestones 1-5 committed, milestone 6 next)
- [Tag generated Verus contract clauses with their GUMBO ids (`proof_note`)](#tag-generated-verus-contract-clauses-with-their-gumbo-ids-proof_note)
  (proposed 2026-11-10; blocked on verus-lang/verus#3583)
- Toolchain findings from the RASE experiments (proposed 2026-11-18):
  - [Notices on successful runs that look like problems](#notices-on-successful-runs-that-look-like-problems)
  - [System tests: injecting a data port for one consumer of a fan-out](#system-tests-injecting-a-data-port-for-one-consumer-of-a-fan-out)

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
to 5 are committed (branch `ros2-python`); milestone 6, build, lint and run, is next.

**Follow-up from milestone 3: event absence in C++ periodic nodes.** A Python periodic node consumes
an event or event-data input in the dispatch that sees it, so `get_<port>` returns `None` when
nothing arrived since the last dispatch (decided 2026-12-01). The C++ periodic nodes, lax and
strict, still show the last value at every dispatch, so absence cannot be detected, and a strict
`get_<port>` before the first arrival reads the front of an empty queue. The C++ needs the same
semantics, with an empty getter expressed as `std::optional` or a separate has-event check.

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
backport, ros2/rmw_fastrtps#972, is pending). A lax Python node, which runs on that executor,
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

## Tag generated Verus contract clauses with their GUMBO ids (`proof_note`)

**Status:** proposed (2026-11-10); blocked on a Verus fix (2026-11-20).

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
