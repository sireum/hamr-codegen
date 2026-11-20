# System Test Isolation Design: Isolated Runs, and What Shared Runs Leave Behind

**Status:** proposed 2026-10-30 as a `TODO.md` entry; moved here 2026-11-20 after a design
review against the generator, the P-EDP Isolette tutorial solution and QEMU experiments.
Milestone 1 below is ready to implement; the rest is deferred. It extends the test scheduler's
design, [TestScheduler-design.md](TestScheduler-design.md), whose D-numbers this document cites.

## Goal

Make it harder for a system test to pass or fail because of state an earlier test left behind:

1. **Isolated runs (milestone 1).** `bin/run-tests.cmd --isolate` boots a fresh image for each
   registered test, so no test sees what an earlier one left.
2. **Later, if needed:** a shared-versus-isolated comparison, warnings about incomplete setup, a
   reset between tests, and isolation of the cases within one property test.

## Problem

System tests share one boot. Threads run `_initialize` once, and between tests the runner
normalizes the schedule position and resets its own per-test bookkeeping: the failure flags,
setup batches, recorded and expected violations, and the check switches (TestScheduler-design.md,
D13). Nothing else is reset. Component state, port queues and read positions, observer state
and pending injections all carry over to the next test. That causes three problems:

- **Forgetting to reset.** A test that does not set some thread's inputs or state variables
  starts from what the previous test left there. A `TESTS=` filter (D17) changes which tests
  run and what precedes each one, though not their relative order. So the same test can pass in
  one run and fail in another.
- **The setters cannot reach everything.** The whole-component setters (D14) cover ports and
  GUMBO state variables only. Other fields of a thread's application struct, and `static`s in
  the user's behavior code, keep their values. In the P-EDP tutorial solution, a test that
  advances three hyperperiods makes a following test that expects the Temp Sensor's boot
  temperature fail (`matched=2 passed=1 failed=1`); the second test passes alone. The sensor's
  simulation fields are not state variables, so no setter can restore them.
- **Property tests have the same problem inside one test.** `run_property`'s cases and its
  shrink attempts share the running system. A property that expects the boot temperature fails
  on a later case. Shrinking reported `0` as the minimal failing input, though `0` passes as the
  first case after boot. Isolating each registered test does not isolate the cases within it.

D13 rejected one-test-per-boot to keep a run fast, but its "set every input" rule cannot be met
for state the setters do not reach. The measurements below show that booting was inexpensive on
the tested model.

## Measured costs

Measured 2026-11-20 on the P-EDP tutorial solution, with warm caches, on one machine (QEMU
11.1.2, Microkit SDK 2.3.1). These are individual operations, not an end-to-end run:

| Operation | Time |
|---|---|
| Rebuild after changing only `TESTS=`: no compiles, 12 link commands | about 1.2-1.3 s |
| Rebuild with nothing changed: Cargo invocations and 5 links, from the `_rust` targets | about 1.1 s |
| Rerun only the metaprogram and the Microkit packager with a new filter | about 0.2-0.3 s |
| QEMU launch to `TEST \| DONE`, image already built: one test | 0.083-0.087 s |
| The same, two tests | 0.102-0.106 s |
| The same, listing only | 0.075 s |
| QEMU snapshot load (`loadvm`) | 0.043-0.046 s |

The complete per-test cost of `--isolate` has not been measured. Besides the build and the boot,
it includes the driver's process startup, its log polling and its wait for serial output to
finish.

## Approaches

| Approach | Restores | Decision |
|---|---|---|
| Shared boot (today) | Schedule position and the runner's per-test bookkeeping | Stays the default |
| Fresh boot per test | Everything initialization sets up | **Milestone 1** |
| Reset between tests | Whatever the reset covers | Deferred |
| QEMU snapshot/restore | The whole machine | Deferred |
| Patching the selection into the built image | (a faster way to select, not a reset) | Dropped |

## Milestone 1: exact matching and `--isolate`

**Exact matching.**
- **Setting.** `TESTS_MATCH=exact|substring`, with `substring` as the default. It is carried as
  bit `0x8` of the selection flags; bits `0x1`, `0x2` and `0x4` are taken, and the 292-byte
  `TestSelection` layout is unchanged.
- **Plumbing.** It must reach every place that already carries the other selection settings:
  the rebuild hash (`MakefileTemplate`), the metaprogram's environment, the metaprogram's
  validation and serialization of the flags word (`testSelection_py`), and the driver's build
  arguments. Otherwise a change of mode alone leaves an up-to-date-looking image that still
  uses the old mode.
- **Echo.** Every DONE line carries exactly one `match=exact` or `match=substring`, placed
  before `init=`. The host fails the run when the token is missing, unknown, repeated or
  different from the request.
  - It has to be mandatory. A stale exact-mode image asked for a substring run quietly runs
    fewer tests and passes, and losing an optional `exact=1` would leave no trace in the
    counts. (Losing `list=1` is caught by the counts; `init=` is already mandatory.)
  - Placing it before `init=` only means a truncation that drops it also drops `init=`. The
    mandatory check is what detects a missing value.

**`--isolate`.**
- **Scope.** QEMU only at first.
- **Discovery.** One driver process first runs `--list` with the user's filter and
  `TESTS_MATCH=substring`. It must pass the existing listing checks: `list=1`, a positive
  `matched`, no tests run, a table whose selected entries agree with `matched`, and
  `match=substring`. A failed or zero-match discovery aborts before any test boot. Discovery
  does not check initialization guarantees; each test boot does.
- **Each selected test:**
  - remove the previous image;
  - run an ordinary full `make` with `TESTS_MATCH=exact` and the test's full name;
  - check that a new image was produced, not just that `make` exited 0;
  - boot it.
- **Throughout.** Use one `PROPTEST_SEED` and the same check settings for every boot. Keep a
  serial log per test, and apply `QEMU_TIMEOUT` to each boot. Stop and reap QEMU and its child
  processes before the next attempt.
- **After a failure.** A failed build, crash or timeout fails that test, and the run continues
  with the next one.

**Result contract.**
- **Each isolated test boot** must show exactly one `TEST | BEGIN` with the expected name, a
  terminal PASS or FAIL for it, no `list=1`, `matched=1`, counts that agree with the PASS/FAIL
  lines, `init=ok` and `match=exact`. Today's parser counts PASS/FAIL and reads DONE but does not check test names,
  so this is new host logic.
- **The summary** lists every selected test as passed, failed, or not run with the reason. The
  run passes only if every test passed. A later pass never hides an earlier failure.

**Tests.**
- With `suite::test` and `suite::test_more` both registered and the filter text unchanged,
  switch substring → exact → substring. Each switch must select the right tests and rebuild the
  image.
- The new bit combined with list-only and with each check-off bit.
- The `match=` token missing, invalid, repeated, and mismatched in each direction. A valid line
  that ends with its last field must pass.
- A per-boot variant of `RUN_TESTS_TARGET_CMD` (the hook HAMR's own tests use in place of the
  build and QEMU), to fake a crash then a pass, a wrong test name, a truncated DONE, an
  initialization failure and a timeout.
- Under QEMU: a contamination pair that fails when shared and passes with `--isolate`.
- The production image is unchanged (D32).

**Docs.**
- Amend D13.
- Extend D17 with exact matching. Its "Dependency on D13" paragraph then applies to shared runs
  only.
- Extend D18 so its checks apply to each boot.
- Update the generated `tests.rs` guidance and the website's System Testing chapter (§6 and §12).
- State plainly that `--isolate` isolates registered tests, while `run_property`'s cases and
  shrink attempts still share state.

**Out of scope for milestone 1:** everything below.

## Later, measured against milestone 1

- **A selection-only image target.**
  - What: rerun only the metaprogram and the Microkit packager when just the selection changes.
    On the tested model this produced an image byte-identical to a raw-patched copy of a
    previously built image; those operations took about 0.2-0.3 s.
  - Why this route: `meta.py` stays the only code that serializes `TestSelection`. A driver
    that patches the controller ELF and repacks the image itself would need a second encoder.
  - Requirements: it must not depend on the `_rust` targets, and it needs a defined freshness
    contract, for example reusing only ELFs that a verified full build has just produced.
- **The `_rust` targets.** They name no file, so every full build that goes through them reruns
  Cargo and relinks every Rust ELF. A fix must keep Cargo's own freshness checking: the existence of a `.a` file does
  not show that it reflects changed sources, dependencies, features or toolchain.
- **Comparison mode.**
  - What it reports: each test's shared and isolated verdicts, from N runs each (default 2),
    with the seed, selected names, check settings and log paths.
  - Classes: a stable mismatch (mode-sensitive), unstable (runs within one mode disagree), or
    agreement. "Stable" describes only the runs sampled. Agreement does not establish
    independence.
  - "Order-dependent": only after a reduced predecessor sequence, possibly several tests in
    order, reproduces the mismatch against repeated baselines.
  - Limits: it says nothing about property cases.
- **Setup warnings.** These report incomplete setup, not detected dependencies. They need
  precise semantics first:
  - a field's status is evaluated before the dispatch that reads it;
  - `None` clears are applied with a delay;
  - a raw `put_` enqueues rather than resets;
  - D39 batches on shared connections;
  - state injections take effect at the next actual dispatch;
  - a rejected dispatch consumes nothing;
  - a build without checks has no dispatch hook to rely on.

  They also need a noise policy. For example, Struct Split's consumer overwrites `last_x`
  without reading it, so flagging `last_x` as unset would be noise.
- **A reset between tests.**
  - Rebuilding a thread's application object with its constructor and `initialize` would cover
    its private fields. It needs its own entry point and a scheduler command to run it in the
    thread's protection domain. Calling `<thread>_initialize` again is not possible: on the
    target its `LOGGER.set().unwrap()` panics the second time, it reruns library and R2U2
    initialization, and it republishes the thread's initial outputs.
  - A system-wide reset could also clear what codegen knows about: queues, read positions, and
    scheduler, controller and observer state.
  - Only user code can reset its `static`s and external resources.
- **Isolating property cases.** A whole-machine restore would also rewind proptest's runner,
  random state and shrink progress, so it cannot sit inside the property callback. Two options:
  - a reset callback that runs before every case and every shrink attempt;
  - host-driven execution of each case, or replay of each candidate case sequence, with defined
    shrinking semantics.
- **QEMU snapshots.**
  - What works: `savevm` fails without a block device. With a qcow2 file attached as
    `-drive if=none` (no guest device), saving and loading worked both before boot and after a
    completed test.
  - What is unverified: a checkpoint after initialization, selecting the test after a restore,
    and splitting the serial output per test.
  - Deferred on complexity and current need.
- **Patching the selection into the built image: dropped.** Protection-domain contents reach the
  image as CapDL embedded frames, and the loader's outer regions do not map a domain's
  addresses. Locating the selection would mean following Microkit's internal packaging per SDK
  version, and some image formats (U-Boot) carry CRCs. The selection-only target above gets the
  same result through Microkit's own packager.
