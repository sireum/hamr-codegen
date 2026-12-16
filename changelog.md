*Last Updated 2026-12-15*

<!-- begin pre-release -->
# Pre-Release

**ROS2**

  * Python nodes: ``--ros2-nodes-language Python`` now generates an ``ament_python`` package of rclpy nodes instead of reporting an error (``doc/Ros2PythonNodes-design.md``).  It is built on the generator from [#5](https://github.com/sireum/hamr-codegen/pull/5) by Cat ([CatLiSantos](https://github.com/CatLiSantos)), ported onto the current ROS 2 generator: message types come from the shared datatype map, with platform-provided types imported from their native packages; ports, topics, namespaces and the ``rosout`` rules are those of the C++ nodes; and micro-ROS and platform-provided threads are kept, so a Python model can mix all three.  The node package is ``<model>_py_pkg``, while the interfaces and bringup packages keep their names whatever the node language.  Each node has a base class and a runner, regenerated every time, and a user subclass in ``user_code/<node>_src.py`` that is generated once; ``package.xml`` and ``setup.py`` have preserved blocks, ``setup.py``'s for extra data files, install requirements and console scripts.  The nodes target ROS 2 Jazzy

  * Every generated Python file parses and imports, and every node instantiates and runs: the base class no longer imports its user module, one ``enumToString`` handles every enum, and a model whose names would collide in the generated Python -- with a keyword, a module-level name, an rclpy ``Node`` member, or another node member -- is rejected with an error naming it

  * Strict Python nodes keep the AADL dispatch contract under rclpy's multi-threaded executor: one dispatch thread per node rather than a thread per arrival, inputs frozen for the dispatch, outputs released when it ends, and values copied on ``put_``, ``get_`` and the freeze.  A periodic node's event and event data inputs are consumed by the dispatch that sees them, in strict and lax mode alike: ``get_<port>`` returns ``None`` when nothing arrived since the last dispatch.  An entry point that raises is logged with its traceback, what it put is discarded, and the node goes on; shutdown gives a running dispatch 5 s.  Periodic timers run on a steady clock with the exact integer period in nanoseconds

  * The generated Python passes the package's own ``colcon test`` (ament_flake8 and pep257): imports are rendered from what the code uses, and long lines are wrapped as a formatter would, with ``# noqa: E501`` only on a line nothing could split

  * Lax Python nodes busy-loop on Jazzy's default Fast DDS and drop most of their inputs ([ros2/rmw_fastrtps#929](https://github.com/ros2/rmw_fastrtps/issues/929); the Jazzy backport is pending), so the Makefile of a workspace with lax Python nodes exports ``RMW_IMPLEMENTATION ?= rmw_cyclonedds_cpp``, and its readme says why.  Strict Python nodes are not affected

  * The workspace readme gains an Application Code section for both node languages: each node's user file, what regeneration rewrites and what it preserves (the rclcpp user headers' block, a micro-ROS base file's ``NODE OPTIONS``, ``USER DECLARATIONS`` and ``USER INIT`` blocks, and the package regions).  For Python nodes it also names Jazzy as the prerequisite and the package's ``colcon test``

  * C++ fixes found along the way: a lax sporadic node with event ports but no data inputs or outputs, a lax periodic node with an event port, and a strict node with no ports (``std::variant<>``) each generated code that did not compile.  Generated message, field and constant names are now checked for every node language against rosidl's naming rules, Python, C and C++17 keywords, the fields rosidl's Python classes define, and names equal ignoring case (the event ports' ``Empty`` included); such models used to produce an interfaces package that failed to build or import, or ``.msg`` files that overwrote each other on case-insensitive file systems

  * Every incoming data port of a C++ or Python node now starts with a default-constructed message, set by regenerated code before the initialize entry point runs: in the C++ node's constructor (``<node>_runner.cpp``) and at the end of the Python base class's ``__init__``, in lax and strict mode alike.  ``get_<port>`` used to return a null ``SharedPtr`` or ``None`` (lax), or read an empty queue (strict), until the first message arrived, unless the user's ``initialize`` called ``init_<port>``; that call is generated once into the user file, so a data port added to the model later never got one.  In strict mode the default is the fallback a compute entry point sees from the first dispatch on, unless a user ``init_<port>`` call or an arriving message replaced it; reading inputs in the initialize entry point remains outside HAMR's semantics.  An ``init_<port>`` call in ``initialize`` still overrides the default.  The Python default calls the base class's ``init_<port>`` directly, so an override in the user subclass does not run before the subclass is set up.  micro-ROS nodes already started from a zeroed message buffer and are unchanged

  * The Makefile's two ways of bringing the system up are named alike: ``make launch`` runs one launch file in the current terminal, and ``make launch-terminals`` (formerly ``make run``) opens a window per node.  The terminal program is ``NODE_TERMINAL``, ``gnome-terminal`` by default or ``terminator``, and ``launch-terminals`` stops with a clear error when it is unsupported or not installed, instead of every node failing to start.  ``make`` on its own now only builds.  ``make run`` (with a deprecation note) and ``make launch-py`` remain as aliases for existing scripts; the readme's target table lists only the new names, and its text mentions ``make run`` only as the former name.  ``terminator`` is started with ``--no-dbus``: through D-Bus, a terminator already running would receive the command as one string and lose its quoting.  The Makefile and readme are generated once, so existing workspaces keep theirs

  * Makefile fixes: ``build`` and the launch targets chain their steps with ``&&``, so a failed ``colcon build`` stops the target instead of reporting success and launching stale binaries; the workspace paths (``$(CURDIR)``, ``MICROROS_WS``) are quoted, so a path with spaces works; ``microros-config`` no longer reports a backup of an existing ``colcon.meta`` and overwrites it when the backup copy failed; and the readme describes ``make stop`` as what it is, a ``pkill`` by command line

  * The C++ node package's ``CMakeLists.txt`` turns on ``CMAKE_EXPORT_COMPILE_COMMANDS`` unless the build gave it a value (so ``-DCMAKE_EXPORT_COMPILE_COMMANDS=OFF`` still wins), so that with the Makefile and Ninja generators the package's compile commands are exported, and colcon collects them in ``build/compile_commands.json``.  Editors read their include paths from that file: the generated message headers are only on the compiler's include path, under ``install/``, so the VS Code C/C++ extension used to report the user code's ``#include`` of them as unresolved.  The readme's Application Code section says how to point the C/C++ extension at the file (clangd finds it by itself).  The ``CMakeLists.txt`` is regenerated, so existing workspaces get the export on their next regeneration; the readme, generated once, does not change in them

  * Lax C++ nodes no longer race on their stored inputs.  A subscription handler stores the latest message by assigning the port's ``std::shared_ptr`` holder while ``get_<port>``, called from the timer or another handler, may copy it on another thread of the multi-threaded executor (the callback group is Reentrant): undefined behavior, which crashed a node sampling a 60 Hz topic with SIGSEGV in 2 of 13 launches.  The handler, ``get_<port>`` and ``init_<port>`` now take a per-node ``holder_mutex_`` for the assignment or copy only; user code never runs under it.  Before the fix, ThreadSanitizer reported 20 data races and a heap-use-after-free in the holder code of that node; with it, none (the reports left are inside Cyclone DDS, which is not instrumented), and 20 launches ran without a crash.  The base files are regenerated, so existing workspaces get the fix on their next regeneration.  Strict nodes already guarded their queues with ``state_mutex_``, and Python and micro-ROS nodes are unaffected

  * Hybrid threads, which AADL dispatches both on arrival and every ``Period``, are supported in lax C++ nodes (``doc/HybridDispatch-design.md``).  The node has a ``handle_<port>`` for each event and event data port and a ``timeTriggered``, which run one at a time: the timer and all subscriptions share one mutually exclusive callback group, so data ports do not change during a dispatch, and periods missed during a long dispatch collapse into one tick.  The node runs on a single-threaded executor.  ``timeTriggered`` cannot read events, which always go to their handlers.  Elsewhere -- strict mode, Python and micro-ROS nodes, and the other platforms -- a Hybrid thread is an error, as are ``Dispatch_Trigger``, ``Urgency`` and other non-default dispatch or queueing properties on one (if they reach AIR: the SysML front end drops most of them without a message), remote calls, Behavior Annex dispatch conditions, and GUMBO handlers, monitors and compositions.  Hybrid used to be reported as a missing protocol and treated as Sporadic, which dropped the timer.  The warning for the protocols that are still unsupported (Aperiodic, Timed, Background) now says so

  * Fixed: a ROS 2 C++ or micro-ROS node did not compile if an out port with a topic name (``Ros_Topic_Name``, its own or its receivers') has more than one connection, or a C++ node if the writers of an in port have different names.  Declarations and ``put_<port>`` counted connections, but the constructor topics; all now count topics.  Python nodes were right

  * CI runs ``Ros2Tests`` in a Linux matrix row of its own with Cyclone DDS, turtlesim and the ament linters, building the Python cases and checking them in running graphs against their C++ twins: dispatch semantics, timer periods, topic parity, regeneration and ``colcon test``

**Backward Incompatibilities**

  * **ROS2**

    * A model whose generated message, field or constant names break rosidl's rules, are keywords, or are equal ignoring case is now rejected, whatever the node language

    * In a newly generated workspace, ``make`` with no target only builds; it used to build and open a terminal per node, which is now ``make launch-terminals`` (``make run`` still works, with a deprecation note)

<details><summary>How to build</summary>

```
git clone --rec --depth 1 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [b81fcdd](https://github.com/sireum/hamr-codegen/commit/b81fcdd) ROS 2 Python nodes, milestone 7: readme and Makefile

* [326c249](https://github.com/sireum/hamr-codegen/commit/326c249) ROS 2 Python nodes, milestone 6: build, lint and run

* [3bd2ea8](https://github.com/sireum/hamr-codegen/commit/3bd2ea8) ROS 2 Python nodes, milestone 5: regeneration

* [8a3e780](https://github.com/sireum/hamr-codegen/commit/8a3e780) update codegen test

* [7ad93fd](https://github.com/sireum/hamr-codegen/commit/7ad93fd) ROS 2 Python nodes, milestone 4: timing and topology

* [62fdc6e](https://github.com/sireum/hamr-codegen/commit/62fdc6e) ROS 2 Python nodes, milestone 3: dispatch semantics

* [8d8d093](https://github.com/sireum/hamr-codegen/commit/8d8d093) ROS 2 Python nodes, milestone 2: generated Python that parses, imports and starts

* [8ffa1de](https://github.com/sireum/hamr-codegen/commit/8ffa1de) update codegen test

* [cb7f691](https://github.com/sireum/hamr-codegen/commit/cb7f691) ROS 2 Python nodes, milestone 1: port GeneratorPy onto master and generate Python packages

* [b088acb](https://github.com/sireum/hamr-codegen/commit/b088acb) Design ROS 2 Python nodes: port Cat's GeneratorPy onto master
</details>
<br>
<!-- end pre-release -->

<!-- begin dev -->
# [dev](https://github.com/sireum/kekinian/releases/tag/dev)  <font size=3>as of 2026-12-03 (kekinian commit tip [7517b6b7](https://github.com/sireum/kekinian/tree/7517b6b7cc346046d2aa225ad5d3f2a8d4d24911))</font>

**Microkit**

  * Generated crates follow Vest 0.2.3 (crates.io, 2026-10-28): Verus ``0.2026.10.26.d17fbd0`` with ``vstd``/``verus_builtin``/``verus_builtin_macros`` to match and the Rust 1.99.1 release channel it was built against, by way of Verus ``0.2026.10.04.426d8b0`` and Rust 1.98.1 for Vest 0.2.2 (Z3 stays 4.16.0)

  * Microkit system testing is requested with the new ``--system-testing`` option, off by default like ``--runtime-monitoring``.  The ``ENABLE_TEST_SCHEDULER`` experimental option still works, with a deprecation warning; ``--system-testing`` on a non-Microkit platform or a domain-scheduled system is reported as ignored rather than silently generating nothing, and such option warnings are shown without ``--verbose``

  * System tests can clear a pending event (``doc/TestScheduler-design.md`` D39): setup containers' event fields are ``Option<T>``, ``inspect::clear_<thread>_<port>`` clears an input, and setup batches are order-independent (``setup_some_``/``setup_none_`` setters, per-connection batch state, ended by a ``put_``, any command or the start of a test).  A setup field on a connection that several consumers share says so and names the others, since an injection goes into the producer's region they all read.  ``sys_check!``/``sys_check_eq!`` record a failure like ``sys_assert!``/``sys_assert_eq!`` but evaluate to whether the check held, so a helper that returns a value can check; ``observe::expect`` needs k occurrences for k identical expectations, where the first was met every time before; and a data-port test getter that finds no value names the port and, for an incoming one, its ``test_apis`` setter, instead of panicking with "Not expecting None"

  * The generated ``bin/run-tests.cmd`` stops only on a line-anchored ``DONE``, takes ``QEMU_TIMEOUT=<seconds>`` for the bound on the QEMU run (default 300) and says when the bound was reached, and keeps QEMU's serial log at ``build/system-tests/serial.log`` (``SERIAL_LOG=<path>`` moves it) rather than deleting it, so component output and a failed run's console survive

  * Runtime monitors check only what a run read in step with the schedule (D40).  A monitor that ran late or missed one of its slots went unnoticed -- overrun detection covers user threads only, and the timeslice index comes round every hyperperiod -- so it could check a thread's completion against the dispatch before, which surfaced as a false ``CEP_Post`` violation in INSPECTA-models CI.  The scheduler now publishes a slot sequence number at the start of every slot; after a run that is not in step, the checks keep their bookkeeping but report nothing until the monitor is back in step for a hyperperiod, and the system layer resumes only at a hyperperiod start with nothing outstanding.  The scheduler broadcast regions' layout comes from one set of constants in ``meta.py``, ``scheduler_config.h`` and the monitor's memory regions

  * Codegen emits ``bin/coverage-report.cmd``, a cross-platform script that runs a crate's tests with branch-coverage instrumentation and reports with the toolchain's ``llvm-cov`` (grcov counts untaken branches as taken), as a grcov-style HTML report with branch, region and function figures.  It merges several crates, reuses a crate's last run only when nothing it was built from has changed, and on Windows keeps the coverage of a failing test run; crate Makefiles, the top-level Makefile and ``system.mk`` get ``coverage``/``coverage-report`` targets, and ``HAMR_NO_BROWSER`` keeps it from opening a browser

  * Rust host tests: entry points are ``extern "C-unwind"``, so a panic in component code fails just that test instead of aborting the test process (nothing changes on the target, where the panic handler faults the thread); ``test_apis::dispatch_boundary()`` clears the outgoing event mocks between direct entry-point calls, as a dispatch boundary does on the target; the u8 proptest strategies for incoming pure event ports, which the GUMBOX harness calls, are generated; and a crate's ``generators.rs`` has strategies only for its own thread's types, so adding a type to one component no longer rewrites the others

  * ``make verus`` re-verifies instead of finishing from cargo's cache, which printed no ``verification results::`` line and so could not be told from a crate with no verified code: each cargo-verus verify target first removes only that crate's dev-profile artifacts.  The system proof's per-property targets, which the pinned Verus had rejected, use ``cargo verus focus`` over the property's non-empty ``vc_*`` modules

  * GUMBO library functions can be called from verified component code: each executable function gets an ``assume_specification`` tying it to its spec function, except one whose body uses arithmetic or a non-library call, directly or through another library function, where machine and mathematical integers can disagree (a comment lists those).  A library crate gets a path dependency on the library crates it calls, and libraries that call each other in a cycle are an error

  * Generated Rust enums derive Verus's ``Structural`` again, so ``==`` on them is verifiable rather than opaque, and verified code no longer needs ``match`` or ``matches!`` to compare them

  * A bare state variable in a ``compute_cases`` assume is read as its pre-state by the Rust GUMBOX case oracle and the system-VC proof crate, as GUMBO, the component's Verus contract and the JVM generator already read it.  They read it as the post-state, which made latch cases vacuous, rejected correct code in transition cases, and made a transition case a false premise in the system VCs

  * A system-level GUMBO function that calls another one no longer halts codegen

  * R2U2 monitors read the timestamp for clearing the verdict cache at the right point ([#14](https://github.com/sireum/hamr-codegen/pull/14))

  * The ``AM_REPOS_ROOT`` provisioning notice, which printed on every Microkit run and read as a problem, prints only with ``--verbose``, and Makefile rules without dependencies no longer end in a space

**GUMBO**

  * In a composition property, ``NoSend``, ``MustSend`` and ``MustSend(alias, v)`` work on a port alias backed by an outgoing event or event data port, reading its channel as ``HasEvent`` does; on one backed by an incoming port they are rejected with a message pointing to ``HasEvent``

  * A composition property that binds a place of its schedule twice under different names (``after a`` and ``before b`` when b follows a) is rejected by the resolver, so ``sysml tipe`` no longer reports a model well-formed that codegen then rejects

  * Diagnostics say what to write: ``In(x)`` in a compute assume, where a bare ``x`` already denotes the pre-state, is reported as such instead of as ``In(In(x))``; a failed type check names the GUMBO predicates rather than their ``uif__`` functions; and ``MustSend(p, v)`` on an event port says it carries no value

**General**

  * ``--air-output <file>`` (with ``--air-output-format json``, the default, or ``msgpack``) writes the AIR model codegen receives -- after AIR decoding or SysML instantiation, before any check or transformation -- so it exists even when codegen then rejects the model.  Both ``hamr codegen`` and ``hamr sysml codegen`` take it, and a failed write stops generation.  The generated ``optionsToString`` writes a choice's command-line spelling (``seL4``, ``ros2``, ``json``) rather than its enum name, which the parser rejected, and the error for a model without exactly one root component is now printed

  * ``bin/scripts/checkVersions.sc`` also checks the versions the HAMR installation page and sireum.org show, checks the Sireum that INSPECTA-models' ``provers-env`` pins by resolving it to its codegen and comparing that codegen's tool pins with ``versions.sh``, compares the Verus pin with the newest published ``vest_lib``'s, marks GitHub pre-releases (emailing again when one is promoted), and checks the SysML AADL libraries commit, now pinned in ``microkit_versions.properties``.  The version-alignment workflow fails on ``provers-env`` or documentation-site misalignment and emails upstream drift when it changes

  * ``bin/build.cmd`` allows a project clone 5 minutes rather than 10 seconds and stops when a project has no usable checkout, rather than failing later on a missing file

  * CI: a daily "Check CI Workflows" run checks every workflow of the listed repositories, failing on a run that was cancelled, timed out, stuck or never completed unless a later run got through; microROS runs weekly like the other CIs; the coursier cache is saved only once it holds sbt's artifacts, which ends the Maven Central rate limiting that failed ``CodegenTest_CASE``; and the coverage, GUMBO library and AIR output suites run on Linux, macOS and Windows

  * New design documents: ``doc/TODO.md``, ``doc/SystemTestIsolation-design.md`` (exact test matching and a QEMU ``--isolate`` mode, milestone 1 ready to implement), ``doc/MicrokitPortSemantics-design.md`` and ``doc/RobustParsers-requirements.md``

**Backward Incompatibilities**

  * **Microkit**

    * Generated systems now require Verus ``0.2026.10.26.d17fbd0`` with the 1.99.1 Rust release channel, and Vest 0.2.3

    * ``ENABLE_TEST_SCHEDULER`` is deprecated in favor of ``--system-testing``

    * System-test setup containers' event fields are ``Option<T>``, so tests that set them need ``Some(..)``

    * A GUMBO library crate's ``Cargo.toml`` is never overwritten, so an existing project whose libraries call each other adds the path dependency by hand

    * The system proof's ``warm-deps`` target is gone; ``cargo verus focus`` compiles the dependencies without verifying them

  * **SysML**

    * ``hamr sysml codegen`` no longer writes ``<workspace-root-dir>/.slang/<root>.json`` after every successful run; use ``--air-output``

<details><summary>How to install</summary>

Follow the [latest development version](https://sireum.org/getting-started/#latest-dev-bin) instructions.

Note that this installs the dev binaries as they were last published, built from whichever commit the
``dev`` tag pointed at when they were built -- not necessarily the commit tip recorded above.

</details>

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch dev https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [11c167e](https://github.com/sireum/hamr-codegen/commit/11c167e) CI repo check: a banner naming each repository and its Actions page [skip ci]

* [c7c37fe](https://github.com/sireum/hamr-codegen/commit/c7c37fe) CI repo check: rename to "Check CI Workflows", run daily, list each workflow's triggers [skip ci]

* [9e71331](https://github.com/sireum/hamr-codegen/commit/9e71331) CI repo check: say why a workflow has no recent run [skip ci]

* [5ce7fbf](https://github.com/sireum/hamr-codegen/commit/5ce7fbf) CI: run microROS weekly [skip ci]

* [2f6a156](https://github.com/sireum/hamr-codegen/commit/2f6a156) CI repo check: ignore gumbox-case-studies run 42648861008, which GitHub will not clear [skip ci]

* [51cc43c](https://github.com/sireum/hamr-codegen/commit/51cc43c) CI repo check: discover every workflow, and fail on runs that did not complete [skip ci]

* [597aaa9](https://github.com/sireum/hamr-codegen/commit/597aaa9) Runtime monitors: check only what a run read in step with the schedule (D40)

* [ef633ba](https://github.com/sireum/hamr-codegen/commit/ef633ba) Design system-test isolation: exact matching and run-tests.cmd --isolate

* [a85b3bc](https://github.com/sireum/hamr-codegen/commit/a85b3bc) TODO: proof_note tagging is blocked on verus-lang/verus#3583

* [7e9420e](https://github.com/sireum/hamr-codegen/commit/7e9420e) CI: save the coursier cache only once it holds sbt's artifacts

* [55a5e45](https://github.com/sireum/hamr-codegen/commit/55a5e45) CI: run AirOutputTest on Linux, macOS and Windows

* [93dd206](https://github.com/sireum/hamr-codegen/commit/93dd206) Add --air-output / --air-output-format: export the AIR model codegen receives

* [ec56216](https://github.com/sireum/hamr-codegen/commit/ec56216) update codegen test

* [9f6e7f6](https://github.com/sireum/hamr-codegen/commit/9f6e7f6) CI: run GumboLibraryTests on Linux, macOS and Windows

* [43b9ffc](https://github.com/sireum/hamr-codegen/commit/43b9ffc) update codegen test

* [73d0816](https://github.com/sireum/hamr-codegen/commit/73d0816) Generated Rust enums derive Structural again, so executable == on them is verifiable

* [65d3d90](https://github.com/sireum/hamr-codegen/commit/65d3d90) update codegen test

* [94e1c03](https://github.com/sireum/hamr-codegen/commit/94e1c03) GUMBO library crates: callees by resolved owner, result names, cross-library dependencies

* [8f27bb2](https://github.com/sireum/hamr-codegen/commit/8f27bb2) TODO: every notice the RASE runs flagged is accounted for; only upstream fixes remain

* [056250a](https://github.com/sireum/hamr-codegen/commit/056250a) TODO: the sDDF and GIC notices are documented as expected; the sdfgen fix is upstream

* [a4623cc](https://github.com/sireum/hamr-codegen/commit/a4623cc) System tests: a setup field on a shared connection names its other consumers

* [1fe10a1](https://github.com/sireum/hamr-codegen/commit/1fe10a1) update codegen test

* [a5a264a](https://github.com/sireum/hamr-codegen/commit/a5a264a) Rust host tests: test_apis::dispatch_boundary() between direct entry-point calls

* [9cf7829](https://github.com/sireum/hamr-codegen/commit/9cf7829) update codegen test

* [8188505](https://github.com/sireum/hamr-codegen/commit/8188505) Rust entry points: extern "C-unwind", so a host-test panic fails just that test

* [2770ff5](https://github.com/sireum/hamr-codegen/commit/2770ff5) GclResolver: GUMBO diagnostics that say what to write

* [74bd940](https://github.com/sireum/hamr-codegen/commit/74bd940) GclResolver: reject a composition property that binds a schedule place twice

* [e117606](https://github.com/sireum/hamr-codegen/commit/e117606) update codegen test

* [abd5de9](https://github.com/sireum/hamr-codegen/commit/abd5de9) Component test strategies: only the crate's own types

* [e48bc71](https://github.com/sireum/hamr-codegen/commit/e48bc71) update codegen test

* [0e29c45](https://github.com/sireum/hamr-codegen/commit/0e29c45) GUMBO library functions callable from verified code; quieter attestation notice

* [798baff](https://github.com/sireum/hamr-codegen/commit/798baff) update codegen test

* [dad81bb](https://github.com/sireum/hamr-codegen/commit/dad81bb) System tests and generated crates: four RASE toolchain fixes

* [b0e03bb](https://github.com/sireum/hamr-codegen/commit/b0e03bb) GclResolver: NoSend and MustSend on composition port aliases

* [e04db44](https://github.com/sireum/hamr-codegen/commit/e04db44) update codegen test

* [5ca3938](https://github.com/sireum/hamr-codegen/commit/5ca3938) Verus make targets: re-verify instead of finishing from cargo's cache

* [d75e319](https://github.com/sireum/hamr-codegen/commit/d75e319) doc: TODO entries for the toolchain findings from the RASE experiments [no ci]

* [6376a33](https://github.com/sireum/hamr-codegen/commit/6376a33) update codegen test

* [f77cd5b](https://github.com/sireum/hamr-codegen/commit/f77cd5b) doc: Verus proof_note and Rust enum TODOs, port-semantics design, robust parsers requirements [no ci]

* [c6804e8](https://github.com/sireum/hamr-codegen/commit/c6804e8) UserLandMonitorPlugin: one source for the scheduler broadcast regions' layout

* [de2ec81](https://github.com/sireum/hamr-codegen/commit/de2ec81) Rust GUMBOX and system VCs: a bare state variable in a case assume is pre-state

* [1ae6f34](https://github.com/sireum/hamr-codegen/commit/1ae6f34) update hamr-codegen-test

* [6c5b1c0](https://github.com/sireum/hamr-codegen/commit/6c5b1c0) Bump hamr-codegen-test: check out text files as LF

* [34bd345](https://github.com/sireum/hamr-codegen/commit/34bd345) update codegen test

* [71564ff](https://github.com/sireum/hamr-codegen/commit/71564ff) coverage-report.cmd: keep a failing test run's coverage on Windows [no ci]

* [954bf4c](https://github.com/sireum/hamr-codegen/commit/954bf4c) Fix CI clone timeouts and stop tying sysml-aadl-libraries to SIREUM_V

* [760fe1c](https://github.com/sireum/hamr-codegen/commit/760fe1c) update codegen test

* [68e85a7](https://github.com/sireum/hamr-codegen/commit/68e85a7) Pin the SysML AADL libraries in microkit_versions.properties

* [e11b231](https://github.com/sireum/hamr-codegen/commit/e11b231) SlangExpUtil: allow a system GUMBO function to call a sibling system function

* [31d6104](https://github.com/sireum/hamr-codegen/commit/31d6104) run-tests.cmd: keep the serial log

* [f8aecb2](https://github.com/sireum/hamr-codegen/commit/f8aecb2) Document system-test setup warnings and isolation options

* [d68b762](https://github.com/sireum/hamr-codegen/commit/d68b762) CRustTestingPlugin: test for a pure event port with isInstanceOf, not a match

* [54e35ae](https://github.com/sireum/hamr-codegen/commit/54e35ae) update hamr codegen

* [09497a9](https://github.com/sireum/hamr-codegen/commit/09497a9) doc: ask whether --system-testing should gate the JVM/Slang system tests

* [940acc2](https://github.com/sireum/hamr-codegen/commit/940acc2) Add the opt-in --system-testing option, replacing ENABLE_TEST_SCHEDULER

* [04ae5b2](https://github.com/sireum/hamr-codegen/commit/04ae5b2) doc/TODO.md: make AIR export explicit and settle its open questions

* [02dfff1](https://github.com/sireum/hamr-codegen/commit/02dfff1) Let run-tests.cmd's QEMU bound be set, and coverage-report.cmd skip the browser

* [16b46ec](https://github.com/sireum/hamr-codegen/commit/16b46ec) checkVersions: check the Sireum provers-env installs against its toolchain

* [ac2b173](https://github.com/sireum/hamr-codegen/commit/ac2b173) checkVersions: mark GitHub pre-releases; email when one is promoted

* [fb6ff0e](https://github.com/sireum/hamr-codegen/commit/fb6ff0e) Emit a cross-platform coverage report for Rust component crates

* [d651603](https://github.com/sireum/hamr-codegen/commit/d651603) Bump test submodule: cancel the run-tests.cmd verdict tests on Windows

* [124e1e1](https://github.com/sireum/hamr-codegen/commit/124e1e1) Bump test submodule: remove the Microkit suites' scratch directories when they finish

* [ca59090](https://github.com/sireum/hamr-codegen/commit/ca59090) Bump Verus to 0.2026.10.26.d17fbd0, Rust to 1.99.1, Vest to 0.2.3 and kekinian to c648a217c8

* [a6d0565](https://github.com/sireum/hamr-codegen/commit/a6d0565) checkVersions: compare verus-release with the newest published vest_lib's Verus, not Vest main's [skip ci]

* [f6f734a](https://github.com/sireum/hamr-codegen/commit/f6f734a) D39: the checks cursor follows the newest clear request within its window since its last read; size clear regions for more than 256 event inputs

* [0791926](https://github.com/sireum/hamr-codegen/commit/0791926) Bump test submodule: R2U2 expected outputs for the timestamp fix (#6)

* [ce61a40](https://github.com/sireum/hamr-codegen/commit/ce61a40) Fix when the R2U2 timestamp is read for clearing the verdict cache (#14)

* [394ca25](https://github.com/sireum/hamr-codegen/commit/394ca25) Test scheduler: D39, clearing a pending event; line-anchored DONE in run-tests.cmd

* [53c01d4](https://github.com/sireum/hamr-codegen/commit/53c01d4) Bump Verus to 0.2026.10.04.426d8b0 (the Verus Vest 0.2.2 builds against), Rust 1.98.1 and Vest 0.2.2

* [ee2c6a4](https://github.com/sireum/hamr-codegen/commit/ee2c6a4) Version alignment workflow: fail on provers-env or documentation-site misalignment, email upstream drift when it changes

* [3346e5e](https://github.com/sireum/hamr-codegen/commit/3346e5e) Bump test submodule: VersionCheck runs in IVE again

* [575bc0d](https://github.com/sireum/hamr-codegen/commit/575bc0d) checkVersions: check the Sireum release the HAMR installation page and sireum.org show

* [b08409f](https://github.com/sireum/hamr-codegen/commit/b08409f) checkVersions: warn when the HAMR installation page shows different versions than codegen pins

* [c565639](https://github.com/sireum/hamr-codegen/commit/c565639) Added doc/TODO.md with the AIR output option as its first entry

* [bc1cb42](https://github.com/sireum/hamr-codegen/commit/bc1cb42) Bump test submodule: SystemTestingTests clones INSPECTA-models when run alone
</details>
<br>
<!-- end dev -->

<!-- released -->

<!-- begin 4.20261021.b1efad5d -->
# [4.20261021.b1efad5d](https://github.com/sireum/kekinian/releases/tag/4.20261021.b1efad5d) 

**Microkit**

  * Upgraded to the Microkit 2.3.1 SDK and the 2026.09 Verus toolchain: Verus ``0.2026.01.23`` -> ``0.2026.09.06.8dea4a2``, the release Vest 0.2.1 builds against, so that a crate depending on ``vest_lib`` shares its ``vstd``/``verus_builtin`` and toolchain, with ``vstd``/``verus_builtin`` bumped to match, the Rust toolchain pinned to the release channel (1.98.0) that the Verus release was built against rather than to a nightly date, ``sel4``/``sel4-logging`` v2.0.0 -> v5.0.0, and the ``microkit-sdk`` (2.3.1), LionsOS (``7554a0f``) and ``sdfgen`` (0.35.0) tool versions recorded alongside the other pins.  The Verus API changes that upgrade requires are now emitted: post-state field references in an ``ensures`` on a ``&mut self`` method are written ``final(self).<field>`` (an in-ensures/is-guarantee-ensures flag is threaded through GUMBO spec rewriting so the expression emitter knows which half of the enclosing contract a spec lands in), and ghost tracking field updates are placed inside a ``proof { }`` block

  * Domain scheduling now emits the stock ``<domains>`` element -- deduped ``<domain name id>`` declarations followed by a ``<domain_schedule>`` holding a ``<schedule_entry domain duration>`` per slot and an explicit ``<schedule_end_marker />`` -- replacing the ``<domain name length>`` form of the patched 1.4.1-dev SDK, with slot durations given in microseconds.  Codegen now validates at generation time what the microkit tool would otherwise only reject at build time: non-positive durations, and protection domains that are missing or misreference a scheduling domain, are errors, while ``KernelNumDomains`` and ``KernelNumDomainSchedules`` are advisory warnings, since the real bounds belong to the kernel the SDK was built with and codegen is given neither the SDK path nor the target board

  * VM support migrated to the current libvmm API, so generated code builds against the libvmm and sDDF that LionsOS ``7554a0f`` vendors, which is recorded alongside the other tool pins: ``guest_init`` declares the guest's RAM layout up front, bringing up the virtual GIC and registering the regions guest physical addresses resolve against, so the addresses handed to it are named ``*_GPA`` rather than ``*_VADDR`` and the config header gains ``GUEST_RAM_START_GPA``/``GUEST_RAM_SIZE``; ``virq_register_passthrough`` replaces ``virq_register`` plus its ack handler, since libvmm acks a pass-through hardware IRQ itself once the guest acks the virtual one; the vCPU id is no longer threaded through the guest and vIRQ calls; ``guest_start`` reports failure; and the guest addresses become named constants that the DTS overlay reads too, so the initrd window cannot drift between the two

  * VM makefiles take ``LIBVMM`` and ``SDDF`` from ``LIONSOS`` rather than requiring ``VMM_DIR``, and link ``libsddf_util_debug.a``: libvmm routes ``printf`` through sDDF, and the non-debug ``putchar`` writes into a serial transmit queue that a generated system has no virtualiser to supply, so the first ``LOG_VMM`` faulted the whole component.  The arinc makefile likewise lets ``SDDF`` be set directly, defaulting to ``$(LIONSOS)/dep/sddf``.  Two malformed include flags are fixed -- ``$(TOP_INCLUDE)`` already carries its own ``-I``, so the extra one turned the types include into a nonexistent directory, and under MCS, where ``TOP_INCLUDE`` expands to nothing, the bare ``-I`` swallowed the component's own include directory

  * The vendored ``util.h`` is no longer emitted.  All it supplied was a ``printf`` declaration, so that cascade moves into the generated headers, ordered most-specific first and tested with ``<>`` rather than ``""`` -- a component built against sDDF has ``$(SDDF)/include/sddf/util`` on its include path, so ``"util.h"`` would resolve to sDDF's copy, which declares no ``printf`` at all.  ``memcpy`` and ``memset`` are declared beside it, since none of the three ``util.h`` variants declares them and a ``-ffreestanding -nostdlib`` build has no ``<string.h>`` to fall back on

  * Added an ``SMT_OPTS`` make variable that forwards extra arguments to Verus, defaulting to ``--rlimit 100 --smt-option smt.random_seed=7``.  Both settings are needed for ``vstd`` itself, which cargo-verus builds from source as a dependency of every generated crate: ``GhostSubseq::agree_map`` fails its postcondition under Z3's default random seed, and ``endian.rs`` exceeds Verus' default resource limit of 10, both of which surfaced with the move off Verus ``0.2026.01.23`` and its newer Z3.  ``?=`` is kept, so an exported ``SMT_OPTS`` still wins -- which is how the seed had been supplied until now, from a developer's shell profile, and why local builds passed while CI did not

  * Generated Rust crates put ``RUSTC_BOOTSTRAP=1`` on the test and coverage targets as well as the build ones, since the pinned stable channel rejects the ``#![feature(..)]`` attributes they declare on every cargo invocation, and allow ``unused_features`` and ``unexpected_cfgs``, which fire only on the non-Verus path

  * A component's ``src/lib.rs`` is now a contribution target rather than something a later plugin re-emits wholesale: ``ComponentContributions`` gains slots for mod declarations, uses, module-level entries, and positions inside the generated initialize and compute entrypoints, so the runtime-monitoring observation points and the monitor crate's ``mod gumbox;`` are woven into the file its owner generates.  Each slot renders to nothing when unused, so a component with no contributors emits exactly the text it did before

  * The model URI a component's codegen-report entry carries is now relativized against the report directory, as every other position in a report already was.  ``componentReport``'s ``modelImplementation`` was built straight from the position the front end recorded rather than through ``ReportUtil.buildPosA``, so each component kept one unresolved URI -- the OSATE workspace path for AADL, and the absolute ``file://`` URI of the model on the generating machine for SysML.  Neither resolves from where the report sits, and a report builds its own links as ``uriOpt#Lbegin``, so those entries led nowhere

  * Runtime verification monitors generated from GUMBO with [R2U2](https://github.com/R2U2/r2u2) ([#8](https://github.com/sireum/hamr-codegen/pull/8)): a component's GUMBO ``monitor`` clause is translated to a C2PO specification, unary and binary operators, ``if``/``else``, quantifiers, ``In(...)``, enums, arrays, records and GUMBO functions included, and run by an R2U2 monitor in the component's Rust or C code, with its verdicts tied to output ports.  The C peek API, the AADL-port ``requires`` and the R2U2 build glue are emitted only when a model has a monitor, so monitor-free models generate what they did before.  A false verdict is no longer overwritten by a later true one in the same step ([#9](https://github.com/sireum/hamr-codegen/pull/9)), and users can implement what is done with the verdicts in generated verdict handler hooks ([#10](https://github.com/sireum/hamr-codegen/pull/10), [#11](https://github.com/sireum/hamr-codegen/pull/11))

  * A command-driven test scheduler for Microkit system testing, enabled with the ``ENABLE_TEST_SCHEDULER`` experimental option (``doc/TestScheduler-design.md``).  A lowest-priority test controller protection domain runs ``system_tests!`` suites under QEMU, stepping the system by slot, hyperperiod, thread or state, inspecting and injecting ports and GUMBO state variables, and running proptest on target; ``bin/run-tests.cmd`` turns the results into an exit code.  The controller also checks the components' GUMBO contracts and each composition's system assertions at every dispatch, sharing a generated ``observers`` crate with the runtime monitors, so a violation fails the running test.  The shipped image leaves the test controller out

  * The GUMBO and system-assertion runtime monitors are now thin wrappers over a generated ``observers`` crate that the test controller shares, with unchanged output; system proofs and component test APIs leave out synthetic (injected) components and ports; partial-composition warnings count only the port aliases a check reads; and fully generated components (``userEditable = F``) now overwrite their ``Cargo.toml`` like their sources, so dependencies codegen adds reach a project regenerated in place

  * Microkit shared memory is hardened (``doc/SharedMemorySafety-design.md``): HAMR computes every type's layout itself and copies arrays by the generated type's size rather than the model's ``Data_Size``; each queue's region is sized for the whole queue and placed with an unmapped guard page after it; the generated C and Rust assert the layout at compile time; and received enums, booleans and strings are validated before they reach the receiver, with invalid messages dropped and counted (``get_<port>_num_invalid()``)

  * The generated top-level Makefile exports ``AR := llvm-ar`` rather than ``ar``.  On macOS ``ar`` is Apple's, which drops non-Mach-O members without failing, leaving a VM component's ``libsddf_util_debug.a`` and ``libvmm.a`` empty

  * A parse failure in the Microkit codegen report no longer fails codegen: every artifact has already been written by then, so the report is suspended with a warning instead

  * Generated Makefiles take ``CARGO_VERUS_OPTS ?=`` -- options for cargo-verus itself, empty by default -- on every cargo-verus target, beside ``SMT_OPTS``

  * Added a ``DISABLE_SYSTEM_VERIFICATION`` experimental option, which skips the system-level verification crate (``crates/sys_nominal_proof``) otherwise generated whenever a model has GUMBO system compositions

  * The test scheduler and runtime monitors were reviewed (``doc/TestScheduler-design.md`` D33-D38): the GUMBO monitor runs only for threads with contracts, and the system-assertion monitor no longer depends on it, so compositions over port-only contracts and contract-free threads get their monitors.  A monitor checks a dispatch only once the scheduler reports it, and every earlier one, completed; after an overrun the GUMBO layer drops its pre-states and the system layer waits for a hyperperiod with nothing outstanding.  A failed ``CEP_Pre`` is a violation, and system testing rejects the dispatch.  A faulted thread's ``_MON`` answers its dispatches, the generated Rust panic handler traps after logging so that a panic takes the fault path, and ``run-tests.cmd`` stops at a fault or panic before the schedule starts and quotes it.  HAMR's image stamp is ``.hamr_flags-*``: it shared sDDF's name, and the two deleted each other, so every ``make`` rebuilt everything.  Each run takes its own ``PROPTEST_SEED``, and the QEMU system tests run in CI

  * Rust and Verus expressions rendered from GUMBO are parenthesized by Rust's precedence rather than Slang's, which left ``(a && b) | c`` unparenthesized (Rust reads it as ``a && (b | c)``); a Verus quantifier's body can no longer escape its range guard or capture the operator after it; and triggers are inferred per quantifier, so every quantifier in an expression gets one

**Timing** ([#12](https://github.com/sireum/hamr-codegen/issues/12))

  * Time properties are carried exactly from the model to every backend instead of being floored to whole milliseconds, which turned a 100 us ``Period`` into 0.  ``SymbolResolver`` parses ``Period``, ``Frame_Period``, ``Clock_Period``, ``Slot_Time`` and ``Compute_Execution_Time`` once, to picoseconds, rounding OSATE's double noise silently and any genuine sub-picosecond fraction to nearest with a warning, and each backend converts once to its own resolution -- ART and ROS 2 in nanoseconds, Microkit domain scheduling in microseconds, MCS in nanoseconds, the CAmkES dispatcher in milliseconds and the CAmkES pacer in ``Clock_Period`` ticks.  A value that is not exact at a backend's resolution is rounded to nearest with a ``time-rounding`` warning naming the instance by its path, a value that rounds to 0 or exceeds the target's range is an error, and each warning is reported once however many times the model is resolved.  ``doc/ExactTime-design.md`` has the details

  * A value linter rejects a zero ``Period``, ``Frame_Period``, ``Clock_Period`` or ``Slot_Time``, and a ``Compute_Execution_Time`` whose high end is 0 or whose low end exceeds its high end, on every platform.  A ``Slot_Time`` without a unit is read as picoseconds, with a warning

  * ART keeps time in nanoseconds since the process's ART clock started (``System.nanoTime`` on the JVM, ``clock_gettime(CLOCK_MONOTONIC)`` in transpiled C), so periods over 2.1 s survive a 32-bit ``--bit-width`` build and the clock is unaffected by the 2038 overflow of a 32-bit ``time_t``.  Same-urgency event ports are dispatched in true arrival order, by a per-process sequence number, rather than by millisecond timestamps whose ties fell back to declaration order.  The legacy Linux apps sleep with ``nanosleep``, resuming after signals, and the new ``ArtTime.millis``/``micros`` helpers convert to ``Art.Time``

  * The CAmkES pacer rounds entries to the nearest ``Clock_Period`` tick instead of flooring, clamps its own 200/10/10 ms slots to at least one tick, gives a thread or process without ``Compute_Execution_Time`` the 50 ms default (with a warning) instead of a 0-tick entry, which seL4 cannot run safely, and computes the pad from the converted entries; the CAmkES periodic dispatcher reports a sub-ms ``Period`` instead of generating a modulo by zero

  * SysML microsecond values were 10^6 times too small (``1 us`` became 1.06 ps), and a decimal time value such as ``1.5[ms]`` stopped the front end; both are fixed

  * The C transpiler emits a range type's ``apply(String)`` only when ``Some[T]`` and ``None[T]`` are both specialized; a program that only ever used ``None[S64]()`` -- as the generated timing properties of a model without timing values do -- got C that did not compile

**Linux (transpiled C)**

  * ART no longer concatenates a thread's event and data output port ids when sending, which could exceed the ``IS[Z,art.Art.PortId]`` capacity codegen derives from the largest port partition and halt the generated program ([#13](https://github.com/sireum/hamr-codegen/issues/13))

  * The nix apps run every component in one process, so the C stack is now the transpiler's 16 MiB default unless a thread's ``Stack_Size`` is larger (isolette's 224 KiB overflowed before ``main`` printed anything); codegen says which was used, and ``transpile.cmd`` lists each thread's ``Stack_Size``

  * Shared memory IPC keys are a per-system base derived from the package name plus the port id, rather than the bare port ids every system shared, and every System V call is checked, aborting with the call, port, key and ``errno`` rather than crashing on a failed attach

  * The transpiler builds the generated C with ``-fno-strict-aliasing``: the runtime reads values such as string literals through a different struct type than the one they were written as, and gcc's type-based alias analysis dropped the stores, so the generated Demo apps rejected every command-line option

**General**

  * Codegen now reports when the same resource path is emitted more than once: differing content means two generators disagree and the last write would silently win, while identical content is a redundant write and a duplicated codegen-report entry.  The check surfaced the C queue wrappers, which are per (type, queue size) but were emitted once per connection carrying the type -- isolette wrote one of them five times -- so they are now collected by filename in the connection provider

  * ROS2 codegen emits one ``.msg`` file per ROS2 datatype rather than one per AADL type that maps to it: ``genMsgFiles`` iterated the datatype map's values, so a datatype reachable from more than one AADL type was written once per alias -- in ``datatype-examples``, ``Base_Types::Integer`` and ``Base_Types::Integer_64`` both map to ``Integer64``, and ``Float`` and ``Float_64`` both map to ``Float64``, so each of those two files was emitted twice.  It iterates the value set now, as the interfaces ``CMakeLists`` generator twenty lines below already did -- which is why the duplication stayed invisible until the check above began reporting it.  The generated output is unchanged

  * The ``structs_arrays`` SysMLv2 model is now exercised by ``MicrokitBehaviorTests``; its expected results were already checked in, but nothing was running them

  * GUMBO expressions over named types type-check again: the GCL resolver now builds its type hierarchy, without which every comparison of two values of a named type, ``X == X`` included, was an error

  * Generated Slang projects pin a kekinian whose published test artifact has ``org.sireum.test.ScalaTestReporter``, which ``proyek test`` now passes; with the older pin every generated project's tests aborted with ``ClassNotFoundException``.  The GUMBO OSATE plugin is bumped to match AIR's ``GclSubclause``

  * ``bin/scripts/checkVersions.sc`` checks that INSPECTA-models' ``provers-env`` pins agree with ``microkit_versions.properties``, reports drift from the latest upstream releases codegen builds against (the Microkit SDK, crates.io and Verus crates, sDDF, libvmm, sdfgen), flags pins no check covers, and now fails when it finds drift under ``no-update`` too

  * CI runs every test suite on Linux, macOS and Windows, which a new check enforces (four suites had never been in a matrix); Windows gets Linux's 4 MB thread stack; superseded runs are cancelled; and macOS runs as three jobs, as the organization has five macOS runners

  * ``bin/scripts/updateChangelog.cmd`` regenerates every release section from git, keeping only the hand-written notes, and adds install instructions to the releases that publish ``install.cmd``

  * ``bin/scripts/checkVersions.sc`` also checks that the pinned Verus, its Rust channel and Z3 are the ones the pinned ``vest_lib`` release and that Verus release record, and keeps sbt, sbt-assembly and ART in step with kekinian and their upstreams (sbt 1.13.0, sbt-assembly 2.5.0, proptest 1.12.0).  Generated JVM projects' ``build.sbt`` sets ``prependShellScript`` with sbt-assembly 2.x's ``withPrependShellScript`` and uses slash syntax

  * CI reads the ros-apt-source tag from GitHub's ``releases/latest`` redirect rather than the rate-limited API, whose exhausted limit failed the ROS 2 install; ``actions/setup-python`` is off Node 20, and the CAmkES runners are pinned to Ubuntu 24.04

**Backward Incompatibilities**

  * **Timing** ([#12](https://github.com/sireum/hamr-codegen/issues/12))

    * ``Art.Time`` is nanoseconds: ``DispatchPropertyProtocol.Periodic.period`` and ``Sporadic.min`` are ``Art.Time`` (``S64``) rather than ``Z``, and ``ArtTimer.schedule``/``scheduleTrait`` take ``delayNs`` -- code that passed a millisecond count fires 10^6 times sooner, so use ``ArtTime.millis(n)``.  ``Art.time()`` counts from the start of each process's ART clock rather than the epoch, and message timestamps and ART's JSON log ``"time"`` are nanoseconds.  Generated ``Schedulers.scala`` timing properties are ``Option[Art.Time]`` in nanoseconds

    * Generated ART and ROS 2 times are now in nanoseconds (Microkit and CAmkES schedules keep their units); models whose times are whole milliseconds generate behaviourally identical systems apart from the deliberate changes below

    * A zero time value, an inverted ``Compute_Execution_Time``, a value that rounds to 0 at a backend's resolution, a CAmkES ``Clock_Period`` that is not a whole number of milliseconds, and a CAmkES pacer schedule whose entries exceed the ``Frame_Period`` (previously emitted with a negative pad) are now codegen errors.  The CAmkES pacer rounds to the nearest tick rather than flooring, so a ``Compute_Execution_Time`` that is not a whole number of ticks gets a different schedule (5 ms with a 2 ms clock was 2 ticks and is now 3)

    * Same-urgency event ports that arrive in the same clock tick are dispatched in arrival order rather than declaration order

  * **Microkit**

    * Generated systems now require the Microkit 2.3.1 SDK -- the ``<domains>``/``<domain_schedule>`` form emitted for domain scheduling is not accepted by the patched 1.4.1-dev SDK, and domain-scheduled VMs need 2.3.1's fix placing a VM's vCPU in its protection domain's scheduling domain ([seL4/microkit#586](https://github.com/seL4/microkit/pull/586)) -- along with LionsOS ``7554a0f``, sdfgen 0.35.0, and Verus ``0.2026.09.06.8dea4a2`` with the 1.98.0 Rust release channel it was built against

    * VM builds now take ``LIBVMM`` and ``SDDF`` from ``LIONSOS`` instead of ``VMM_DIR``, and target the current libvmm API; the guest addresses handed to ``guest_init`` are renamed ``*_GPA`` from ``*_VADDR``.  ``sdf-gen`` is referred to as ``sdfgen``, matching the package the generated metaprogram imports and asserts against

    * The vendored ``util.h`` and the dead ``vmm_c`` template are no longer emitted

    * A ``Data_Size`` that disagrees with the size HAMR computes for a type, and an array without a dimension, are now lint errors; so is a thread connected directly to itself

    * The R2U2 Makefile marker is renamed (``MARKER FOR R2U2_BUILD_DEPS RULE``), so Makefiles generated with the old marker need regenerating rather than updating in place

    * Threads with GUMBO contracts, and event ports a composition aliases, must have single-element queues: an error with system testing or runtime monitoring, a warning otherwise

  * **Linux (transpiled C)**

    * Shared memory IPC uses per-system keys rather than the port ids; set ``HAMR_IPC_KEY_BASE`` to choose the base, e.g. to run two copies of one system at once

<details><summary>How to install</summary>

Follow the [latest release version](https://sireum.org/getting-started/#latest-release-bin) instructions,
with ``SIREUM_V`` set to this release's tag:

```
export SIREUM_V=4.20261021.b1efad5d
```

</details>

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20261021.b1efad5d https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [40367b1](https://github.com/sireum/hamr-codegen/commit/40367b1) Bump test submodule: ExactTimeTests expectations for the stamp and _MON changes

* [ffef97a](https://github.com/sireum/hamr-codegen/commit/ffef97a) Test scheduler and runtime monitors: review rounds 2-5

* [8fefc06](https://github.com/sireum/hamr-codegen/commit/8fefc06) CI: read the ros-apt-source tag from the releases/latest redirect

* [829cdf3](https://github.com/sireum/hamr-codegen/commit/829cdf3) Bump test submodule: expectations for kekinian 0be9f5b53b, sbt 1.13.0, sbt-assembly 2.5.0, proptest 1.12.0

* [5883011](https://github.com/sireum/hamr-codegen/commit/5883011) checkVersions: align Verus with Vest, Rust/Z3 with Verus; sync sbt, sbt-assembly, ART

* [e549b2d](https://github.com/sireum/hamr-codegen/commit/e549b2d) Bump test submodule: portable source URIs in the SysML test models' AIR

* [2086fde](https://github.com/sireum/hamr-codegen/commit/2086fde) SlangExpUtil: fix Rust/Verus precedence and quantifier rendering

* [e2732f9](https://github.com/sireum/hamr-codegen/commit/e2732f9) Bump test submodule: R2U2MonitorTests and ExactTimeTests expectations for Verus 0.2026.09.06

* [b4941b2](https://github.com/sireum/hamr-codegen/commit/b4941b2) CI: move actions/setup-python off Node 20; pin CAmkES runners to Ubuntu 24.04

* [1a0bb67](https://github.com/sireum/hamr-codegen/commit/1a0bb67) Add DISABLE_SYSTEM_VERIFICATION experimental option

* [8229c31](https://github.com/sireum/hamr-codegen/commit/8229c31) Align Microkit Rust/Verus with the Verus release Vest uses; add CARGO_VERUS_OPTS

* [728893a](https://github.com/sireum/hamr-codegen/commit/728893a) changelog: dev as of b2359da0, with notes for everything since the previous dev

* [5a80e82](https://github.com/sireum/hamr-codegen/commit/5a80e82) CI: run the macOS tests as three jobs instead of four

* [d93909f](https://github.com/sireum/hamr-codegen/commit/d93909f) Bump test submodule: ExactTimeTests models with connected ports

* [fbfafbc](https://github.com/sireum/hamr-codegen/commit/fbfafbc) CI: cancel a workflow's in-progress run on the same ref when a new one starts

* [459c13c](https://github.com/sireum/hamr-codegen/commit/459c13c) Use ART 6b080e0 (nanosecond time) and kekinian fc2d799566 (hamr-codegen#12)

* [99e9255](https://github.com/sireum/hamr-codegen/commit/99e9255) Exact time tests, changelog and fixes they found (hamr-codegen#12)

* [a27570a](https://github.com/sireum/hamr-codegen/commit/a27570a) Remove the millisecond time accessors (hamr-codegen#12)

* [c9efe30](https://github.com/sireum/hamr-codegen/commit/c9efe30) Use nanosecond ROS 2 timers (hamr-codegen#12)

* [c78931a](https://github.com/sireum/hamr-codegen/commit/c78931a) Convert CAmkES times to the dispatcher calendar and pacer ticks (hamr-codegen#12)

* [d75c414](https://github.com/sireum/hamr-codegen/commit/d75c414) Schedule Microkit in us (domain) and ns (MCS) (hamr-codegen#12)

* [99ffcda](https://github.com/sireum/hamr-codegen/commit/99ffcda) Emit ART times in nanoseconds (hamr-codegen#12)

* [e3d5a65](https://github.com/sireum/hamr-codegen/commit/e3d5a65) Parse time properties to exact picoseconds once, in SymbolResolver

* [78e6451](https://github.com/sireum/hamr-codegen/commit/78e6451) Add the exact time design for hamr-codegen#12

* [47b5a9c](https://github.com/sireum/hamr-codegen/commit/47b5a9c) Fix Linux C stack size and shared memory IPC; test the legacy build

* [72fb62a](https://github.com/sireum/hamr-codegen/commit/72fb62a) Fix #13: bump art to 1075e9d and the test submodule

* [64ca61c](https://github.com/sireum/hamr-codegen/commit/64ca61c) Move to Microkit 2.3.1, LionsOS 7554a0f, sdfgen 0.35.0 and Verus 0.2026.09.27

* [f17fa27](https://github.com/sireum/hamr-codegen/commit/f17fa27) Test scheduler stage 7: contract observation in the test controller, and its review fixes

* [50ef8bb](https://github.com/sireum/hamr-codegen/commit/50ef8bb) Update the test submodule: R2U2 verdict handler verus fix expectations

* [aae0807](https://github.com/sireum/hamr-codegen/commit/aae0807) Fix verus for verifying R2U2 monitor handler (#11)

* [20c5073](https://github.com/sireum/hamr-codegen/commit/20c5073) Update the test submodule for the r2u2 verdict handler expectations and the portable layout-guard test

* [4791665](https://github.com/sireum/hamr-codegen/commit/4791665) Add r2u2_monitor verdict handler (#10)

* [434b76b](https://github.com/sireum/hamr-codegen/commit/434b76b) Harden Microkit shared memory: computed sizes, checked layouts, validated reads

* [ce7f7b7](https://github.com/sireum/hamr-codegen/commit/ce7f7b7) Share the monitors' contract checks through a generated observers crate

* [f28809b](https://github.com/sireum/hamr-codegen/commit/f28809b) Refine the stage 7 contract observation plan after review

* [f4d6be6](https://github.com/sireum/hamr-codegen/commit/f4d6be6) Update the test scheduler design doc and plan contract observation

* [23b8df5](https://github.com/sireum/hamr-codegen/commit/23b8df5) Route test scheduler state var injection through extern_c_api.rs

* [f2eb533](https://github.com/sireum/hamr-codegen/commit/f2eb533) Check linked_list_allocator, and flag microkit pins that no check covers

* [a6a2b9e](https://github.com/sireum/hamr-codegen/commit/a6a2b9e) Add a command-driven test scheduler for Microkit system testing

* [5801330](https://github.com/sireum/hamr-codegen/commit/5801330) update submodule

* [d672a68](https://github.com/sireum/hamr-codegen/commit/d672a68) Keep an R2U2 false verdict from being overwritten by a later true one (#9)

* [ad318e4](https://github.com/sireum/hamr-codegen/commit/ad318e4) Run CParserTest in the Linux, macOS and Windows CI matrices

* [dec344b](https://github.com/sireum/hamr-codegen/commit/dec344b) Update test submodule for the reporter parse-failure checks

* [b661b8b](https://github.com/sireum/hamr-codegen/commit/b661b8b) Keep Microkit reporter parse failures from failing codegen

* [7c89f75](https://github.com/sireum/hamr-codegen/commit/7c89f75) Regenerate Act visitors for nested container traversal

* [4041a40](https://github.com/sireum/hamr-codegen/commit/4041a40) Give Windows CI the same 4MB thread stack as Linux

* [46f948d](https://github.com/sireum/hamr-codegen/commit/46f948d) update submodule

* [62ab9d6](https://github.com/sireum/hamr-codegen/commit/62ab9d6) Bump the test submodule for the SysVC Isolette resolution

* [b56f9b0](https://github.com/sireum/hamr-codegen/commit/b56f9b0) Add a CI check that every test suite is run on every platform

* [61dad8c](https://github.com/sireum/hamr-codegen/commit/61dad8c) Add the unlisted test suites to CI and rebalance the matrices

* [736ab8b](https://github.com/sireum/hamr-codegen/commit/736ab8b) update submodule

* [14022f8](https://github.com/sireum/hamr-codegen/commit/14022f8) Bump the GUMBO OSATE plugin to 1.2026.09042016.febee0d9

* [e1b9939](https://github.com/sireum/hamr-codegen/commit/e1b9939) Use placeholder markers for the R2U2 build glue when there is no monitor

* [028ee15](https://github.com/sireum/hamr-codegen/commit/028ee15) Only add the AADL port requires when a monitor is present

* [9e58a35](https://github.com/sireum/hamr-codegen/commit/9e58a35) Emit the C peek API only when an R2U2 monitor is present

* [1e50e91](https://github.com/sireum/hamr-codegen/commit/1e50e91) Generate R2U2 Monitors with HAMR

* [b18aff5](https://github.com/sireum/hamr-codegen/commit/b18aff5) checkVersions: report drift from the upstream releases codegen builds against

* [3651f1e](https://github.com/sireum/hamr-codegen/commit/3651f1e) Bump the pinned kekinian version to d7ce8d3dcb

* [91cd991](https://github.com/sireum/hamr-codegen/commit/91cd991) Build the GCL type hierarchy poset, and export AR := llvm-ar

* [9a18d10](https://github.com/sireum/hamr-codegen/commit/9a18d10) Fixed tipe.

* [d45ea9a](https://github.com/sireum/hamr-codegen/commit/d45ea9a) update repo check

* [56535af](https://github.com/sireum/hamr-codegen/commit/56535af) checkVersions: check the provers-env pins, and fail under no-update

* [2ed68f0](https://github.com/sireum/hamr-codegen/commit/2ed68f0) changelog: regenerate every section, and add install instructions

* [d9eefa6](https://github.com/sireum/hamr-codegen/commit/d9eefa6) update changelog

* [f5d792a](https://github.com/sireum/hamr-codegen/commit/f5d792a) microkit: relativize the model URI a component report carries

* [119313e](https://github.com/sireum/hamr-codegen/commit/119313e) ros2: emit one .msg file per ROS2 datatype, not per AADL alias

* [f85e5e6](https://github.com/sireum/hamr-codegen/commit/f85e5e6) update changelog

* [632353d](https://github.com/sireum/hamr-codegen/commit/632353d) update submodule

* [4fde3de](https://github.com/sireum/hamr-codegen/commit/4fde3de) Run the structs_arrays SysML model in MicrokitBehaviorTests

* [c6e3cf5](https://github.com/sireum/hamr-codegen/commit/c6e3cf5) Document the AADL GUMBO grammar's rejection of postfix on In(...)

* [5b74e18](https://github.com/sireum/hamr-codegen/commit/5b74e18) Make src/lib.rs a contribution target and reject duplicate resources

* [00b4f1c](https://github.com/sireum/hamr-codegen/commit/00b4f1c) microkit: give SMT_OPTS a default that lets vstd verify

* [7d4fd76](https://github.com/sireum/hamr-codegen/commit/7d4fd76) update submodule

* [8edee7f](https://github.com/sireum/hamr-codegen/commit/8edee7f) microkit: migrate VM support to the current libvmm API

* [4cb5bf6](https://github.com/sireum/hamr-codegen/commit/4cb5bf6) microkit: upgrade to Microkit 2.3.0 and the 2026.08 Verus toolchain

* [a52be0b](https://github.com/sireum/hamr-codegen/commit/a52be0b) update changelog

* [1d717b0](https://github.com/sireum/hamr-codegen/commit/1d717b0) install turtlesim
</details>
<br>
<!-- end 4.20261021.b1efad5d -->

<!-- begin 4.20260810.80aad0c2 -->
# [4.20260810.80aad0c2](https://github.com/sireum/kekinian/releases/tag/4.20260810.80aad0c2) 

**ROS2**

  * Added platform-provided types and components, decoupling where a type's realization comes from (generated by codegen, or already present on the platform) from how topics are named, so generated nodes can exchange messages with stock ROS 2 nodes rather than forming a closed system: ``Type_Provenance`` plus the structural ``<ros package>::<Message>`` convention with a ``Native_Name`` escape hatch (a platform-provided type gets no ``.msg`` file and no entry in the interfaces package, and its ROS package becomes a build/runtime dependency), and ``Component_Provenance``, where a platform-provided component generates no code at all -- only a launch entry derived from its classifier, a preserved block for launch configuration, and an ``exec_depend`` so rosdep pulls the stock node

  * Model-carried naming: ``Ros_Namespace`` is applied in node init (both backends) and in the launch entry, and ``Ros_Topic_Name`` is resolved per connection rather than per port -- the declaring end keeps its literal so rcl expands it against that node's own namespace, and the peer is bound to the resolved absolute name.  Consistency checks over the graph the topic names induce report type disagreement and data-port fan-in as errors, and a name match with no modeled connection as information, since that is how a generated node joins a stock one

  * ``rosout`` is now a reserved port name denoting every node's built-in log topic: an out ``rosout`` port emits no publisher and no ``put_`` API and is excluded from the rclc entity counts (on micro-ROS its presence is what enables rcl logging), while an in ``rosout`` port takes the ordinary subscription path pinned to ``/rosout`` and its handler deliberately does not log, since a node subscribed to its own log output would feed itself indefinitely

  * micro-ROS nodes now have AADL dispatch semantics: ``put_<port>`` stages a value that ``sendOutputs`` releases at the end of the dispatch, and each queued port yields at most one arrival per dispatch, so ``_hasEvent`` means what this dispatch received rather than what is pending now (the per-port ring buffer is gone).  Because ``--strict-aadl-mode`` does not reach the micro-ROS nodes, codegen now reports the dispatch semantics those nodes actually get, so a mixed system cannot quietly disagree with the command line

  * Strict-mode rclcpp nodes split the single node mutex into ``state_mutex_`` (port queues) and ``dispatch_mutex_`` (dispatch serialization).  The one mutex had to be held across the user's entry point, so any ``put_``/``get_`` from user code deadlocked on a non-recursive mutex; ``state_mutex_`` also covers the ``receiveInputs``/subscription-callback race ThreadSanitizer caught

  * Generated micro-ROS nodes log via ``RCUTILS_LOG_*_NAMED`` with the node's registered logger name instead of ``printf`` (declaring the rcutils dependency), and ``MESSAGE_TO_STRING`` printers are emitted for micro-ROS payloads

  * Checked micro-ROS init: ``<node>_base_init`` returns ``rcl_ret_t`` and checks each rcl/rclc call through an ``RCL_CHECK`` macro, and the runner reports the status and exits non-zero.  rcl/rclc report entity-creation failures by return code rather than by trapping, so continuing past one left a node that spun normally but silently never published or received

  * micro-ROS subscription buffers are statically sized from the mirror's array dimensions and attached before executor init, keeping this heap-free and adding no ``micro_ros_utilities`` dependency; a lint reports payloads codegen could not size, since undersizing is silent at runtime.  Added ``USER DECLARATIONS`` and ``USER INIT`` preserved blocks for fields codegen cannot size from the model, and a ``node_options`` seam via ``rclc_support_init_with_options`` fed by a preserved argv block

  * Python launch files are generated alongside XML, with the same node set, namespaces and deployment split as the XML generator, plus ``LAUNCH PREAMBLE`` and ``LAUNCH OVERRIDE`` preserved blocks that have no XML counterpart; both formats are always emitted

  * The micro-ROS half of a system gets its own launch file, since those nodes are flashed rather than launched and the agent may already be running elsewhere.  Every node entry carries a preserved ``LAUNCH CONFIG`` block for parameters and remappings, and every launch file a file-level ``LAUNCH ARGUMENTS`` block; marker ids rendered into XML comments are made comment-safe, so an edit to the marker prose cannot produce a launch file no XML parser accepts

  * Added ``launch``, ``launch-py`` and ``launch-xml`` Makefile targets, with ``LAUNCH_ARGS`` for ``ros2 launch`` arguments and ``LAUNCH_FILE`` to select an entry launch file among several systems; the generated readme's Quick Start gains ``make build`` and the launch rows

  * ``ros2OutputWorkspaceDir`` now defaults to ``<output-dir>/ros`` and is canonicalized, so the backend always writes under an absolute base instead of emitting paths relative to the working directory

  * micro-ROS firmware build fixes: ``microros-config`` forwards ``--cmake-force-configure`` (with the separator ``ros2 run`` consumes accounted for) so a changed ``colcon.meta`` cannot leave stale CMake caches behind a target that still reports success, ``build-microros`` runs under ``env -i`` so the build neither inherits nor records unrelated colcon prefix chains, ``RMW_UXRCE_MAX_PUBLISHERS`` accounts for the ``/rosout`` publisher ``rcl_node_init`` creates when rcl logging is on, and an existing ``src/colcon.meta`` is backed up only when it is not already codegen's own copy

  * Fixes: the platform-provided ``exec_depend`` entries in the generated bringup ``package.xml`` are no longer mis-indented, and the ``RCL_COMMAND_LINE_ENABLED`` rationale in the emitted ``colcon.meta``, Makefile and readme is corrected

**General**

  * Added a link to the HAMR website

  * Generated CLI sources record ``$SIREUM_HOME``-relative provenance instead of an absolute machine path

**Backward Incompatibilities**

  * **ROS2**

    * C++ is now the default node language -- ``Cpp`` is the first ``NodesCodeLanguage`` choice.  Python node generation is unimplemented and now reports that it is unsupported, so a plain ``--platform ros2`` run no longer fails unless the node language was also given explicitly

    * The generated ``PRINT_INFO`` / ``PRINT_WARN`` / ``PRINT_ERROR`` macros are renamed to ``LOG_INFO`` / ``LOG_WARN`` / ``LOG_ERROR``

    * The ``HAMR_ROS::RosNodeKind`` property is renamed to ``Ros_Node_Kind``, matching the renamed library attribute

    * A ``Queue_Size`` greater than 1 is now rejected by the linter for every generated ROS2 thread, since only the AADL default of 1 is realized by either backend

    * ``ros2LaunchLanguage`` is no longer consulted -- both launch formats are always emitted -- and the option is expected to be dropped

<details><summary>How to install</summary>

Follow the [latest release version](https://sireum.org/getting-started/#latest-release-bin) instructions,
with ``SIREUM_V`` set to this release's tag:

```
export SIREUM_V=4.20260810.80aad0c2
```

</details>

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20260810.80aad0c2 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [3e6ccaf](https://github.com/sireum/hamr-codegen/commit/3e6ccaf) update submodule

* [6bd2d2f](https://github.com/sireum/hamr-codegen/commit/6bd2d2f) Fix the microros-config target and size the publisher pool for /rosout

* [cb5fdc8](https://github.com/sireum/hamr-codegen/commit/cb5fdc8) Move the Queue_Size check into the linter, keep rosout handlers from logging

* [4bc9b27](https://github.com/sireum/hamr-codegen/commit/4bc9b27) Report the dispatch semantics micro-ROS nodes actually get

* [4c72203](https://github.com/sireum/hamr-codegen/commit/4c72203) Split the strict-mode node mutex into state and dispatch locks

* [2c5265b](https://github.com/sireum/hamr-codegen/commit/2c5265b) Emit MESSAGE_TO_STRING printers for micro-ROS payloads

* [82b20a6](https://github.com/sireum/hamr-codegen/commit/82b20a6) Give micro-ROS nodes AADL dispatch semantics, rename PRINT_* to LOG_*

* [a9f0d13](https://github.com/sireum/hamr-codegen/commit/a9f0d13) ignore internal

* [c06e462](https://github.com/sireum/hamr-codegen/commit/c06e462) update submodule

* [9de8a75](https://github.com/sireum/hamr-codegen/commit/9de8a75) handle queue size for event ports

* [450cd4a](https://github.com/sireum/hamr-codegen/commit/450cd4a) update submodule

* [cae980d](https://github.com/sireum/hamr-codegen/commit/cae980d) Default ROS2 nodes to C++, add Makefile launch targets, fix micro-ROS build

* [1defd1c](https://github.com/sireum/hamr-codegen/commit/1defd1c) update submodule

* [0aef7c2](https://github.com/sireum/hamr-codegen/commit/0aef7c2) ros2: generate Python launch files alongside XML

* [fc797e6](https://github.com/sireum/hamr-codegen/commit/fc797e6) update submodule

* [f3b0d06](https://github.com/sireum/hamr-codegen/commit/f3b0d06) ros2: fix exec_depend indentation in the generated bringup package.xml

* [b022667](https://github.com/sireum/hamr-codegen/commit/b022667) update submodule

* [11c6eb3](https://github.com/sireum/hamr-codegen/commit/11c6eb3) ros2: launch config seams, micro-ROS storage seam, checked rcl init

* [a40bd23](https://github.com/sireum/hamr-codegen/commit/a40bd23) update submodule

* [ffc544b](https://github.com/sireum/hamr-codegen/commit/ffc544b) ros2: platform-provided types, model-carried naming, micro-ROS buffers

* [9114acd](https://github.com/sireum/hamr-codegen/commit/9114acd) ros2: rcutils micro-ROS logging + Ros_Node_Kind rename

* [ea29e49](https://github.com/sireum/hamr-codegen/commit/ea29e49) add link to hamr website

* [9af43e8](https://github.com/sireum/hamr-codegen/commit/9af43e8) update changelog

* [ade952e](https://github.com/sireum/hamr-codegen/commit/ade952e) tweak
</details>
<br>
<!-- end 4.20260810.80aad0c2 -->

<!-- begin 4.20260720.6a05e505 -->
# [4.20260720.6a05e505](https://github.com/sireum/kekinian/releases/tag/4.20260720.6a05e505) 

**Microkit**

  * Added system-property verification: GUMBO system properties/assertions are translated to Verus verification conditions over component contracts, with support for compositions (including multiple compositions, abstract system properties with specializations, and multi-inheritance), per-composition proof crates with make targets, and property VCs organized into separate directories

  * System VCs cover connected ports having integration constraints, event and event-data ports, and the contracts of trusted (non-Rust) components; int-widened GUMBO expressions are coerced to their machine types in Verus

  * Added system-assertion and GUMBO runtime-monitor components along with a generic user-land monitor; the monitor reports user-partition faults

  * Added per-component generation profiles controlling three independent axes (verusVerified, userEditable, emitTestHarness) so, e.g., generated monitors can be emitted as fully-generated plain Rust without Verus annotations or test harnesses

  * Freshly generated Rust/seL4 Microkit PropTest test skeletons now compile and pass out of the box: primitive strategies (e.g. ``i32_strategy_default``/``i32_strategy_cust``) are emitted into ``generators.rs``, and each skeleton input strategy is derived from the component's GUMBO assume clauses -- scalar port/state-variable ranges from compute assumes and per-field struct ranges from integration assumes -- so the default generated tests neither fail to compile (previously they referenced generator functions that were never emitted) nor exhaust the proptest rejection budget

  * Added user-land scheduling with runtime-monitoring support, a ``--scheduling`` CLI option, system schedule nodes, comments identifying scheduling domains, and a 30ms default pacer period; MCS scheduler queue types are now generated even when runtime monitoring is disabled

  * Added ``--sel4-aux-code-dirs`` and ``--sel4-aux-code-symlink`` options for compiling and linking auxiliary C code into component builds (aux objects get flattened names with explicit make rules; aux directories can be symlinked into ``aux_code/`` rather than copied)

  * Added virtual machine + user-land support (guest VM RAM physical addresses, optional memory-region page size, ``linux.dts``/``overlay.dts`` no longer overwritten, removed ``loader.img`` circular dependency)

  * Verus crate dependencies are now obtained from crates.io (Verus 0.0.0-2026-01-25-0057, Rust toolchain pinned to nightly-2026-01-25); added a ``--verus-attribute-syntax`` option to emit Verus attribute syntax instead of the default Verus macro syntax

  * Integration constraints: added spec nodes and reporting artifacts, Logika/Verus/GumboX support for event data port integration constraints, rejection of uninterpreted function uses, and an error report (instead of an internal assertion failure) when connected port datatypes don't match

  * Added composition lints, including a rule rejecting data port fan-ins

  * Fixes: pure event ports on threads with GUMBO integration constraints no longer halt codegen, ``TYPE_OBJS`` are deduplicated to avoid duplicate-symbol linker errors, ``Eq`` is not derived for datatypes containing floats, enum values are emitted fully qualified, port queue sizes greater than 1 are rejected for Rust/GUMBO threads, and the test bridge recovers from poisoned mutexes

**JVM**

  * Added ``update_`` methods to generated SlangCheck profile traits and records

  * Generated GumboX conjunctions use val bindings to enable clause-level failure diagnosis; fixed handler conjunctions

  * Refined GUMBO-to-Slang array handling and the typing of rewritten api expressions

**ROS2**

  * Added microROS support

  * Only types referenced by the model are emitted; added Python ament dependencies

**Attestation**

  * Added a simplified attestation report

**Phantom**

  * Updated Sireum OSATE plugins to 1.2026.07131214.177108b3 and GUMBO plugins to 1.2026.06240925.18efbba7

**General**

  * Added support for GUMBO spec methods in the Microkit and Slang backends

  * All codegen resources are now created via a factory, and file markers are validated against the overwrite flag

  * The CLI long/short key objects (``CliKeys.scala``) and kekinian's ``HAMR.mergeOptionsM`` file-option merging method are now generated via ``build.cmd regen-cli``, keeping them in sync with codegen's CLI options (the hand-maintained merge method had drifted -- e.g. the ROS2 short keys were not handled); generated forms now include tooltips

**Backward Incompatibilities**

  * **Microkit**

    * Verus crate dependencies moved to crates.io and the Rust toolchain is pinned to nightly-2026-01-25; existing projects should regenerate (or manually update) their ``Cargo.toml`` and toolchain files

    * Independence VCs were renamed and per-composition monitor crates now use composition-first names; update any references to the old names

    * The default pacer period is now 30ms

    * Models containing data port fan-ins, or Rust/GUMBO threads whose ports have queue sizes greater than 1, are now rejected

<details><summary>How to install</summary>

Follow the [latest release version](https://sireum.org/getting-started/#latest-release-bin) instructions,
with ``SIREUM_V`` set to this release's tag:

```
export SIREUM_V=4.20260720.6a05e505
```

</details>

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20260720.6a05e505 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [a57e615](https://github.com/sireum/hamr-codegen/commit/a57e615) update submodule

* [9c3b49d](https://github.com/sireum/hamr-codegen/commit/9c3b49d) Fix non-compiling Rust proptest skeletons; derive strategies from GUMBO assumes

* [3bdd572](https://github.com/sireum/hamr-codegen/commit/3bdd572) cli/forms: generate option merging and form tooltips; drop ros2 short keys

* [46bf800](https://github.com/sireum/hamr-codegen/commit/46bf800) update change log

* [13d1356](https://github.com/sireum/hamr-codegen/commit/13d1356) generate cli keys merge option method

* [4edde2e](https://github.com/sireum/hamr-codegen/commit/4edde2e) update submodule

* [2f6c535](https://github.com/sireum/hamr-codegen/commit/2f6c535) update phantom options

* [71875c1](https://github.com/sireum/hamr-codegen/commit/71875c1) update submodule

* [7bc2040](https://github.com/sireum/hamr-codegen/commit/7bc2040) microkit/codegen: don't resolve through an existing symlink when writing resources

* [5f0072a](https://github.com/sireum/hamr-codegen/commit/5f0072a) microkit: add --sel4-aux-code-symlink option

* [7da5ef4](https://github.com/sireum/hamr-codegen/commit/7da5ef4) microkit: flatten aux-code object names and emit explicit build rules

* [e74ea77](https://github.com/sireum/hamr-codegen/commit/e74ea77) Implement --sel4-aux-code-dirs support for Microkit codegen

* [e03df9c](https://github.com/sireum/hamr-codegen/commit/e03df9c) update submodule

* [bee830c](https://github.com/sireum/hamr-codegen/commit/bee830c) update submodule

* [14cae86](https://github.com/sireum/hamr-codegen/commit/14cae86) Fix Microkit codegen halt for pure event ports owned by threads with GUMBO integration constraints (hamr-tutorials BR-02)

* [d774cee](https://github.com/sireum/hamr-codegen/commit/d774cee) microkit: report user-partition faults in the monitor and enlarge its stack

* [82babb2](https://github.com/sireum/hamr-codegen/commit/82babb2) microkit: composition-first crate names for per-composition monitors

* [5d05c7d](https://github.com/sireum/hamr-codegen/commit/5d05c7d) microkit: surface trusted (non-Rust) component contracts in sys proof

* [fb54787](https://github.com/sireum/hamr-codegen/commit/fb54787) microkit: rename independence VCs and document integration-constraint handling

* [4e47fcb](https://github.com/sireum/hamr-codegen/commit/4e47fcb) microkit: coerce int-widened GUMBO exprs to machine types in Verus

* [da2ec12](https://github.com/sireum/hamr-codegen/commit/da2ec12) update submodule

* [489948f](https://github.com/sireum/hamr-codegen/commit/489948f) microkit: support event/event-data ports in system VC generation

* [e253038](https://github.com/sireum/hamr-codegen/commit/e253038) add lint rule to reject data port fan ins

* [423d360](https://github.com/sireum/hamr-codegen/commit/423d360) add composition lints

* [0c2c3e3](https://github.com/sireum/hamr-codegen/commit/0c2c3e3) update submodule

* [dc3d86a](https://github.com/sireum/hamr-codegen/commit/dc3d86a) microkit: generated VCs for connected ports that have integration constraints

* [90521ed](https://github.com/sireum/hamr-codegen/commit/90521ed) update submodule

* [57c3a15](https://github.com/sireum/hamr-codegen/commit/57c3a15) update submdoule

* [f7bb3cc](https://github.com/sireum/hamr-codegen/commit/f7bb3cc) update submodule

* [475f14a](https://github.com/sireum/hamr-codegen/commit/475f14a) remove verus attributes

* [2532453](https://github.com/sireum/hamr-codegen/commit/2532453) update phantom versions

* [eff9bda](https://github.com/sireum/hamr-codegen/commit/eff9bda) update submodule

* [462eeb0](https://github.com/sireum/hamr-codegen/commit/462eeb0) add support for sys prop multi inheritance

* [93738f0](https://github.com/sireum/hamr-codegen/commit/93738f0) update gumbo version script

* [25982c9](https://github.com/sireum/hamr-codegen/commit/25982c9) add support for abstract sys properties and specializations

* [6f5f089](https://github.com/sireum/hamr-codegen/commit/6f5f089) update submodule

* [29fc93e](https://github.com/sireum/hamr-codegen/commit/29fc93e) Add per-component ComponentGenProfile controlling three independent code-generation axes (verusVerified, userEditable, emitTestHarness), seeded from provenance and set per-injector, and rename the provenance flag NonModelElement -> isSynthetic so provenance seeds policy rather than standing in for it. Each monitor injector now picks its profile: the generic userland monitor stays editable/Verus-verified/tested while the gumbo and sys-assert monitors are emitted as fully-generated plain Rust (no Verus, no test harness), with the profile consumed across CRustComponentPlugin, CRustTestingPlugin, GumboRustPlugin, and the monitor plugins. Also fix SlangExpUtil to apply composition port/state-var alias substitutions in the exec/GUMBOX context (not only under Verus) so the exec sys-assert monitor resolves its aliases to api.get_*() calls.

* [df29ad0](https://github.com/sireum/hamr-codegen/commit/df29ad0) reset alias map

* [a6df3dd](https://github.com/sireum/hamr-codegen/commit/a6df3dd) update submodules

* [5dac9ce](https://github.com/sireum/hamr-codegen/commit/5dac9ce) update build props

* [9bfa4e9](https://github.com/sireum/hamr-codegen/commit/9bfa4e9) update submodule

* [9615624](https://github.com/sireum/hamr-codegen/commit/9615624) update cis

* [043a5a5](https://github.com/sireum/hamr-codegen/commit/043a5a5) update submodule

* [ca4656f](https://github.com/sireum/hamr-codegen/commit/ca4656f) microkit: add make artifacts for the composition crates

* [325c1b0](https://github.com/sireum/hamr-codegen/commit/325c1b0) microkit: move property vc into separate directories

* [cc2efd9](https://github.com/sireum/hamr-codegen/commit/cc2efd9) update build props

* [0e4f66f](https://github.com/sireum/hamr-codegen/commit/0e4f66f) update submodule

* [f258f02](https://github.com/sireum/hamr-codegen/commit/f258f02) microkit: add support for multiple compositions

* [a6379d9](https://github.com/sireum/hamr-codegen/commit/a6379d9) update submodule

* [109bb48](https://github.com/sireum/hamr-codegen/commit/109bb48) update phantom versions

* [e6171f5](https://github.com/sireum/hamr-codegen/commit/e6171f5) add sys assert composition support

* [748ceba](https://github.com/sireum/hamr-codegen/commit/748ceba) update submodule

* [b60536e](https://github.com/sireum/hamr-codegen/commit/b60536e) sys assert vc gen checkpoint

* [3eca098](https://github.com/sireum/hamr-codegen/commit/3eca098) sys assert vc gen checkpoint

* [88e55fa](https://github.com/sireum/hamr-codegen/commit/88e55fa) sys asssert vc gen checkpoint

* [2516d5c](https://github.com/sireum/hamr-codegen/commit/2516d5c) update submodule

* [de27683](https://github.com/sireum/hamr-codegen/commit/de27683) update submodule

* [74f6d78](https://github.com/sireum/hamr-codegen/commit/74f6d78) microkit: add vm + userland support

* [cbb556f](https://github.com/sireum/hamr-codegen/commit/cbb556f) update submodule

* [1426bec](https://github.com/sireum/hamr-codegen/commit/1426bec) update build props tipe fix

* [315c947](https://github.com/sireum/hamr-codegen/commit/315c947) sys assert checkpoint

* [c6d91c9](https://github.com/sireum/hamr-codegen/commit/c6d91c9) microkit: sys assert monitor plugin checkpoint

* [f84a270](https://github.com/sireum/hamr-codegen/commit/f84a270) sys assertion checkpoint

* [2d8476a](https://github.com/sireum/hamr-codegen/commit/2d8476a) overflow fix

* [b603cdc](https://github.com/sireum/hamr-codegen/commit/b603cdc) add system schedule nodes

* [8cc8345](https://github.com/sireum/hamr-codegen/commit/8cc8345) update submodule

* [430866b](https://github.com/sireum/hamr-codegen/commit/430866b) update versions

* [bd48dca](https://github.com/sireum/hamr-codegen/commit/bd48dca) update versions

* [4ffcb8e](https://github.com/sireum/hamr-codegen/commit/4ffcb8e) update submodule

* [7eff835](https://github.com/sireum/hamr-codegen/commit/7eff835) update submodule

* [914346a](https://github.com/sireum/hamr-codegen/commit/914346a) microkit: monitor plugin refactoring

* [cc6c776](https://github.com/sireum/hamr-codegen/commit/cc6c776) update submodule

* [b57847a](https://github.com/sireum/hamr-codegen/commit/b57847a) microkit: add 'scheduling' cli option

* [3e1dbcc](https://github.com/sireum/hamr-codegen/commit/3e1dbcc) update expected

* [150aba7](https://github.com/sireum/hamr-codegen/commit/150aba7) microkit: filter out non model ports

* [c87b02a](https://github.com/sireum/hamr-codegen/commit/c87b02a) update submodule

* [56a33b3](https://github.com/sireum/hamr-codegen/commit/56a33b3) microkit: add verus attribute syntax support

* [3bb8102](https://github.com/sireum/hamr-codegen/commit/3bb8102) update submodule

* [abf5fc4](https://github.com/sireum/hamr-codegen/commit/abf5fc4) microkit: add gumbo monitor plugin

* [b3cdc74](https://github.com/sireum/hamr-codegen/commit/b3cdc74) add AADL package name to name map for all AADL datatypes

* [e51b2a1](https://github.com/sireum/hamr-codegen/commit/e51b2a1) update submodule

* [fa0660b](https://github.com/sireum/hamr-codegen/commit/fa0660b) microkit: generate MCS scheduler queue types in the absence of runtime monitoring

* [82f665f](https://github.com/sireum/hamr-codegen/commit/82f665f) microkit: write out mcs misc targets

* [2451f01](https://github.com/sireum/hamr-codegen/commit/2451f01) add design docs

* [439ca10](https://github.com/sireum/hamr-codegen/commit/439ca10) update submodule

* [f92df99](https://github.com/sireum/hamr-codegen/commit/f92df99) fix handler conjunctions

* [6fdef5b](https://github.com/sireum/hamr-codegen/commit/6fdef5b) update submodule

* [4e620f1](https://github.com/sireum/hamr-codegen/commit/4e620f1) Use val bindings in generated GumboX conjunctions for clause-level failure diagnosis

* [4aaf618](https://github.com/sireum/hamr-codegen/commit/4aaf618) slang: add update_ methods to generated SlangCheck profile traits and records

* [7d538e7](https://github.com/sireum/hamr-codegen/commit/7d538e7) upadte submodule

* [50553a7](https://github.com/sireum/hamr-codegen/commit/50553a7) reject uif uses in integration contracts

* [b93d7b1](https://github.com/sireum/hamr-codegen/commit/b93d7b1) microkit: fix nightly toolchain version

* [b9c46e2](https://github.com/sireum/hamr-codegen/commit/b9c46e2) update submodule

* [596c17c](https://github.com/sireum/hamr-codegen/commit/596c17c) ros: readme tweaks

* [9e2cad7](https://github.com/sireum/hamr-codegen/commit/9e2cad7) Bump actions/checkout and actions/cache from v4 to v5 (Node.js 24)

* [95999de](https://github.com/sireum/hamr-codegen/commit/95999de) Fix CI-camkes: remove X11-dependent emacs variants that fail due to debianutils/x11-common version conflict

* [e2de7f6](https://github.com/sireum/hamr-codegen/commit/e2de7f6) update submodule

* [f594661](https://github.com/sireum/hamr-codegen/commit/f594661) refine user-land scheduler

* [762d599](https://github.com/sireum/hamr-codegen/commit/762d599) update submodule

* [538cdff](https://github.com/sireum/hamr-codegen/commit/538cdff) microkit: add user-land scheduling + runtime monitoring support

* [2ef42e9](https://github.com/sireum/hamr-codegen/commit/2ef42e9) update gitignore

* [ff768c6](https://github.com/sireum/hamr-codegen/commit/ff768c6) update ci yml

* [e051a6f](https://github.com/sireum/hamr-codegen/commit/e051a6f) update submodule

* [584547b](https://github.com/sireum/hamr-codegen/commit/584547b) update submodule

* [18c5009](https://github.com/sireum/hamr-codegen/commit/18c5009) update microros gh action

* [63b660a](https://github.com/sireum/hamr-codegen/commit/63b660a) update microros gh action

* [9759868](https://github.com/sireum/hamr-codegen/commit/9759868) update submodule

* [7fe9861](https://github.com/sireum/hamr-codegen/commit/7fe9861) ros: add microros support

* [4b667a7](https://github.com/sireum/hamr-codegen/commit/4b667a7) create all resources via factory

* [c5d2b2b](https://github.com/sireum/hamr-codegen/commit/c5d2b2b) update submodule

* [79fa7e3](https://github.com/sireum/hamr-codegen/commit/79fa7e3) microkit: add 'do not edit' comment to merged msd

* [b36f461](https://github.com/sireum/hamr-codegen/commit/b36f461) update submodule

* [cae2956](https://github.com/sireum/hamr-codegen/commit/cae2956) add validity check of file comments aginst the overwrite flag

* [076dd55](https://github.com/sireum/hamr-codegen/commit/076dd55) update submodule

* [6c0ae4b](https://github.com/sireum/hamr-codegen/commit/6c0ae4b) microkit: proptest fix

* [f10dfaf](https://github.com/sireum/hamr-codegen/commit/f10dfaf) update submoule

* [d94e5e8](https://github.com/sireum/hamr-codegen/commit/d94e5e8) microkit: add runtime monitor component

* [59ff2af](https://github.com/sireum/hamr-codegen/commit/59ff2af) update submodule

* [1e444a0](https://github.com/sireum/hamr-codegen/commit/1e444a0) ros: only emit types that are touched in the model

* [88bcad6](https://github.com/sireum/hamr-codegen/commit/88bcad6) update submodule

* [6f08b7b](https://github.com/sireum/hamr-codegen/commit/6f08b7b) microkit: add comments identifying scheduling domains

* [21954e0](https://github.com/sireum/hamr-codegen/commit/21954e0) update submodule

* [a35368f](https://github.com/sireum/hamr-codegen/commit/a35368f) microkit: add opt page size to memory region, set physical address of guest vm ram

* [0cafdc1](https://github.com/sireum/hamr-codegen/commit/0cafdc1) microkit: emit enum values as fully qualified

* [393a43c](https://github.com/sireum/hamr-codegen/commit/393a43c) microkit: don't build type poset when reporter has errors

* [1917436](https://github.com/sireum/hamr-codegen/commit/1917436) update submodule

* [c1d04fb](https://github.com/sireum/hamr-codegen/commit/c1d04fb) update gumbo phantom version

* [61d1836](https://github.com/sireum/hamr-codegen/commit/61d1836) Adapted to Slang changes.

* [da6d3e8](https://github.com/sireum/hamr-codegen/commit/da6d3e8) Adapted to Slang changes.

* [59899d4](https://github.com/sireum/hamr-codegen/commit/59899d4) update submdoule

* [ba11e84](https://github.com/sireum/hamr-codegen/commit/ba11e84) microkit: remove loader.img circular dep

* [efb88f1](https://github.com/sireum/hamr-codegen/commit/efb88f1) update submodule

* [2b9d3ec](https://github.com/sireum/hamr-codegen/commit/2b9d3ec) microkit: add content marker to vm protection domains

* [fb67a0b](https://github.com/sireum/hamr-codegen/commit/fb67a0b) update submodules

* [190b9a7](https://github.com/sireum/hamr-codegen/commit/190b9a7) microkit: remove circular dependency on loader.img, remove qemu loader.img dependency in system make

* [6320623](https://github.com/sireum/hamr-codegen/commit/6320623) update submodule

* [39ced0e](https://github.com/sireum/hamr-codegen/commit/39ced0e) microkit: don't overwrite linux.dts/overlay.dts

* [8aed500](https://github.com/sireum/hamr-codegen/commit/8aed500) update submdodule

* [1ddb33d](https://github.com/sireum/hamr-codegen/commit/1ddb33d) microkit: Deduplicate TYPE_OBJS to avoid duplicate symbol linker errors

* [57c5ca5](https://github.com/sireum/hamr-codegen/commit/57c5ca5) update submodule

* [741d099](https://github.com/sireum/hamr-codegen/commit/741d099) update submodule

* [5c296c5](https://github.com/sireum/hamr-codegen/commit/5c296c5) microkit: update vmm support

* [8e0c17d](https://github.com/sireum/hamr-codegen/commit/8e0c17d) move plugin to linters

* [b490162](https://github.com/sireum/hamr-codegen/commit/b490162) update submodule

* [e533c2f](https://github.com/sireum/hamr-codegen/commit/e533c2f) microkit: disallow port queues > 1 for rust + gumbo threads

* [b3c4e3a](https://github.com/sireum/hamr-codegen/commit/b3c4e3a) set default pacer time to 30ms

* [a66b223](https://github.com/sireum/hamr-codegen/commit/a66b223) don't overwrite meta program

* [4549d4b](https://github.com/sireum/hamr-codegen/commit/4549d4b) update submodule

* [2250a33](https://github.com/sireum/hamr-codegen/commit/2250a33) microkit: don't derive Eq when datatype contains floats

* [3409616](https://github.com/sireum/hamr-codegen/commit/3409616) checkpoint

* [f879390](https://github.com/sireum/hamr-codegen/commit/f879390) checkpoint

* [8d264fa](https://github.com/sireum/hamr-codegen/commit/8d264fa) update submodule

* [cb24ae0](https://github.com/sireum/hamr-codegen/commit/cb24ae0) checkpoint

* [c6c3c64](https://github.com/sireum/hamr-codegen/commit/c6c3c64) checkpoint

* [e46166d](https://github.com/sireum/hamr-codegen/commit/e46166d) microkit: move c connection and thread processing to plugins

* [27f80b1](https://github.com/sireum/hamr-codegen/commit/27f80b1) resolve method names when called from gumbo lib context

* [0fda88c](https://github.com/sireum/hamr-codegen/commit/0fda88c) update submodule

* [d941864](https://github.com/sireum/hamr-codegen/commit/d941864) microkit: fix verus crate dependencies

* [8d00134](https://github.com/sireum/hamr-codegen/commit/8d00134) microkit: guard against ill formed content

* [d07b10f](https://github.com/sireum/hamr-codegen/commit/d07b10f) fix spelling

* [6941375](https://github.com/sireum/hamr-codegen/commit/6941375) Adapted to ParseTree changes.

* [c4bc5fe](https://github.com/sireum/hamr-codegen/commit/c4bc5fe) add integration constraint spec node

* [cb03607](https://github.com/sireum/hamr-codegen/commit/cb03607) update submodule

* [2eff682](https://github.com/sireum/hamr-codegen/commit/2eff682) add integration constraint reporting artifacts

* [95e1f4b](https://github.com/sireum/hamr-codegen/commit/95e1f4b) update gumbo plugin version

* [9e807de](https://github.com/sireum/hamr-codegen/commit/9e807de) update submodule

* [eb0c93b](https://github.com/sireum/hamr-codegen/commit/eb0c93b) microkit: add logika/verus/gumbox support for event data port integration constraints, type and resolve array indexing type helper methods

* [9b83311](https://github.com/sireum/hamr-codegen/commit/9b83311) add pos opts

* [26389e0](https://github.com/sireum/hamr-codegen/commit/26389e0) add error report instead of assert error when connected port datatypes don't match

* [2219dfa](https://github.com/sireum/hamr-codegen/commit/2219dfa) update submodule

* [74a8850](https://github.com/sireum/hamr-codegen/commit/74a8850) microkit: Recover from poisoned mutexes in test bridge to prevent cascading failures across tests

* [e5debf3](https://github.com/sireum/hamr-codegen/commit/e5debf3) update submodule

* [f78da3e](https://github.com/sireum/hamr-codegen/commit/f78da3e) update gumbo

* [7d6208e](https://github.com/sireum/hamr-codegen/commit/7d6208e) microkit/slang: add spec methods

* [ff7de31](https://github.com/sireum/hamr-codegen/commit/ff7de31) Updated copyright years.

* [cb205fe](https://github.com/sireum/hamr-codegen/commit/cb205fe) update submodule

* [9d8e934](https://github.com/sireum/hamr-codegen/commit/9d8e934) slang: refine array handling

* [7cba603](https://github.com/sireum/hamr-codegen/commit/7cba603) microkit: switch to crate.io for verus crate dependencies, update verus to 0.0.0-2026-01-25-0057

* [7401f76](https://github.com/sireum/hamr-codegen/commit/7401f76) slang: don't add 'value' to option opts

* [c11d192](https://github.com/sireum/hamr-codegen/commit/c11d192) update submodule

* [7686840](https://github.com/sireum/hamr-codegen/commit/7686840) use fully qualified name when looking up gumbo methods

* [6f9d8ca](https://github.com/sireum/hamr-codegen/commit/6f9d8ca) ensure array base type are resolved

* [ce74a2f](https://github.com/sireum/hamr-codegen/commit/ce74a2f) update submodule

* [e4c5525](https://github.com/sireum/hamr-codegen/commit/e4c5525) add simplified attestation report

* [3e67190](https://github.com/sireum/hamr-codegen/commit/3e67190) switch to docker image of ubuntu-24.04 for ci

* [6c3f313](https://github.com/sireum/hamr-codegen/commit/6c3f313) fix typing for rewritten api expressions

* [85ba9fc](https://github.com/sireum/hamr-codegen/commit/85ba9fc) update submodule

* [bfbac77](https://github.com/sireum/hamr-codegen/commit/bfbac77) update ros2 tests

* [77e0899](https://github.com/sireum/hamr-codegen/commit/77e0899) add ros2 python ament deps

* [114f887](https://github.com/sireum/hamr-codegen/commit/114f887) add ros2 python ament deps

* [9528471](https://github.com/sireum/hamr-codegen/commit/9528471) add ros2 python ament deps
</details>
<br>
<!-- end 4.20260720.6a05e505 -->

<!-- begin 4.20260115.7c92e7f9 -->
# [4.20260115.7c92e7f9](https://github.com/sireum/kekinian/releases/tag/4.20260115.7c92e7f9) 

**Microkit**

  * Added Verus/Rust support for GUMBO library annexes; generated GUMBO library functions are placed at the crate level

  * Added support for array expressions in SysMLv2 GUMBO contracts, fixed the rewriting of structs containing arrays, and quantified spec expressions now use the implication operator with an 'inferred' trigger for the first indexed use of a quantified variable

  * Verus spec methods returning numeric types now explicitly cast their return value to the expected type

  * The static schedule is now emitted to a separate user-editable ``microkit.schedule.xml`` file that is referenced from the system description

  * Generated component unit tests moved into the crate-internal ``src/test`` module, and the test apis moved from ``bridge/test_api.rs`` to ``test_util/test_apis.rs``

  * The Verus and testing make targets no longer depend on the microkit target; added clean targets for Rust components; seL4 include directories are no longer passed when verifying

  * seL4 crate dependencies are now tied to a GitHub release and Microkit dependency versions are centralized in ``microkit_versions.properties``; updated Verus dependencies to 0.2026.01.02.6f52890

  * Added C API artifacts and Rust consts to the codegen report

  * Added support for the ``Implementation_Language`` property (in addition to ``Microkit_Language``)

  * Domain 0 is no longer scheduled when its budget is exhausted

  * Added lint rejecting Z string interpolations in GUMBO contracts

**JVM**

  * Only datatypes referenced by the model are emitted; sergen/slangcheck file arguments are sorted for deterministic output

  * Empty Logika contracts are no longer generated

**Phantom**

  * Updated GUMBO OSATE plugins to 1.2025.11101714.aaeb57a0 (OSATE remains at 2.17)

**General**

  * Added placeholder markers (in addition to begin/end block markers) for preserving user-provided content in generated files

  * GUMBO library functions residing in the same package as a component are now imported automatically

  * Added recognition of additional OMG base-type prefixes for AADL/SysMLv2

  * Codegen plugins are no longer finalized when the reporter contains errors

  * Added the changelog generation script (``bin/scripts/updateChangelog.cmd``)

**Backward Incompatibilities**

  * **Microkit**

    * Generated test locations changed: component unit tests now live in the crate-internal ``src/test`` module (previously ``src/tests.rs``) and the test apis in ``test_util/test_apis.rs`` (previously ``bridge/test_api.rs``).  Existing projects should delete the old files and rerun codegen, updating any ``mod``/``use`` declarations that referenced the old locations.

    * The static schedule now resides in the user-editable ``microkit.schedule.xml``; custom schedules previously maintained in the system description file should be moved there.

<details><summary>How to install</summary>

Follow the [latest release version](https://sireum.org/getting-started/#latest-release-bin) instructions,
with ``SIREUM_V`` set to this release's tag:

```
export SIREUM_V=4.20260115.7c92e7f9
```

</details>

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20260115.7c92e7f9 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [78404c9](https://github.com/sireum/hamr-codegen/commit/78404c9) update submodule

* [5afea82](https://github.com/sireum/hamr-codegen/commit/5afea82) update submodule

* [209bb65](https://github.com/sireum/hamr-codegen/commit/209bb65) microkit: support array expressions in sysmlv2 GUMBO contracts

* [e4fdbc0](https://github.com/sireum/hamr-codegen/commit/e4fdbc0) update submodule

* [dd97db9](https://github.com/sireum/hamr-codegen/commit/dd97db9) slang: remove arsit fields

* [d3a48d3](https://github.com/sireum/hamr-codegen/commit/d3a48d3) update submdoule

* [1ebfe5e](https://github.com/sireum/hamr-codegen/commit/1ebfe5e) slang: only emit types touched by the model, sort sergen/slangcheck file args

* [c8fcd64](https://github.com/sireum/hamr-codegen/commit/c8fcd64) remove gumbo resolved expression map

* [c648814](https://github.com/sireum/hamr-codegen/commit/c648814) add placeholder marker support

* [69f4122](https://github.com/sireum/hamr-codegen/commit/69f4122) microkit: support Implementation_Language rather than Mickrokit_Language

* [613d482](https://github.com/sireum/hamr-codegen/commit/613d482) tweak error message

* [1277bd0](https://github.com/sireum/hamr-codegen/commit/1277bd0) update submodule

* [600cd4b](https://github.com/sireum/hamr-codegen/commit/600cd4b) microkit: explicitly cast return value to expected type for verus spec methods that return a numeric type

* [8e4b0ac](https://github.com/sireum/hamr-codegen/commit/8e4b0ac) microkit: add consts to report

* [6c12557](https://github.com/sireum/hamr-codegen/commit/6c12557) update submodule

* [1f447db](https://github.com/sireum/hamr-codegen/commit/1f447db) microkit: add verus/rust support for GUMBO library annexes

* [ed6778a](https://github.com/sireum/hamr-codegen/commit/ed6778a) update submodule

* [12cf6a2](https://github.com/sireum/hamr-codegen/commit/12cf6a2) microkit: update verus crate dependencies to 0.2025.11.23.41c5885

* [4421ce5](https://github.com/sireum/hamr-codegen/commit/4421ce5) microkit: move verus gumbo functions to crate level

* [cf9da1e](https://github.com/sireum/hamr-codegen/commit/cf9da1e) microkit: tie sel4 crate dependencies to github release

* [4f29a72](https://github.com/sireum/hamr-codegen/commit/4f29a72) microkit: clarify provisioning message

* [c551cb7](https://github.com/sireum/hamr-codegen/commit/c551cb7) microkit: fix gumbox pre cond template, ignore case when matching aadl names

* [86e5fbe](https://github.com/sireum/hamr-codegen/commit/86e5fbe) remove native build option for standalone

* [8e260cd](https://github.com/sireum/hamr-codegen/commit/8e260cd) logika: prevent generation of empty contracts

* [57e57bd](https://github.com/sireum/hamr-codegen/commit/57e57bd) update submodule

* [ffc486c](https://github.com/sireum/hamr-codegen/commit/ffc486c) microkit: update verus crate deps to 0.2025.11.15.db81a74

* [8ec7ff1](https://github.com/sireum/hamr-codegen/commit/8ec7ff1) don't finalize plugins if reporter has errors

* [49c0c61](https://github.com/sireum/hamr-codegen/commit/49c0c61) add new aadl/smsmlv2 omg base type prefixes

* [ab17d6d](https://github.com/sireum/hamr-codegen/commit/ab17d6d) add alias to type map

* [ce0ff5f](https://github.com/sireum/hamr-codegen/commit/ce0ff5f) microkit: add comments to test apis

* [9b48d21](https://github.com/sireum/hamr-codegen/commit/9b48d21) update phantom props

* [4815221](https://github.com/sireum/hamr-codegen/commit/4815221) update submodule

* [7cceb62](https://github.com/sireum/hamr-codegen/commit/7cceb62) microkit: 'infer' trigger for the first indexed use of a quantified variable in an indexing expression

* [bb677f1](https://github.com/sireum/hamr-codegen/commit/bb677f1) microkit: place schedule in editable xml file, disallow Z string interpolates

* [2f0e5bc](https://github.com/sireum/hamr-codegen/commit/2f0e5bc) update submodule

* [d144202](https://github.com/sireum/hamr-codegen/commit/d144202) update build props

* [5e0b12c](https://github.com/sireum/hamr-codegen/commit/5e0b12c) microkit: update verus deps to 0.2025.10.24.ea096f2, update linux-raw-sys def to 0.12.0

* [f515f77](https://github.com/sireum/hamr-codegen/commit/f515f77) install hamr tools to codegen/bin

* [23335db](https://github.com/sireum/hamr-codegen/commit/23335db) microkit: reject (for now) models containing gumbo library annexes

* [9168139](https://github.com/sireum/hamr-codegen/commit/9168139) gumbo: import gumbo library functions that are in the same package as a component

* [528d3b2](https://github.com/sireum/hamr-codegen/commit/528d3b2) gumbo: import gumbo library functions that are in the same package as a component

* [b9107e8](https://github.com/sireum/hamr-codegen/commit/b9107e8) microkit: fix rewriting of structs with arrays, use implication operator for spec forall

* [d28fa50](https://github.com/sireum/hamr-codegen/commit/d28fa50) microkit: correct test resources attributes

* [d469551](https://github.com/sireum/hamr-codegen/commit/d469551) update changelog

* [a892bc2](https://github.com/sireum/hamr-codegen/commit/a892bc2) update submodule

* [70d52c5](https://github.com/sireum/hamr-codegen/commit/70d52c5) microkit: update verus dependencies to 0.2025.10.17.709c482

* [870f8fd](https://github.com/sireum/hamr-codegen/commit/870f8fd) microkit: don't schedule domain 0 if budget is exhausted, add MSD marker to resource

* [eb6992f](https://github.com/sireum/hamr-codegen/commit/eb6992f) update submodule

* [3ca62d3](https://github.com/sireum/hamr-codegen/commit/3ca62d3) microkit: move unit test to internal src/test module

* [cf12ef5](https://github.com/sireum/hamr-codegen/commit/cf12ef5) fix tag name

* [6198ed0](https://github.com/sireum/hamr-codegen/commit/6198ed0) update changelog

* [85c6bcf](https://github.com/sireum/hamr-codegen/commit/85c6bcf) update submodule

* [263f6bc](https://github.com/sireum/hamr-codegen/commit/263f6bc) update build props

* [cf4b230](https://github.com/sireum/hamr-codegen/commit/cf4b230) microkit: add c api artifacts to codegen report

* [6e89eb6](https://github.com/sireum/hamr-codegen/commit/6e89eb6) update submodule

* [8fcd52c](https://github.com/sireum/hamr-codegen/commit/8fcd52c) microkit: Remove dependency on microkit for verus and testing targets. Added clean target for rust components.

* [de1d587](https://github.com/sireum/hamr-codegen/commit/de1d587) update submodule

* [bba1348](https://github.com/sireum/hamr-codegen/commit/bba1348) microkit: don't pass sel4 include dirs when verifying

* [0569472](https://github.com/sireum/hamr-codegen/commit/0569472) update changelog

* [ac97ca7](https://github.com/sireum/hamr-codegen/commit/ac97ca7) update submodule

* [d23d0b6](https://github.com/sireum/hamr-codegen/commit/d23d0b6) microkit: update verus dependencies to 0.2025.09.25.04e8687 release

* [6b056fd](https://github.com/sireum/hamr-codegen/commit/6b056fd) move scripts

* [9e82bc0](https://github.com/sireum/hamr-codegen/commit/9e82bc0) update changelog
</details>
<br>
<!-- end 4.20260115.7c92e7f9 -->

<!-- begin 4.20250924.c877daf -->
# [4.20250924.c877daf](https://github.com/sireum/kekinian/releases/tag/4.20250924.c877daf) 

**Microkit**

  * Added PreState containers and put_concrete_input methods to test apis

  * Added support for smc and passive attributes for protection domains

  * Added inverted markers to microkit system description file to allow use contributions

  * Updated Verus dependencies to 0.2025.09.07.6129810

  * Makefiles use cargo-verus by default for building/verification

  * Added missing getter integration constraints to the unverified apis

  * Added custom proptest strategies for AADL enums

**Phantom**

  * Updated to OSATE 2.17

**Backward Incompatibilities**

  * **Microkit**

    * ``lib.rs`` now calls a new ``logging::init_logging`` method introduced in this release.  This adds supporting infrastructure for improved logging setup.  Codegen does not overwrite ``src/logging.rs`` so developers must manually update this file to match the current version (e.g. [diff](https://github.com/loonwerks/INSPECTA-models/compare/ed1f7d4f37a265d8acec08869a272a0766f4ead8..8787ed906601c7365f2a6fabe769b4cea6e65014?path=isolette/hamr/microkit/crates/thermostat_rt_mhs_mhs/src/logging.rs#diff-77db27613bbbe4a3713275fe6f6c87566f2db95c6f997bed59f46f8864e9bcef)), or delete the file and rerun codegen to regenerate it.

      To remove all ``src/logging.rs`` files recursively from the project:

      ```
      find . -path "*/src/logging.rs" -type f -delete
      ```

    * ``test_api::testComputeCBwLV`` method is no longer generated for components that do do not contain GUMBO state variables.  Existing test cases making use of this method should be deleted, or rewritten to use ``test_api::testComputCB`` instead.

<details><summary>How to install</summary>

Follow the [latest release version](https://sireum.org/getting-started/#latest-release-bin) instructions,
with ``SIREUM_V`` set to this release's tag:

```
export SIREUM_V=4.20250924.c877daf
```

</details>

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20250924.c877daf https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [5f7072a](https://github.com/sireum/hamr-codegen/commit/5f7072a) update submodule

* [36dcd70](https://github.com/sireum/hamr-codegen/commit/36dcd70) microkit: add put_concrete_input test apis

* [665d668](https://github.com/sireum/hamr-codegen/commit/665d668) microkit: add put_concrete_input test apis

* [c311fc1](https://github.com/sireum/hamr-codegen/commit/c311fc1) update phantom to 2.17

* [c7b2ce7](https://github.com/sireum/hamr-codegen/commit/c7b2ce7) add microkit support for smc and passive protection domain attributes

* [3933605](https://github.com/sireum/hamr-codegen/commit/3933605) update submodule

* [38117b2](https://github.com/sireum/hamr-codegen/commit/38117b2) update build props

* [a8d1ebc](https://github.com/sireum/hamr-codegen/commit/a8d1ebc) update submodule

* [11ea33d](https://github.com/sireum/hamr-codegen/commit/11ea33d) add invert markes to msd

* [e48188e](https://github.com/sireum/hamr-codegen/commit/e48188e) don't replace new lines in json files

* [198598e](https://github.com/sireum/hamr-codegen/commit/198598e) update submodule

* [604eb1e](https://github.com/sireum/hamr-codegen/commit/604eb1e) update to verus 0.2025.09.07.6129810 switch to use cargo-verus add get integration constraints to unverified apis add custom proptest strategies for enums
</details>
<br>
<!-- end 4.20250924.c877daf -->

<!-- begin 4.20250825.20d1bda -->
# [4.20250825.20d1bda](https://github.com/sireum/kekinian/releases/tag/4.20250825.20d1bda) 

**Microkit**

  * Added attestation plugin

  * Added Microkit codegen reporting plugin

<details><summary>How to install</summary>

Follow the [latest release version](https://sireum.org/getting-started/#latest-release-bin) instructions,
with ``SIREUM_V`` set to this release's tag:

```
export SIREUM_V=4.20250825.20d1bda
```

</details>

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20250825.20d1bda https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [de01932](https://github.com/sireum/hamr-codegen/commit/de01932) echo provisioning when verbose

* [b4c649a](https://github.com/sireum/hamr-codegen/commit/b4c649a) normalize newlines

* [91e2f74](https://github.com/sireum/hamr-codegen/commit/91e2f74) update submodule

* [596f031](https://github.com/sireum/hamr-codegen/commit/596f031) resolve plugin loop

* [e1b2197](https://github.com/sireum/hamr-codegen/commit/e1b2197) set exit code when appraisal fails

* [47325e2](https://github.com/sireum/hamr-codegen/commit/47325e2) camkes container tweak

* [339672f](https://github.com/sireum/hamr-codegen/commit/339672f) dewin paths

* [116a317](https://github.com/sireum/hamr-codegen/commit/116a317) camkes container tweak

* [74bad8f](https://github.com/sireum/hamr-codegen/commit/74bad8f) remove attestation hack

* [b461bff](https://github.com/sireum/hamr-codegen/commit/b461bff) tweak

* [09833c9](https://github.com/sireum/hamr-codegen/commit/09833c9) add language prefix to attestation files

* [1a0099f](https://github.com/sireum/hamr-codegen/commit/1a0099f) mod name

* [972ea04](https://github.com/sireum/hamr-codegen/commit/972ea04) update submodule

* [5448a33](https://github.com/sireum/hamr-codegen/commit/5448a33) add attestation plugin

* [91c9a94](https://github.com/sireum/hamr-codegen/commit/91c9a94) t

* [951f674](https://github.com/sireum/hamr-codegen/commit/951f674) tipe fix

* [470534c](https://github.com/sireum/hamr-codegen/commit/470534c) relativize paths in json files

* [12efc23](https://github.com/sireum/hamr-codegen/commit/12efc23) update submodule

* [85d83d1](https://github.com/sireum/hamr-codegen/commit/85d83d1) add tool report

* [54585ae](https://github.com/sireum/hamr-codegen/commit/54585ae) update submodule

* [cee4ff3](https://github.com/sireum/hamr-codegen/commit/cee4ff3) add codegen reporting
</details>
<br>
<!-- end 4.20250825.20d1bda -->

<!-- begin 4.20250721.f13c8b0e -->
# [4.20250721.f13c8b0e](https://github.com/sireum/kekinian/releases/tag/4.20250721.f13c8b0e) 

**Microkit**

  * Added proptest support

  * Added testing apis to bridge/testing_apis.rs 

  * Switched from Hamr::Bit_Codec_Max_Size to Memory_Properties::Data_Size when specifying the maximum size required to store a value of an AADL datatype

<details><summary>How to install</summary>

Follow the [latest release version](https://sireum.org/getting-started/#latest-release-bin) instructions,
with ``SIREUM_V`` set to this release's tag:

```
export SIREUM_V=4.20250721.f13c8b0e
```

</details>

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20250721.f13c8b0e https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [8961e7b](https://github.com/sireum/hamr-codegen/commit/8961e7b) tipe fixes

* [160b3f1](https://github.com/sireum/hamr-codegen/commit/160b3f1) add proptest support

* [5377e87](https://github.com/sireum/hamr-codegen/commit/5377e87) tipe fix

* [1fa27dd](https://github.com/sireum/hamr-codegen/commit/1fa27dd) update submodule

* [5cfb420](https://github.com/sireum/hamr-codegen/commit/5cfb420) switch to Data_Size property

* [72a4532](https://github.com/sireum/hamr-codegen/commit/72a4532) add testing apis

* [84ae959](https://github.com/sireum/hamr-codegen/commit/84ae959) update submodule

* [8c0bd65](https://github.com/sireum/hamr-codegen/commit/8c0bd65) add repo check

* [63a98f0](https://github.com/sireum/hamr-codegen/commit/63a98f0) add microkit behavior tests
</details>
<br>
<!-- end 4.20250721.f13c8b0e -->

<!-- begin 4.20250630.0392c909 -->
# [4.20250630.0392c909](https://github.com/sireum/kekinian/releases/tag/4.20250630.0392c909) 

**Microkit**

  * Uses conjunction instead of implication when emitting Verus/Rust quantified expressions

  * Use cargo when verifying via Verus

  * Added Microkit AADL-profile linter

  * Use macros for for exec versions of implications to ensure proper short-circuit evaluations

  * Added GUMBO to Verus array support

**JVM**

  * Use the first enum value instead of byOrdinal(0) for enums when emitting example api usage

  * Added support for fixed-sized AADL array datatypes 

  * Added GUMBO to Slang/Logika array support

**Phantom**

  * Update to use OSATE 2.16

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20250630.0392c909 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [2162bad](https://github.com/sireum/hamr-codegen/commit/2162bad) update submodule

* [ba85cea](https://github.com/sireum/hamr-codegen/commit/ba85cea) build props

* [43059ed](https://github.com/sireum/hamr-codegen/commit/43059ed) update submodule

* [69d6df4](https://github.com/sireum/hamr-codegen/commit/69d6df4) use conjunction instead of implication when rewriting quantification expressions

* [f62bb30](https://github.com/sireum/hamr-codegen/commit/f62bb30) update submodule

* [bda9737](https://github.com/sireum/hamr-codegen/commit/bda9737) use cargo for verus

* [2f62858](https://github.com/sireum/hamr-codegen/commit/2f62858) update submodule

* [e8666e0](https://github.com/sireum/hamr-codegen/commit/e8666e0) refine array message

* [388792e](https://github.com/sireum/hamr-codegen/commit/388792e) rewrite T/F Idents

* [ec105fb](https://github.com/sireum/hamr-codegen/commit/ec105fb) update submodule

* [0588322](https://github.com/sireum/hamr-codegen/commit/0588322) update build props

* [da2b40f](https://github.com/sireum/hamr-codegen/commit/da2b40f) add support for fixed, bounded, unbounded arrays.

* [ed60c1d](https://github.com/sireum/hamr-codegen/commit/ed60c1d) update submodule

* [48b5138](https://github.com/sireum/hamr-codegen/commit/48b5138) update submodule

* [6d84ca6](https://github.com/sireum/hamr-codegen/commit/6d84ca6) update build props

* [6db5df6](https://github.com/sireum/hamr-codegen/commit/6db5df6) adapt to changes to ArrayType, add linter

* [a36f224](https://github.com/sireum/hamr-codegen/commit/a36f224) add gumbo array support for jvm

* [1032e6a](https://github.com/sireum/hamr-codegen/commit/1032e6a) update submodule

* [85914bc](https://github.com/sireum/hamr-codegen/commit/85914bc) mickrokit: use macros for exec versions of implication, fix testing port get apis for event data ports

* [8f970d4](https://github.com/sireum/hamr-codegen/commit/8f970d4) Fixed pattern var binding name shadowing check.

* [6705e8e](https://github.com/sireum/hamr-codegen/commit/6705e8e) update submodule

* [0928e1e](https://github.com/sireum/hamr-codegen/commit/0928e1e) update osate version
</details>
<br>
<!-- end 4.20250630.0392c909 -->

<!-- begin 4.20250603.ae9204b1 -->
# [4.20250603.ae9204b1](https://github.com/sireum/kekinian/releases/tag/4.20250603.ae9204b1) 

**GUMBO**

   * Added AADL array datatype support

**Ros2**

  * Added example api usage to the generated behavior code

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20250603.ae9204b1 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [8ffcee9](https://github.com/sireum/hamr-codegen/commit/8ffcee9) update submodule

* [c7e891b](https://github.com/sireum/hamr-codegen/commit/c7e891b) update versions

* [a98ab33](https://github.com/sireum/hamr-codegen/commit/a98ab33) update versions

* [8475f1f](https://github.com/sireum/hamr-codegen/commit/8475f1f) update instructions

* [9ebb427](https://github.com/sireum/hamr-codegen/commit/9ebb427) update submodule

* [20a8957](https://github.com/sireum/hamr-codegen/commit/20a8957) add array gubmo/x support

* [538a5a4](https://github.com/sireum/hamr-codegen/commit/538a5a4) allow plugins to be disabled, adapt to gumbo changes

* [9afe71a](https://github.com/sireum/hamr-codegen/commit/9afe71a) Actually fixed the bug, and minor formatting changes

* [fbe4c8d](https://github.com/sireum/hamr-codegen/commit/fbe4c8d) Another pass at fixing the bug

* [792d98b](https://github.com/sireum/hamr-codegen/commit/792d98b) Fixed minor bug

* [d8c99c8](https://github.com/sireum/hamr-codegen/commit/d8c99c8) Completed behavior code example code generation

* [29510c1](https://github.com/sireum/hamr-codegen/commit/29510c1) Added behavior code examples

* [feb77fb](https://github.com/sireum/hamr-codegen/commit/feb77fb) Removed code that caused type-check error

* [f478159](https://github.com/sireum/hamr-codegen/commit/f478159) Added ROS2 codegen option (invertTopicBinding) and added topic inversion option into generator

* [1fd9809](https://github.com/sireum/hamr-codegen/commit/1fd9809) Overhauled launch files; also bug fixes
</details>
<br>
<!-- end 4.20250603.ae9204b1 -->

<!-- begin 4.20250421.c5f6fe7d -->
# [4.20250421.c5f6fe7d](https://github.com/sireum/kekinian/releases/tag/4.20250421.c5f6fe7d) 

**Microkit**

  * logging.rs no longer overwritten

  * Add verify and test entries to rust crate Makefiles

  * Added GUMBO to Verus translation support

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20250421.c5f6fe7d https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [8dff417](https://github.com/sireum/hamr-codegen/commit/8dff417) update submodule

* [e84ece1](https://github.com/sireum/hamr-codegen/commit/e84ece1) don't overwrite logging.rs, make app optional, allows new to be non-const

* [e2c7834](https://github.com/sireum/hamr-codegen/commit/e2c7834) update submodule

* [ae96283](https://github.com/sireum/hamr-codegen/commit/ae96283) update submodule

* [3d84a33](https://github.com/sireum/hamr-codegen/commit/3d84a33) remove warnings

* [f385067](https://github.com/sireum/hamr-codegen/commit/f385067) fix array/string handling

* [a44734b](https://github.com/sireum/hamr-codegen/commit/a44734b) update submodule

* [520a0eb](https://github.com/sireum/hamr-codegen/commit/520a0eb) fix annex clause lookup

* [8a5d807](https://github.com/sireum/hamr-codegen/commit/8a5d807) always use classifier when referring to data components

* [2ca8df2](https://github.com/sireum/hamr-codegen/commit/2ca8df2) tipe fix

* [f31ca2c](https://github.com/sireum/hamr-codegen/commit/f31ca2c) add crusty makefile verify and test entries

* [1e01ceb](https://github.com/sireum/hamr-codegen/commit/1e01ceb) further slang exp 2 rust refinements, add slang exp 2 rust test suite, add Slang interpolates imports for Slang APIs

* [1b10892](https://github.com/sireum/hamr-codegen/commit/1b10892) refined Slang to Rust expression translation

* [c58377d](https://github.com/sireum/hamr-codegen/commit/c58377d) merge fork, add microkit plugin support, add verus support

* [63ff928](https://github.com/sireum/hamr-codegen/commit/63ff928) merge auxResources

* [cbfdff5](https://github.com/sireum/hamr-codegen/commit/cbfdff5) added changelog
</details>
<br>
<!-- end 4.20250421.c5f6fe7d -->

<!-- begin 4.20250321.dc36763 -->
# [4.20250321.dc36763](https://github.com/sireum/kekinian/releases/tag/4.20250321.dc36763) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20250321.dc36763 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [06e4a3e](https://github.com/sireum/hamr-codegen/commit/06e4a3e) use passed in reporter

* [6642db8](https://github.com/sireum/hamr-codegen/commit/6642db8) update submodule

* [2b3cf90](https://github.com/sireum/hamr-codegen/commit/2b3cf90) update build props

* [c062836](https://github.com/sireum/hamr-codegen/commit/c062836) add finalizePlugin

* [b25bc58](https://github.com/sireum/hamr-codegen/commit/b25bc58) refactor plugin architecture

* [ed9d34b](https://github.com/sireum/hamr-codegen/commit/ed9d34b) correct gumbo positions, cleanup

* [1f818cf](https://github.com/sireum/hamr-codegen/commit/1f818cf) Added unclonable record and anvil.{hls, test} annotation support.

* [10231c8](https://github.com/sireum/hamr-codegen/commit/10231c8) Refactored Slang modules.

* [de2e4e6](https://github.com/sireum/hamr-codegen/commit/de2e4e6) update submodule

* [19ac373](https://github.com/sireum/hamr-codegen/commit/19ac373) update build props

* [50e9078](https://github.com/sireum/hamr-codegen/commit/50e9078) ensure ostate/gumbo derived binary expressions have a position for the operator

* [fe6f516](https://github.com/sireum/hamr-codegen/commit/fe6f516) update submodule

* [ad20c0a](https://github.com/sireum/hamr-codegen/commit/ad20c0a) update build prop

* [fabd72e](https://github.com/sireum/hamr-codegen/commit/fabd72e) update submodule

* [38738e4](https://github.com/sireum/hamr-codegen/commit/38738e4) t

* [c947be8](https://github.com/sireum/hamr-codegen/commit/c947be8) update keys

* [a88f419](https://github.com/sireum/hamr-codegen/commit/a88f419) Regenerated datatype-examples results

* [99e93c4](https://github.com/sireum/hamr-codegen/commit/99e93c4) Ignoring user code retention tests (relied on results directory, which isn't part of the git repo)

* [51da299](https://github.com/sireum/hamr-codegen/commit/51da299) Removed code that caused type-check error

* [a2f4e86](https://github.com/sireum/hamr-codegen/commit/a2f4e86) Added ROS2 codegen option (invertTopicBinding) and added topic inversion option into generator

* [1c8078b](https://github.com/sireum/hamr-codegen/commit/1c8078b) Added sections for user-added content that won't be overwritten during code regeneration

* [e529aa3](https://github.com/sireum/hamr-codegen/commit/e529aa3) Overhauled launch files; also bug fixes

* [8273c7f](https://github.com/sireum/hamr-codegen/commit/8273c7f) Corrected multidimensional array handling, edited enum converter

* [6e10923](https://github.com/sireum/hamr-codegen/commit/6e10923) Added enum-to-string converter

* [a506d4c](https://github.com/sireum/hamr-codegen/commit/a506d4c) Removed 'empty' message from event port handlers

* [bf093fb](https://github.com/sireum/hamr-codegen/commit/bf093fb) Fixed incorrect method name

* [ec1aab7](https://github.com/sireum/hamr-codegen/commit/ec1aab7) Removed top-level system name from generated code

* [0693885](https://github.com/sireum/hamr-codegen/commit/0693885) Added datatype handling

* [174b4df](https://github.com/sireum/hamr-codegen/commit/174b4df) update submdoule

* [26983cb](https://github.com/sireum/hamr-codegen/commit/26983cb) update submodule

* [e90f8e9](https://github.com/sireum/hamr-codegen/commit/e90f8e9) update submodule

* [444acde](https://github.com/sireum/hamr-codegen/commit/444acde) update submodule

* [507e570](https://github.com/sireum/hamr-codegen/commit/507e570) update submodule
</details>
<br>
<!-- end 4.20250321.dc36763 -->

<!-- begin 4.20250211.0cf652c -->
# [4.20250211.0cf652c](https://github.com/sireum/kekinian/releases/tag/4.20250211.0cf652c) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20250211.0cf652c https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [ce35f8d](https://github.com/sireum/hamr-codegen/commit/ce35f8d) update submodule

* [be3729f](https://github.com/sireum/hamr-codegen/commit/be3729f) microkit: handle strings in c/rust

* [4a7198f](https://github.com/sireum/hamr-codegen/commit/4a7198f) update submodule

* [f78ecac](https://github.com/sireum/hamr-codegen/commit/f78ecac) update submodule

* [44d733f](https://github.com/sireum/hamr-codegen/commit/44d733f) add microkit tests to workflows

* [9b5532c](https://github.com/sireum/hamr-codegen/commit/9b5532c) update submodule

* [3904970](https://github.com/sireum/hamr-codegen/commit/3904970) update submodule

* [edce9ac](https://github.com/sireum/hamr-codegen/commit/edce9ac) add microkit rust support, update versions

* [0245c03](https://github.com/sireum/hamr-codegen/commit/0245c03) correct ros location

* [36ad9f4](https://github.com/sireum/hamr-codegen/commit/36ad9f4) install ros2 on linux

* [6c1d1b6](https://github.com/sireum/hamr-codegen/commit/6c1d1b6) update submodule
</details>
<br>
<!-- end 4.20250211.0cf652c -->

<!-- begin 4.20250124.83153a7 -->
# [4.20250124.83153a7](https://github.com/sireum/kekinian/releases/tag/4.20250124.83153a7) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20250124.83153a7 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [3a43023](https://github.com/sireum/hamr-codegen/commit/3a43023) Fixing syntax

* [404b230](https://github.com/sireum/hamr-codegen/commit/404b230) Created Runner and User files

* [f42c421](https://github.com/sireum/hamr-codegen/commit/f42c421) Created GeneratorPy
</details>
<br>
<!-- end 4.20250124.83153a7 -->

<!-- begin 4.20250115.20107b2 -->
# [4.20250115.20107b2](https://github.com/sireum/kekinian/releases/tag/4.20250115.20107b2) 

<details><summary>How to install</summary>

Follow the [latest release version](https://sireum.org/getting-started/#latest-release-bin) instructions,
with ``SIREUM_V`` set to this release's tag:

```
export SIREUM_V=4.20250115.20107b2
```

</details>

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20250115.20107b2 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [70dccd5](https://github.com/sireum/hamr-codegen/commit/70dccd5) increase default compute exeution time

* [4cd27b7](https://github.com/sireum/hamr-codegen/commit/4cd27b7) Updated copyright years.

* [1563cde](https://github.com/sireum/hamr-codegen/commit/1563cde) tipe fixes

* [1d5f100](https://github.com/sireum/hamr-codegen/commit/1d5f100) microkit: handle unconnected ports

* [dd4efd0](https://github.com/sireum/hamr-codegen/commit/dd4efd0) update submodule

* [77d7e27](https://github.com/sireum/hamr-codegen/commit/77d7e27) update build props

* [a3d4fad](https://github.com/sireum/hamr-codegen/commit/a3d4fad) update submodule

* [2398299](https://github.com/sireum/hamr-codegen/commit/2398299) update codegen cli args

* [5f5a280](https://github.com/sireum/hamr-codegen/commit/5f5a280) use same cli group for camkes and microkit

* [573c63c](https://github.com/sireum/hamr-codegen/commit/573c63c) refactor process binding resolution

* [e2c01bf](https://github.com/sireum/hamr-codegen/commit/e2c01bf) vm tweak

* [868e405](https://github.com/sireum/hamr-codegen/commit/868e405) disallow unbound int and float port payloads

* [4d05930](https://github.com/sireum/hamr-codegen/commit/4d05930) disallow unbound int and float port payloads

* [899f874](https://github.com/sireum/hamr-codegen/commit/899f874) add initial microkit vm support
</details>
<br>
<!-- end 4.20250115.20107b2 -->

<!-- begin 4.20241202.c94661b -->
# [4.20241202.c94661b](https://github.com/sireum/kekinian/releases/tag/4.20241202.c94661b) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20241202.c94661b https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [550bc8e](https://github.com/sireum/hamr-codegen/commit/550bc8e) use environment's sireum.jar if build.cmd is called via 'sireum slang run'

* [e402270](https://github.com/sireum/hamr-codegen/commit/e402270) fix microkit handling of array and struct payloads

* [592762f](https://github.com/sireum/hamr-codegen/commit/592762f) emit report in build dir

* [0c9cca1](https://github.com/sireum/hamr-codegen/commit/0c9cca1) template tweak

* [6017b78](https://github.com/sireum/hamr-codegen/commit/6017b78) add stack size support
</details>
<br>
<!-- end 4.20241202.c94661b -->

<!-- begin 4.20241122.a3b711d -->
# [4.20241122.a3b711d](https://github.com/sireum/kekinian/releases/tag/4.20241122.a3b711d) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20241122.a3b711d https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [657c08e](https://github.com/sireum/hamr-codegen/commit/657c08e) microkit aadl type and port queue support

* [37806f4](https://github.com/sireum/hamr-codegen/commit/37806f4) use pos of symbol rather than the resolved type's pos

* [3d5899d](https://github.com/sireum/hamr-codegen/commit/3d5899d) improve error message

* [1b440b5](https://github.com/sireum/hamr-codegen/commit/1b440b5) remove debug

* [ff2be50](https://github.com/sireum/hamr-codegen/commit/ff2be50) update phantom versions

* [1050c39](https://github.com/sireum/hamr-codegen/commit/1050c39) debug cache

* [b7dd0ca](https://github.com/sireum/hamr-codegen/commit/b7dd0ca) debug cache

* [68eb338](https://github.com/sireum/hamr-codegen/commit/68eb338) update message

* [725b0d2](https://github.com/sireum/hamr-codegen/commit/725b0d2) update submdoule

* [9a31f70](https://github.com/sireum/hamr-codegen/commit/9a31f70) update submodule

* [bf5e855](https://github.com/sireum/hamr-codegen/commit/bf5e855) update build props

* [72b3592](https://github.com/sireum/hamr-codegen/commit/72b3592) cleanup

* [f40a99f](https://github.com/sireum/hamr-codegen/commit/f40a99f) don't write out resources when errors found

* [673dbb8](https://github.com/sireum/hamr-codegen/commit/673dbb8) convert halts to error reports
</details>
<br>
<!-- end 4.20241122.a3b711d -->

<!-- begin 4.20241104.1c0dea6 -->
# [4.20241104.1c0dea6](https://github.com/sireum/kekinian/releases/tag/4.20241104.1c0dea6) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20241104.1c0dea6 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [76b379b](https://github.com/sireum/hamr-codegen/commit/76b379b) update submodule

* [06f8e78](https://github.com/sireum/hamr-codegen/commit/06f8e78) update build prop

* [4e4dd06](https://github.com/sireum/hamr-codegen/commit/4e4dd06) update submodule

* [11cf193](https://github.com/sireum/hamr-codegen/commit/11cf193) update build props

* [c63a932](https://github.com/sireum/hamr-codegen/commit/c63a932) update build props

* [c4e0a00](https://github.com/sireum/hamr-codegen/commit/c4e0a00) update submodule

* [3f1edad](https://github.com/sireum/hamr-codegen/commit/3f1edad) change default jvm package name to 'base'

* [f34ff45](https://github.com/sireum/hamr-codegen/commit/f34ff45) correct package names

* [7db2280](https://github.com/sireum/hamr-codegen/commit/7db2280) move prop files back

* [62de0d4](https://github.com/sireum/hamr-codegen/commit/62de0d4) update submodule

* [bf25e29](https://github.com/sireum/hamr-codegen/commit/bf25e29) correct location of prop files

* [7001396](https://github.com/sireum/hamr-codegen/commit/7001396) update versions
</details>
<br>
<!-- end 4.20241104.1c0dea6 -->

<!-- begin 4.20241028.60464f2 -->
# [4.20241028.60464f2](https://github.com/sireum/kekinian/releases/tag/4.20241028.60464f2) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20241028.60464f2 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [9af22c5](https://github.com/sireum/hamr-codegen/commit/9af22c5) add output-dir option, update submodule

* [455f6ff](https://github.com/sireum/hamr-codegen/commit/455f6ff) tipe fix

* [f5991d0](https://github.com/sireum/hamr-codegen/commit/f5991d0) checkpoint for cli utils
</details>
<br>
<!-- end 4.20241028.60464f2 -->

<!-- begin 4.20241024.6da7a54 -->
# [4.20241024.6da7a54](https://github.com/sireum/kekinian/releases/tag/4.20241024.6da7a54) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20241024.6da7a54 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [001b924](https://github.com/sireum/hamr-codegen/commit/001b924) update submodule

* [65fd36f](https://github.com/sireum/hamr-codegen/commit/65fd36f) ensure sel4 app name is unique

* [c90de33](https://github.com/sireum/hamr-codegen/commit/c90de33) remove camkes z3 version mod

* [9d13729](https://github.com/sireum/hamr-codegen/commit/9d13729) Updated CI.

* [61c5030](https://github.com/sireum/hamr-codegen/commit/61c5030) update submodule

* [83e4230](https://github.com/sireum/hamr-codegen/commit/83e4230) include the bridge and component directories when building the camkes slang type libraries as datatypes may refer to gumbo functions

* [1e95192](https://github.com/sireum/hamr-codegen/commit/1e95192) update submodule

* [9eaebfe](https://github.com/sireum/hamr-codegen/commit/9eaebfe) cleanup

* [28f45f0](https://github.com/sireum/hamr-codegen/commit/28f45f0) only observe the dispatched event port for sporadic components
</details>
<br>
<!-- end 4.20241024.6da7a54 -->

<!-- begin 4.20241017.f6e1eff -->
# [4.20241017.f6e1eff](https://github.com/sireum/kekinian/releases/tag/4.20241017.f6e1eff) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20241017.f6e1eff https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [2a1ed62](https://github.com/sireum/hamr-codegen/commit/2a1ed62) tipe fix

* [4b09663](https://github.com/sireum/hamr-codegen/commit/4b09663) update submodule

* [25fc740](https://github.com/sireum/hamr-codegen/commit/25fc740) don't set default path
</details>
<br>
<!-- end 4.20241017.f6e1eff -->

<!-- begin 4.20241016.60c1a61 -->
# [4.20241016.60c1a61](https://github.com/sireum/kekinian/releases/tag/4.20241016.60c1a61) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20241016.60c1a61 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [433b552](https://github.com/sireum/hamr-codegen/commit/433b552) add ros2 changes from test submodule

* [c2bfdb7](https://github.com/sireum/hamr-codegen/commit/c2bfdb7) Added datatype handling (#2)
</details>
<br>
<!-- end 4.20241016.60c1a61 -->

<!-- begin 4.20241015.9f71e14 -->
# [4.20241015.9f71e14](https://github.com/sireum/kekinian/releases/tag/4.20241015.9f71e14) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20241015.9f71e14 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [b4d2a1e](https://github.com/sireum/hamr-codegen/commit/b4d2a1e) update readme
</details>
<br>
<!-- end 4.20241015.9f71e14 -->

<!-- begin 4.20241011.21df31a -->
# [4.20241011.21df31a](https://github.com/sireum/kekinian/releases/tag/4.20241011.21df31a) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20241011.21df31a https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [1dd8e21](https://github.com/sireum/hamr-codegen/commit/1dd8e21) remove unneeded imports

* [560c9e2](https://github.com/sireum/hamr-codegen/commit/560c9e2) resolve gumbo methods via fully qualified name

* [c622240](https://github.com/sireum/hamr-codegen/commit/c622240) handle case where model has lib annexes but first processed component does not have initialize contracts

* [1c8d618](https://github.com/sireum/hamr-codegen/commit/1c8d618) correct isInObject params, return updated type/name maps in the slang type hierarchy

* [41b5eaf](https://github.com/sireum/hamr-codegen/commit/41b5eaf) update scripts
</details>
<br>
<!-- end 4.20241011.21df31a -->

<!-- begin 4.20241003.c5bebe8 -->
# [4.20241003.c5bebe8](https://github.com/sireum/kekinian/releases/tag/4.20241003.c5bebe8) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20241003.c5bebe8 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [51a1868](https://github.com/sireum/hamr-codegen/commit/51a1868) moved arsit and common resources to codegen

* [f415f43](https://github.com/sireum/hamr-codegen/commit/f415f43) moved act resources to codegen

* [9a295e4](https://github.com/sireum/hamr-codegen/commit/9a295e4) update stable camkes workflow to use current latest camkes image

* [587ce3d](https://github.com/sireum/hamr-codegen/commit/587ce3d) Streamlined access to Slang runtime library type hierarchy.

* [2e1b383](https://github.com/sireum/hamr-codegen/commit/2e1b383) reject runtime monitoring when model doesn't contain threads

* [d3158fd](https://github.com/sireum/hamr-codegen/commit/d3158fd) update submodules

* [4bf4ab2](https://github.com/sireum/hamr-codegen/commit/4bf4ab2) update build props

* [3845d22](https://github.com/sireum/hamr-codegen/commit/3845d22) update coursier call

* [0fa4c35](https://github.com/sireum/hamr-codegen/commit/0fa4c35) add ability to set proyek ive options from osate

* [baaf4db](https://github.com/sireum/hamr-codegen/commit/baaf4db) dot updates

* [b65d5ea](https://github.com/sireum/hamr-codegen/commit/b65d5ea) update submodules

* [64fd117](https://github.com/sireum/hamr-codegen/commit/64fd117) create data struct for xml system description, emit dot arch diagram

* [3df089e](https://github.com/sireum/hamr-codegen/commit/3df089e) Adapted to Slang changes.
</details>
<br>
<!-- end 4.20241003.c5bebe8 -->

<!-- begin 4.20240927.ff60856 -->
# [4.20240927.ff60856](https://github.com/sireum/kekinian/releases/tag/4.20240927.ff60856) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20240927.ff60856 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [d03697b](https://github.com/sireum/hamr-codegen/commit/d03697b) update submodules

* [b2205bb](https://github.com/sireum/hamr-codegen/commit/b2205bb) add datatype support

* [0493680](https://github.com/sireum/hamr-codegen/commit/0493680) add mk type support, revert changes to class name

* [6e84b0a](https://github.com/sireum/hamr-codegen/commit/6e84b0a) Updated init sireum.jar location.

* [f365f31](https://github.com/sireum/hamr-codegen/commit/f365f31) use compute execution time to gen schedule

* [06d070a](https://github.com/sireum/hamr-codegen/commit/06d070a) remove TestOs
</details>
<br>
<!-- end 4.20240927.ff60856 -->

<!-- begin 4.20240924.9739da6 -->
# [4.20240924.9739da6](https://github.com/sireum/kekinian/releases/tag/4.20240924.9739da6) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20240924.9739da6 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [3b70988](https://github.com/sireum/hamr-codegen/commit/3b70988) Refactored Os.Proc API.

* [0963d54](https://github.com/sireum/hamr-codegen/commit/0963d54) update submodules

* [93e34e1](https://github.com/sireum/hamr-codegen/commit/93e34e1) update build props

* [86361ec](https://github.com/sireum/hamr-codegen/commit/86361ec) adapt to option changes, microkit support

* [7f70132](https://github.com/sireum/hamr-codegen/commit/7f70132) update submodules

* [3e52664](https://github.com/sireum/hamr-codegen/commit/3e52664) move hamr cli artifacts to common
</details>
<br>
<!-- end 4.20240924.9739da6 -->

<!-- begin 4.20240916.58541b9 -->
# [4.20240916.58541b9](https://github.com/sireum/kekinian/releases/tag/4.20240916.58541b9) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20240916.58541b9 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [01072ed](https://github.com/sireum/hamr-codegen/commit/01072ed) update submodules

* [624a4a2](https://github.com/sireum/hamr-codegen/commit/624a4a2) update build props

* [83e8f59](https://github.com/sireum/hamr-codegen/commit/83e8f59) add new changes from clint branch

* [5a5e5d3](https://github.com/sireum/hamr-codegen/commit/5a5e5d3) add ros2 updates from clint branch, tipe fixes
</details>
<br>
<!-- end 4.20240916.58541b9 -->

<!-- begin 4.20240913.333bacf -->
# [4.20240913.333bacf](https://github.com/sireum/kekinian/releases/tag/4.20240913.333bacf) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20240913.333bacf https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [0e73b3b](https://github.com/sireum/hamr-codegen/commit/0e73b3b) Regen expected.

* [3aaaec0](https://github.com/sireum/hamr-codegen/commit/3aaaec0) Addressed whitespace issues in SIREUM_HOME path.

* [93f3db0](https://github.com/sireum/hamr-codegen/commit/93f3db0) update submodules

* [ca26cf4](https://github.com/sireum/hamr-codegen/commit/ca26cf4) Addressed whitespace issues in SIREUM_HOME path.

* [3ad602e](https://github.com/sireum/hamr-codegen/commit/3ad602e) Updated submodules.

* [91eec81](https://github.com/sireum/hamr-codegen/commit/91eec81) Addressed whitespace issue in SIREUM_HOME path.

* [ddec69b](https://github.com/sireum/hamr-codegen/commit/ddec69b) remove sysml dep

* [84c8935](https://github.com/sireum/hamr-codegen/commit/84c8935) update submodules

* [aec99c6](https://github.com/sireum/hamr-codegen/commit/aec99c6) change hamr option names

* [f0fa5c7](https://github.com/sireum/hamr-codegen/commit/f0fa5c7) update submodules

* [44fbec5](https://github.com/sireum/hamr-codegen/commit/44fbec5) update build props

* [f4cdc51](https://github.com/sireum/hamr-codegen/commit/f4cdc51) update submodules

* [8ff0636](https://github.com/sireum/hamr-codegen/commit/8ff0636) update submodules

* [1228e74](https://github.com/sireum/hamr-codegen/commit/1228e74) add system position info

* [f42ada4](https://github.com/sireum/hamr-codegen/commit/f42ada4) update submodules

* [e72c4bf](https://github.com/sireum/hamr-codegen/commit/e72c4bf) ensure valid package name

* [881f171](https://github.com/sireum/hamr-codegen/commit/881f171) factor out common codegen options

* [0b93689](https://github.com/sireum/hamr-codegen/commit/0b93689) report error

* [0a35f87](https://github.com/sireum/hamr-codegen/commit/0a35f87) also return connection ref id path

* [81c7e4b](https://github.com/sireum/hamr-codegen/commit/81c7e4b) helper functions

* [ba7b175](https://github.com/sireum/hamr-codegen/commit/ba7b175) fix enum names

* [8d16790](https://github.com/sireum/hamr-codegen/commit/8d16790) treat aadl threads as singletons when type checking

* [03cc902](https://github.com/sireum/hamr-codegen/commit/03cc902) map resolved integration constraint exp to itself

* [3d25554](https://github.com/sireum/hamr-codegen/commit/3d25554) add slang type hierarchy to gcl sym results

* [07ef203](https://github.com/sireum/hamr-codegen/commit/07ef203) update submodules

* [b96a99b](https://github.com/sireum/hamr-codegen/commit/b96a99b) add sysml type check support

* [a699bc2](https://github.com/sireum/hamr-codegen/commit/a699bc2) Added --parseable-messages cli option.

* [f008745](https://github.com/sireum/hamr-codegen/commit/f008745) update submodules

* [917714b](https://github.com/sireum/hamr-codegen/commit/917714b) add sysmlv2 options

* [7c62d28](https://github.com/sireum/hamr-codegen/commit/7c62d28) update submodules

* [fadc745](https://github.com/sireum/hamr-codegen/commit/fadc745) version updates

* [013a9b3](https://github.com/sireum/hamr-codegen/commit/013a9b3) adapt to gumbo changes

* [58e7b40](https://github.com/sireum/hamr-codegen/commit/58e7b40) update submodules

* [421fbc8](https://github.com/sireum/hamr-codegen/commit/421fbc8) schedule ci tests for 2am sundays
</details>
<br>
<!-- end 4.20240913.333bacf -->

<!-- begin 4.20240717.e27fd06 -->
# [4.20240717.e27fd06](https://github.com/sireum/kekinian/releases/tag/4.20240717.e27fd06) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20240717.e27fd06 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [5430568](https://github.com/sireum/hamr-codegen/commit/5430568) add ros2 tests

* [41e147c](https://github.com/sireum/hamr-codegen/commit/41e147c) update submodule

* [c656145](https://github.com/sireum/hamr-codegen/commit/c656145) add ros2

* [4d40eb3](https://github.com/sireum/hamr-codegen/commit/4d40eb3) update submodules

* [27bc757](https://github.com/sireum/hamr-codegen/commit/27bc757) update build props
</details>
<br>
<!-- end 4.20240717.e27fd06 -->

<!-- begin 4.20240508.f1c262c -->
# [4.20240508.f1c262c](https://github.com/sireum/kekinian/releases/tag/4.20240508.f1c262c) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20240508.f1c262c https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [51022f9](https://github.com/sireum/hamr-codegen/commit/51022f9) update submodules

* [dc84ae9](https://github.com/sireum/hamr-codegen/commit/dc84ae9) re-enable vm tests

* [c6e3e85](https://github.com/sireum/hamr-codegen/commit/c6e3e85) update submodules

* [d90d922](https://github.com/sireum/hamr-codegen/commit/d90d922) update submodules

* [fcdaa24](https://github.com/sireum/hamr-codegen/commit/fcdaa24) update submodules

* [59a6ef6](https://github.com/sireum/hamr-codegen/commit/59a6ef6) add gumbox support for handler clauses -- still need to do the testing infrastructure

* [016699e](https://github.com/sireum/hamr-codegen/commit/016699e) update submodules

* [49f06aa](https://github.com/sireum/hamr-codegen/commit/49f06aa) update phantom versions

* [6090a19](https://github.com/sireum/hamr-codegen/commit/6090a19) update submodules

* [d48fbf7](https://github.com/sireum/hamr-codegen/commit/d48fbf7) update build props

* [699befe](https://github.com/sireum/hamr-codegen/commit/699befe) update submodules

* [5537268](https://github.com/sireum/hamr-codegen/commit/5537268) update build props
</details>
<br>
<!-- end 4.20240508.f1c262c -->

<!-- begin 4.20240409.bb9a698 -->
# [4.20240409.bb9a698](https://github.com/sireum/kekinian/releases/tag/4.20240409.bb9a698) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20240409.bb9a698 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [63c2e7c](https://github.com/sireum/hamr-codegen/commit/63c2e7c) Removed mill configs.

* [1c67e59](https://github.com/sireum/hamr-codegen/commit/1c67e59) update submodules

* [97b3b9c](https://github.com/sireum/hamr-codegen/commit/97b3b9c) @ induct support.

* [5e2e7bc](https://github.com/sireum/hamr-codegen/commit/5e2e7bc) @ induct support.

* [eb589f0](https://github.com/sireum/hamr-codegen/commit/eb589f0) update submodules

* [c650499](https://github.com/sireum/hamr-codegen/commit/c650499) update submodules

* [a5265eb](https://github.com/sireum/hamr-codegen/commit/a5265eb) update build props

* [d2c7624](https://github.com/sireum/hamr-codegen/commit/d2c7624) disable assertion in order to build bootstrap

* [3a18dc2](https://github.com/sireum/hamr-codegen/commit/3a18dc2) update submodules

* [57de8ef](https://github.com/sireum/hamr-codegen/commit/57de8ef) update build props

* [9950033](https://github.com/sireum/hamr-codegen/commit/9950033) update submodules

* [4cd019a](https://github.com/sireum/hamr-codegen/commit/4cd019a) update build props

* [aee9858](https://github.com/sireum/hamr-codegen/commit/aee9858) update submdoules

* [5788f07](https://github.com/sireum/hamr-codegen/commit/5788f07) update build props

* [70edf38](https://github.com/sireum/hamr-codegen/commit/70edf38) update build props

* [85178cc](https://github.com/sireum/hamr-codegen/commit/85178cc) update workflows

* [391ab01](https://github.com/sireum/hamr-codegen/commit/391ab01) update submodules

* [e434216](https://github.com/sireum/hamr-codegen/commit/e434216) switch to fullPosOpt
</details>
<br>
<!-- end 4.20240409.bb9a698 -->

<!-- begin 4.20240229.03709b7 -->
# [4.20240229.03709b7](https://github.com/sireum/kekinian/releases/tag/4.20240229.03709b7) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20240229.03709b7 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [e9116d3](https://github.com/sireum/hamr-codegen/commit/e9116d3) Qualified scala.List.

* [c81b8aa](https://github.com/sireum/hamr-codegen/commit/c81b8aa) update submodules

* [65b9a35](https://github.com/sireum/hamr-codegen/commit/65b9a35) update phantom versions

* [9d5eba5](https://github.com/sireum/hamr-codegen/commit/9d5eba5) Adapted to Slang changes.

* [928a710](https://github.com/sireum/hamr-codegen/commit/928a710) update submodules

* [e79df7d](https://github.com/sireum/hamr-codegen/commit/e79df7d) update phantom props

* [abcaa69](https://github.com/sireum/hamr-codegen/commit/abcaa69) Rewriting system.

* [2b85e1e](https://github.com/sireum/hamr-codegen/commit/2b85e1e) update submodules

* [c7de604](https://github.com/sireum/hamr-codegen/commit/c7de604) t

* [e6a884d](https://github.com/sireum/hamr-codegen/commit/e6a884d) update submdoules

* [e25f4f7](https://github.com/sireum/hamr-codegen/commit/e25f4f7) add verbose gh action option

* [c812b1d](https://github.com/sireum/hamr-codegen/commit/c812b1d) update submodules

* [141e7b3](https://github.com/sireum/hamr-codegen/commit/141e7b3) Update CI-camkes.yml

* [f968906](https://github.com/sireum/hamr-codegen/commit/f968906) debug logging

* [69c6b48](https://github.com/sireum/hamr-codegen/commit/69c6b48) disable camkes vm tests
</details>
<br>
<!-- end 4.20240229.03709b7 -->

<!-- begin 4.20240219.acd4b33 -->
# [4.20240219.acd4b33](https://github.com/sireum/kekinian/releases/tag/4.20240219.acd4b33) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20240219.acd4b33 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [4b9ae82](https://github.com/sireum/hamr-codegen/commit/4b9ae82) Fixed cli opt.

* [d01f4c4](https://github.com/sireum/hamr-codegen/commit/d01f4c4) Added rewriting set definition and definitional/abstract strictpure method support.
</details>
<br>
<!-- end 4.20240219.acd4b33 -->

<!-- begin 4.20240126.221b644 -->
# [4.20240126.221b644](https://github.com/sireum/kekinian/releases/tag/4.20240126.221b644) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20240126.221b644 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [549b14d](https://github.com/sireum/hamr-codegen/commit/549b14d) update submodules

* [bc87b6a](https://github.com/sireum/hamr-codegen/commit/bc87b6a) update build props

* [74b7763](https://github.com/sireum/hamr-codegen/commit/74b7763) update submodules

* [5fbd7e5](https://github.com/sireum/hamr-codegen/commit/5fbd7e5) update build props

* [fafb85c](https://github.com/sireum/hamr-codegen/commit/fafb85c) update submodules

* [7becff1](https://github.com/sireum/hamr-codegen/commit/7becff1) update build props

* [9be6b3a](https://github.com/sireum/hamr-codegen/commit/9be6b3a) Updated copyright years.

* [bb79f5f](https://github.com/sireum/hamr-codegen/commit/bb79f5f) update submodules

* [0c4b669](https://github.com/sireum/hamr-codegen/commit/0c4b669) use posOpt to uniquely id expressions
</details>
<br>
<!-- end 4.20240126.221b644 -->

<!-- begin 4.20231212.3ca2940 -->
# [4.20231212.3ca2940](https://github.com/sireum/kekinian/releases/tag/4.20231212.3ca2940) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20231212.3ca2940 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [fe3cd83](https://github.com/sireum/hamr-codegen/commit/fe3cd83) update submodules

* [dcb10bd](https://github.com/sireum/hamr-codegen/commit/dcb10bd) update submodules

* [af448fa](https://github.com/sireum/hamr-codegen/commit/af448fa) update build props

* [cc9d693](https://github.com/sireum/hamr-codegen/commit/cc9d693) add version checks for fmide cli

* [3f11ca0](https://github.com/sireum/hamr-codegen/commit/3f11ca0) update submodules

* [6255679](https://github.com/sireum/hamr-codegen/commit/6255679) update submodules

* [4149d06](https://github.com/sireum/hamr-codegen/commit/4149d06) update build props

* [77cb57f](https://github.com/sireum/hamr-codegen/commit/77cb57f) path fix

* [85048ac](https://github.com/sireum/hamr-codegen/commit/85048ac) update submodules

* [46a8cf3](https://github.com/sireum/hamr-codegen/commit/46a8cf3) update submodules

* [58bfa40](https://github.com/sireum/hamr-codegen/commit/58bfa40) update build props

* [3e9e1bb](https://github.com/sireum/hamr-codegen/commit/3e9e1bb) update submodules

* [b116389](https://github.com/sireum/hamr-codegen/commit/b116389) update build props

* [a1a4cda](https://github.com/sireum/hamr-codegen/commit/a1a4cda) update submodules

* [05169ba](https://github.com/sireum/hamr-codegen/commit/05169ba) update submmodule

* [fbeb4a3](https://github.com/sireum/hamr-codegen/commit/fbeb4a3) disallow transpiling + runtime monitoring for now

* [73a90e8](https://github.com/sireum/hamr-codegen/commit/73a90e8) update submodules

* [75f3817](https://github.com/sireum/hamr-codegen/commit/75f3817) update build props

* [8d1b99f](https://github.com/sireum/hamr-codegen/commit/8d1b99f) update build props

* [9eb0037](https://github.com/sireum/hamr-codegen/commit/9eb0037) add codegen runtime monitoring option

* [7b5c779](https://github.com/sireum/hamr-codegen/commit/7b5c779) add runtime monitoring option

* [8210d84](https://github.com/sireum/hamr-codegen/commit/8210d84) update build props

* [0d0eab9](https://github.com/sireum/hamr-codegen/commit/0d0eab9) update .gitignore
</details>
<br>
<!-- end 4.20231212.3ca2940 -->

<!-- begin 4.20231025.3258446 -->
# [4.20231025.3258446](https://github.com/sireum/kekinian/releases/tag/4.20231025.3258446) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20231025.3258446 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [d526b3c](https://github.com/sireum/hamr-codegen/commit/d526b3c) Updated project-standalone.cmd.

* [7befd64](https://github.com/sireum/hamr-codegen/commit/7befd64) Updated build.cmd.

* [d079872](https://github.com/sireum/hamr-codegen/commit/d079872) Updated build.cmd.

* [a6a2530](https://github.com/sireum/hamr-codegen/commit/a6a2530) Updated project-standalone.cmd.

* [16f0b13](https://github.com/sireum/hamr-codegen/commit/16f0b13) Added hamr-sysml-parser as a dependency of hamr-common.

* [71ede46](https://github.com/sireum/hamr-codegen/commit/71ede46) update art

* [543092b](https://github.com/sireum/hamr-codegen/commit/543092b) update build props

* [2eb14c5](https://github.com/sireum/hamr-codegen/commit/2eb14c5) update submodules

* [70d34c7](https://github.com/sireum/hamr-codegen/commit/70d34c7) update submodules

* [a52043d](https://github.com/sireum/hamr-codegen/commit/a52043d) update submodules
</details>
<br>
<!-- end 4.20231025.3258446 -->

<!-- begin 4.20231019.967e9e3 -->
# [4.20231019.967e9e3](https://github.com/sireum/kekinian/releases/tag/4.20231019.967e9e3) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20231019.967e9e3 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [d796953](https://github.com/sireum/hamr-codegen/commit/d796953) update submodule
</details>
<br>
<!-- end 4.20231019.967e9e3 -->

<!-- begin 4.20231012.254e926 -->
# [4.20231012.254e926](https://github.com/sireum/kekinian/releases/tag/4.20231012.254e926) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20231012.254e926 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [bfd8cfd](https://github.com/sireum/hamr-codegen/commit/bfd8cfd) update submodules

* [5c7a54b](https://github.com/sireum/hamr-codegen/commit/5c7a54b) update build props

* [ac7f2f9](https://github.com/sireum/hamr-codegen/commit/ac7f2f9) Added inline and tailrec annotation support.

* [d86bd8d](https://github.com/sireum/hamr-codegen/commit/d86bd8d) update submodules

* [40a61df](https://github.com/sireum/hamr-codegen/commit/40a61df) update submodules

* [84cc286](https://github.com/sireum/hamr-codegen/commit/84cc286) update build props

* [3e14b97](https://github.com/sireum/hamr-codegen/commit/3e14b97) add isDatatype field

* [b59778f](https://github.com/sireum/hamr-codegen/commit/b59778f) update submodules

* [e3b615d](https://github.com/sireum/hamr-codegen/commit/e3b615d) rename to project-standalone.cmd, remove external sirfur tests

* [a2db3e2](https://github.com/sireum/hamr-codegen/commit/a2db3e2) use idpath as key

* [d021704](https://github.com/sireum/hamr-codegen/commit/d021704) update submodule

* [5b679a9](https://github.com/sireum/hamr-codegen/commit/5b679a9) update submodule

* [d1b1687](https://github.com/sireum/hamr-codegen/commit/d1b1687) update submodules

* [35d4f78](https://github.com/sireum/hamr-codegen/commit/35d4f78) update arsit

* [76439cd](https://github.com/sireum/hamr-codegen/commit/76439cd) update arsit plugin

* [348bbe6](https://github.com/sireum/hamr-codegen/commit/348bbe6) update submodules

* [c457ea8](https://github.com/sireum/hamr-codegen/commit/c457ea8) add install sbt mill cli option
</details>
<br>
<!-- end 4.20231012.254e926 -->

<!-- begin 4.20230922.4ff94f3 -->
# [4.20230922.4ff94f3](https://github.com/sireum/kekinian/releases/tag/4.20230922.4ff94f3) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20230922.4ff94f3 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [da33a59](https://github.com/sireum/hamr-codegen/commit/da33a59) udpate submodules

* [8257c73](https://github.com/sireum/hamr-codegen/commit/8257c73) update build props
</details>
<br>
<!-- end 4.20230922.4ff94f3 -->

<!-- begin 4.20230921.331f54a -->
# [4.20230921.331f54a](https://github.com/sireum/kekinian/releases/tag/4.20230921.331f54a) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20230921.331f54a https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [9a77e24](https://github.com/sireum/hamr-codegen/commit/9a77e24) Adapted to Slang changes.

* [cb96cf5](https://github.com/sireum/hamr-codegen/commit/cb96cf5) update submodules

* [eed4743](https://github.com/sireum/hamr-codegen/commit/eed4743) update arsit

* [6348295](https://github.com/sireum/hamr-codegen/commit/6348295) Adapted to Slang changes.

* [c9331a7](https://github.com/sireum/hamr-codegen/commit/c9331a7) update arsit

* [03056a1](https://github.com/sireum/hamr-codegen/commit/03056a1) Added Old(...) spec-only expression.

* [69bf679](https://github.com/sireum/hamr-codegen/commit/69bf679) update submodules

* [1e09e28](https://github.com/sireum/hamr-codegen/commit/1e09e28) add create marker util

* [21effa7](https://github.com/sireum/hamr-codegen/commit/21effa7) update arsit

* [a8682fe](https://github.com/sireum/hamr-codegen/commit/a8682fe) st hack

* [a4a7101](https://github.com/sireum/hamr-codegen/commit/a4a7101) update submodules

* [b14bbd6](https://github.com/sireum/hamr-codegen/commit/b14bbd6) update props

* [0a24616](https://github.com/sireum/hamr-codegen/commit/0a24616) update art

* [44d7f04](https://github.com/sireum/hamr-codegen/commit/44d7f04) update submodules

* [4faa308](https://github.com/sireum/hamr-codegen/commit/4faa308) add comment template

* [c4e653f](https://github.com/sireum/hamr-codegen/commit/c4e653f) update submodules

* [6710e91](https://github.com/sireum/hamr-codegen/commit/6710e91) rewrite port name to 'api' in modify clauses
</details>
<br>
<!-- end 4.20230921.331f54a -->

<!-- begin 4.20230815.c628ec4 -->
# [4.20230815.c628ec4](https://github.com/sireum/kekinian/releases/tag/4.20230815.c628ec4) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20230815.c628ec4 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [22e9f20](https://github.com/sireum/hamr-codegen/commit/22e9f20) update submodules

* [1164c12](https://github.com/sireum/hamr-codegen/commit/1164c12) update submodules

* [c6b3ff9](https://github.com/sireum/hamr-codegen/commit/c6b3ff9) modify gumbo readmes

* [19894ba](https://github.com/sireum/hamr-codegen/commit/19894ba) remove memoize

* [ada84a7](https://github.com/sireum/hamr-codegen/commit/ada84a7) update submodules

* [7710b69](https://github.com/sireum/hamr-codegen/commit/7710b69) update submodules

* [ebe67b4](https://github.com/sireum/hamr-codegen/commit/ebe67b4) update submodule

* [3552f3e](https://github.com/sireum/hamr-codegen/commit/3552f3e) make incoming event port spec vars optional

* [20c862d](https://github.com/sireum/hamr-codegen/commit/20c862d) add hasEvent

* [7467416](https://github.com/sireum/hamr-codegen/commit/7467416) update submodules

* [b652aac](https://github.com/sireum/hamr-codegen/commit/b652aac) prevent gumbox on models with array types until it fully supports by slangcheck

* [623f887](https://github.com/sireum/hamr-codegen/commit/623f887) remove halt for unhandled types

* [21b337c](https://github.com/sireum/hamr-codegen/commit/21b337c) better reporting

* [eabc8b2](https://github.com/sireum/hamr-codegen/commit/eabc8b2) remove remaining references to old slangcheck

* [efb9a75](https://github.com/sireum/hamr-codegen/commit/efb9a75) update submodules

* [b683aa4](https://github.com/sireum/hamr-codegen/commit/b683aa4) enable sergen and slangcheck in workflows

* [1d273c0](https://github.com/sireum/hamr-codegen/commit/1d273c0) update submodules

* [b72124d](https://github.com/sireum/hamr-codegen/commit/b72124d) update submodules

* [be232b4](https://github.com/sireum/hamr-codegen/commit/be232b4) checkpoint

* [7743fcd](https://github.com/sireum/hamr-codegen/commit/7743fcd) update submodules

* [80eff36](https://github.com/sireum/hamr-codegen/commit/80eff36) slangcheck integration

* [7fe3c74](https://github.com/sireum/hamr-codegen/commit/7fe3c74) update submodule

* [84fd07a](https://github.com/sireum/hamr-codegen/commit/84fd07a) add configuration plugin

* [ca9a298](https://github.com/sireum/hamr-codegen/commit/ca9a298) update arsit

* [cb71aa8](https://github.com/sireum/hamr-codegen/commit/cb71aa8) allow for extra port,component,connection ids

* [ff15a78](https://github.com/sireum/hamr-codegen/commit/ff15a78) update submodule

* [d3a798d](https://github.com/sireum/hamr-codegen/commit/d3a798d) update submodules

* [719e828](https://github.com/sireum/hamr-codegen/commit/719e828) update submodules

* [0d8392a](https://github.com/sireum/hamr-codegen/commit/0d8392a) update build props

* [efc2087](https://github.com/sireum/hamr-codegen/commit/efc2087) fix crlf issue when weaving contract code
</details>
<br>
<!-- end 4.20230815.c628ec4 -->

<!-- begin 4.20230523.a5432f0 -->
# [4.20230523.a5432f0](https://github.com/sireum/kekinian/releases/tag/4.20230523.a5432f0) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20230523.a5432f0 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [5ac03f8](https://github.com/sireum/hamr-codegen/commit/5ac03f8) update submodule

* [f11ebb8](https://github.com/sireum/hamr-codegen/commit/f11ebb8) slang check integration

* [3de4db7](https://github.com/sireum/hamr-codegen/commit/3de4db7) update submodule

* [ff351eb](https://github.com/sireum/hamr-codegen/commit/ff351eb) update submodules

* [b63b092](https://github.com/sireum/hamr-codegen/commit/b63b092) win workflow fix

* [f7d4165](https://github.com/sireum/hamr-codegen/commit/f7d4165) update workflows

* [aeebb39](https://github.com/sireum/hamr-codegen/commit/aeebb39) update submodules

* [e38fecf](https://github.com/sireum/hamr-codegen/commit/e38fecf) update build

* [5f3bf88](https://github.com/sireum/hamr-codegen/commit/5f3bf88) remove this

* [ffc3767](https://github.com/sireum/hamr-codegen/commit/ffc3767) use set

* [03e3e7d](https://github.com/sireum/hamr-codegen/commit/03e3e7d) update submodules

* [823791c](https://github.com/sireum/hamr-codegen/commit/823791c) disable slangcheck when not embeddeding art

* [32c0706](https://github.com/sireum/hamr-codegen/commit/32c0706) update submoule

* [e8bb338](https://github.com/sireum/hamr-codegen/commit/e8bb338) remove debug

* [822cda7](https://github.com/sireum/hamr-codegen/commit/822cda7) debug

* [536bd29](https://github.com/sireum/hamr-codegen/commit/536bd29) update submodule

* [4a75913](https://github.com/sireum/hamr-codegen/commit/4a75913) slang-check

* [809dcfe](https://github.com/sireum/hamr-codegen/commit/809dcfe) verbose

* [1facc3a](https://github.com/sireum/hamr-codegen/commit/1facc3a) ci

* [2af96ef](https://github.com/sireum/hamr-codegen/commit/2af96ef) echo

* [7a0e175](https://github.com/sireum/hamr-codegen/commit/7a0e175) fix check

* [7e2c1f7](https://github.com/sireum/hamr-codegen/commit/7e2c1f7) echo slangcheck

* [deb1ec7](https://github.com/sireum/hamr-codegen/commit/deb1ec7) update submodules

* [84b9ae4](https://github.com/sireum/hamr-codegen/commit/84b9ae4) update build props, dont' run slang check if model contains array types

* [83ce955](https://github.com/sireum/hamr-codegen/commit/83ce955) update submodules

* [26b5a27](https://github.com/sireum/hamr-codegen/commit/26b5a27) update submodules

* [811fd92](https://github.com/sireum/hamr-codegen/commit/811fd92) refine slang check call

* [9183ccf](https://github.com/sireum/hamr-codegen/commit/9183ccf) hack to call sergen

* [3f56c7a](https://github.com/sireum/hamr-codegen/commit/3f56c7a) update submodule

* [bc258fb](https://github.com/sireum/hamr-codegen/commit/bc258fb) add names

* [0099bd4](https://github.com/sireum/hamr-codegen/commit/0099bd4) update submodules

* [f882e22](https://github.com/sireum/hamr-codegen/commit/f882e22) update submodules

* [896e7c4](https://github.com/sireum/hamr-codegen/commit/896e7c4) update arsit

* [9c21483](https://github.com/sireum/hamr-codegen/commit/9c21483) update submodules

* [60023bf](https://github.com/sireum/hamr-codegen/commit/60023bf) remove slang check option

* [74c7f0c](https://github.com/sireum/hamr-codegen/commit/74c7f0c) add isDatatype field

* [1d4c408](https://github.com/sireum/hamr-codegen/commit/1d4c408) update arsit

* [b6edff4](https://github.com/sireum/hamr-codegen/commit/b6edff4) integrate slang check during build

* [63f8fe7](https://github.com/sireum/hamr-codegen/commit/63f8fe7) update arsit

* [fd2844f](https://github.com/sireum/hamr-codegen/commit/fd2844f) update arsit

* [1e0d082](https://github.com/sireum/hamr-codegen/commit/1e0d082) check if slang check jar exists

* [954c78a](https://github.com/sireum/hamr-codegen/commit/954c78a) update arsit

* [dcdc2c6](https://github.com/sireum/hamr-codegen/commit/dcdc2c6) disallow assume statements from referring to outgoing ports

* [43b31bb](https://github.com/sireum/hamr-codegen/commit/43b31bb) update arsit

* [8ffa1e5](https://github.com/sireum/hamr-codegen/commit/8ffa1e5) slangcheck integration

* [1fea84d](https://github.com/sireum/hamr-codegen/commit/1fea84d) update arsit

* [d65dc9c](https://github.com/sireum/hamr-codegen/commit/d65dc9c) update submodules

* [6af7045](https://github.com/sireum/hamr-codegen/commit/6af7045) add slang base type to aadl base type

* [e5dad5b](https://github.com/sireum/hamr-codegen/commit/e5dad5b) update arsit

* [e0ae07e](https://github.com/sireum/hamr-codegen/commit/e0ae07e) add seq name versions

* [da5dc70](https://github.com/sireum/hamr-codegen/commit/da5dc70) add sequence name methods
</details>
<br>
<!-- end 4.20230523.a5432f0 -->

<!-- begin 4.20230504.2861e45 -->
# [4.20230504.2861e45](https://github.com/sireum/kekinian/releases/tag/4.20230504.2861e45) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20230504.2861e45 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [dae5213](https://github.com/sireum/hamr-codegen/commit/dae5213) update submodules
</details>
<br>
<!-- end 4.20230504.2861e45 -->

<!-- begin 4.20230417.061c405 -->
# [4.20230417.061c405](https://github.com/sireum/kekinian/releases/tag/4.20230417.061c405) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20230417.061c405 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [8d77a54](https://github.com/sireum/hamr-codegen/commit/8d77a54) update submodules

* [513e39e](https://github.com/sireum/hamr-codegen/commit/513e39e) switch to mutable plugins

* [fdc27f3](https://github.com/sireum/hamr-codegen/commit/fdc27f3) Added a check on strictpure methods/blocks to ensure they do not invoke non-strictpure methods.

* [51a3c2e](https://github.com/sireum/hamr-codegen/commit/51a3c2e) Added spec-only strictly pure expression block.

* [643b7c2](https://github.com/sireum/hamr-codegen/commit/643b7c2) update submodules

* [d3a97d4](https://github.com/sireum/hamr-codegen/commit/d3a97d4) update arsit

* [a642a15](https://github.com/sireum/hamr-codegen/commit/a642a15) add helper method

* [046ac4c](https://github.com/sireum/hamr-codegen/commit/046ac4c) update submodules

* [45fe4db](https://github.com/sireum/hamr-codegen/commit/45fe4db) update build props

* [b556aef](https://github.com/sireum/hamr-codegen/commit/b556aef) update submodules

* [cd687c4](https://github.com/sireum/hamr-codegen/commit/cd687c4) update build props

* [9995f00](https://github.com/sireum/hamr-codegen/commit/9995f00) fetch only when updating

* [d870f6c](https://github.com/sireum/hamr-codegen/commit/d870f6c) remove halt
</details>
<br>
<!-- end 4.20230417.061c405 -->

<!-- begin 4.20230330.51aa33e -->
# [4.20230330.51aa33e](https://github.com/sireum/kekinian/releases/tag/4.20230330.51aa33e) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20230330.51aa33e https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [110166f](https://github.com/sireum/hamr-codegen/commit/110166f) add initialize flow support

* [2bc1a14](https://github.com/sireum/hamr-codegen/commit/2bc1a14) update build props

* [03b0b65](https://github.com/sireum/hamr-codegen/commit/03b0b65) update submodules

* [0f5d767](https://github.com/sireum/hamr-codegen/commit/0f5d767) add gumbo flow support

* [6a03b45](https://github.com/sireum/hamr-codegen/commit/6a03b45) update submodules

* [2b50759](https://github.com/sireum/hamr-codegen/commit/2b50759) gumbox

* [f8c6baf](https://github.com/sireum/hamr-codegen/commit/f8c6baf) update submodules

* [4d877f8](https://github.com/sireum/hamr-codegen/commit/4d877f8) update submodules

* [b3bcc0f](https://github.com/sireum/hamr-codegen/commit/b3bcc0f) update build props

* [0404fac](https://github.com/sireum/hamr-codegen/commit/0404fac) update submodules

* [1094960](https://github.com/sireum/hamr-codegen/commit/1094960) update build props

* [51ad07c](https://github.com/sireum/hamr-codegen/commit/51ad07c) update build props

* [17d643a](https://github.com/sireum/hamr-codegen/commit/17d643a) update submodules

* [4dc6087](https://github.com/sireum/hamr-codegen/commit/4dc6087) update submodules

* [2e6d544](https://github.com/sireum/hamr-codegen/commit/2e6d544) update build props
</details>
<br>
<!-- end 4.20230330.51aa33e -->

<!-- begin 4.20230228.964dbb2 -->
# [4.20230228.964dbb2](https://github.com/sireum/kekinian/releases/tag/4.20230228.964dbb2) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20230228.964dbb2 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [0eb8c71](https://github.com/sireum/hamr-codegen/commit/0eb8c71) Added missing return keyword.

* [f552166](https://github.com/sireum/hamr-codegen/commit/f552166) sed linux fix

* [9b3a15d](https://github.com/sireum/hamr-codegen/commit/9b3a15d) update submodules

* [fa1cc60](https://github.com/sireum/hamr-codegen/commit/fa1cc60) update build props

* [f5f18f2](https://github.com/sireum/hamr-codegen/commit/f5f18f2) use z3 4.11.2. on camkes

* [7f8f602](https://github.com/sireum/hamr-codegen/commit/7f8f602) revert win ci

* [2e53d80](https://github.com/sireum/hamr-codegen/commit/2e53d80) update submodules

* [27ed9ac](https://github.com/sireum/hamr-codegen/commit/27ed9ac) update build prop

* [a294de6](https://github.com/sireum/hamr-codegen/commit/a294de6) update submodules

* [74bc0d0](https://github.com/sireum/hamr-codegen/commit/74bc0d0) add bleeding edge option

* [7337fc3](https://github.com/sireum/hamr-codegen/commit/7337fc3) update workflows

* [3a69695](https://github.com/sireum/hamr-codegen/commit/3a69695) update submodules

* [50e90ce](https://github.com/sireum/hamr-codegen/commit/50e90ce) update build props

* [6c4901c](https://github.com/sireum/hamr-codegen/commit/6c4901c) matrix rest of cis

* [ff94dbb](https://github.com/sireum/hamr-codegen/commit/ff94dbb) Update CI-windows.yml

* [feb4e14](https://github.com/sireum/hamr-codegen/commit/feb4e14) don't fail fast

* [46fe7d4](https://github.com/sireum/hamr-codegen/commit/46fe7d4) update submodules

* [949b730](https://github.com/sireum/hamr-codegen/commit/949b730) update submodules

* [b963539](https://github.com/sireum/hamr-codegen/commit/b963539) partition vms

* [ce617c2](https://github.com/sireum/hamr-codegen/commit/ce617c2) update submodule

* [33e0d4f](https://github.com/sireum/hamr-codegen/commit/33e0d4f) use mill.bat on windows

* [1af2944](https://github.com/sireum/hamr-codegen/commit/1af2944) update submodule

* [c13a4ce](https://github.com/sireum/hamr-codegen/commit/c13a4ce) ci tweaks

* [b148253](https://github.com/sireum/hamr-codegen/commit/b148253) update submodules

* [4da2f77](https://github.com/sireum/hamr-codegen/commit/4da2f77) update build props

* [dc568de](https://github.com/sireum/hamr-codegen/commit/dc568de) update submodules

* [5062fef](https://github.com/sireum/hamr-codegen/commit/5062fef) update submodules

* [5cdb201](https://github.com/sireum/hamr-codegen/commit/5cdb201) update build props

* [82e357b](https://github.com/sireum/hamr-codegen/commit/82e357b) update arsit

* [fe5b174](https://github.com/sireum/hamr-codegen/commit/fe5b174) switch to range types

* [0f88bb1](https://github.com/sireum/hamr-codegen/commit/0f88bb1) update urls

* [a5c6d7a](https://github.com/sireum/hamr-codegen/commit/a5c6d7a) Updated trafo.

* [033af99](https://github.com/sireum/hamr-codegen/commit/033af99) Added index annotation on type parameters.

* [87046a0](https://github.com/sireum/hamr-codegen/commit/87046a0) update submodule

* [8568947](https://github.com/sireum/hamr-codegen/commit/8568947) fix yml

* [96c4b27](https://github.com/sireum/hamr-codegen/commit/96c4b27) Update CI-windows.yml

* [3759801](https://github.com/sireum/hamr-codegen/commit/3759801) Update CI-windows.yml

* [2308ebd](https://github.com/sireum/hamr-codegen/commit/2308ebd) add win ci matrix

* [1b0dbb7](https://github.com/sireum/hamr-codegen/commit/1b0dbb7) update submodules

* [c61ec5c](https://github.com/sireum/hamr-codegen/commit/c61ec5c) remove unused method

* [701d8a1](https://github.com/sireum/hamr-codegen/commit/701d8a1) update build props
</details>
<br>
<!-- end 4.20230228.964dbb2 -->

<!-- begin 4.20230111.54ac097 -->
# [4.20230111.54ac097](https://github.com/sireum/kekinian/releases/tag/4.20230111.54ac097) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20230111.54ac097 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [f965944](https://github.com/sireum/hamr-codegen/commit/f965944) update submodules

* [9278897](https://github.com/sireum/hamr-codegen/commit/9278897) update submodule

* [220519e](https://github.com/sireum/hamr-codegen/commit/220519e) update submodule

* [ae1c895](https://github.com/sireum/hamr-codegen/commit/ae1c895) update submodule

* [1cd5b29](https://github.com/sireum/hamr-codegen/commit/1cd5b29) update submodules

* [65d0493](https://github.com/sireum/hamr-codegen/commit/65d0493) update build deps

* [6ee72b7](https://github.com/sireum/hamr-codegen/commit/6ee72b7) update submodule

* [6b83124](https://github.com/sireum/hamr-codegen/commit/6b83124) update submodule

* [683ea6b](https://github.com/sireum/hamr-codegen/commit/683ea6b) update submodules

* [ecc2ead](https://github.com/sireum/hamr-codegen/commit/ecc2ead) allow array defs without dims

* [8bfa39c](https://github.com/sireum/hamr-codegen/commit/8bfa39c) update arsit

* [bcc129c](https://github.com/sireum/hamr-codegen/commit/bcc129c) Updated commit years.

* [e2a026f](https://github.com/sireum/hamr-codegen/commit/e2a026f) add fully qualified sergen/transpilier names
</details>
<br>
<!-- end 4.20230111.54ac097 -->

<!-- begin 4.20221216.cf6bed3 -->
# [4.20221216.cf6bed3](https://github.com/sireum/kekinian/releases/tag/4.20221216.cf6bed3) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20221216.cf6bed3 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [aae111e](https://github.com/sireum/hamr-codegen/commit/aae111e) emit errors when array type definitions are ill formed

* [a250911](https://github.com/sireum/hamr-codegen/commit/a250911) update submodules

* [70874c6](https://github.com/sireum/hamr-codegen/commit/70874c6) remove requirement that root component's identifier ends in _Instance

* [3f165fa](https://github.com/sireum/hamr-codegen/commit/3f165fa) update build props and expected

* [680948d](https://github.com/sireum/hamr-codegen/commit/680948d) update build props

* [81c3a6d](https://github.com/sireum/hamr-codegen/commit/81c3a6d) update submodule

* [6a7aae8](https://github.com/sireum/hamr-codegen/commit/6a7aae8) fix osate hash

* [c58391e](https://github.com/sireum/hamr-codegen/commit/c58391e) update submodule

* [f21ab91](https://github.com/sireum/hamr-codegen/commit/f21ab91) update submodule

* [4deeec7](https://github.com/sireum/hamr-codegen/commit/4deeec7) allow sireum init to install ive, install osate under bin dir, better usage info

* [2b2927d](https://github.com/sireum/hamr-codegen/commit/2b2927d) update submodule

* [590fc8a](https://github.com/sireum/hamr-codegen/commit/590fc8a) update submodule

* [3effe43](https://github.com/sireum/hamr-codegen/commit/3effe43) only check versions when kekinian repo is present

* [5db5f25](https://github.com/sireum/hamr-codegen/commit/5db5f25) move osate plugin vers to separate file

* [b132d11](https://github.com/sireum/hamr-codegen/commit/b132d11) update submodule

* [f2abc87](https://github.com/sireum/hamr-codegen/commit/f2abc87) add version checks

* [81180ef](https://github.com/sireum/hamr-codegen/commit/81180ef) Merged init.ps1 into updated init.bat.

* [580c0c0](https://github.com/sireum/hamr-codegen/commit/580c0c0) update submodule

* [ff9b704](https://github.com/sireum/hamr-codegen/commit/ff9b704) Updated Slash scripts to use the new Slash preamble format.

* [54b7623](https://github.com/sireum/hamr-codegen/commit/54b7623) update submodules

* [f54fb12](https://github.com/sireum/hamr-codegen/commit/f54fb12) update submodules

* [ede744a](https://github.com/sireum/hamr-codegen/commit/ede744a) install mill

* [6d1cacf](https://github.com/sireum/hamr-codegen/commit/6d1cacf) update submodules

* [dd9e75b](https://github.com/sireum/hamr-codegen/commit/dd9e75b) install sbt
</details>
<br>
<!-- end 4.20221216.cf6bed3 -->

<!-- begin 4.20221130.c350258 -->
# [4.20221130.c350258](https://github.com/sireum/kekinian/releases/tag/4.20221130.c350258) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20221130.c350258 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [37d35d6](https://github.com/sireum/hamr-codegen/commit/37d35d6) update submodules

* [30e0dfe](https://github.com/sireum/hamr-codegen/commit/30e0dfe) add all slang interpolates

* [5c4abcf](https://github.com/sireum/hamr-codegen/commit/5c4abcf) update submodules

* [44b2201](https://github.com/sireum/hamr-codegen/commit/44b2201) add dimensions field to array types

* [7f29f87](https://github.com/sireum/hamr-codegen/commit/7f29f87) require name provider for aadl types

* [e145a6d](https://github.com/sireum/hamr-codegen/commit/e145a6d) update submodules

* [9dc227a](https://github.com/sireum/hamr-codegen/commit/9dc227a) install tools via kekinian's build.cmd

* [93e3f73](https://github.com/sireum/hamr-codegen/commit/93e3f73) update submodules

* [845de5b](https://github.com/sireum/hamr-codegen/commit/845de5b) use stable camkes image if latest causes failures

* [4675b57](https://github.com/sireum/hamr-codegen/commit/4675b57) update submodules

* [0ff60da](https://github.com/sireum/hamr-codegen/commit/0ff60da) update build.cmd

* [3573bf0](https://github.com/sireum/hamr-codegen/commit/3573bf0) Updated build.sc.
</details>
<br>
<!-- end 4.20221130.c350258 -->

<!-- begin 4.20221110.3001643 -->
# [4.20221110.3001643](https://github.com/sireum/kekinian/releases/tag/4.20221110.3001643) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20221110.3001643 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [3c2c75f](https://github.com/sireum/hamr-codegen/commit/3c2c75f) update submodules

* [e88f4fe](https://github.com/sireum/hamr-codegen/commit/e88f4fe) add string to st helper

* [5368789](https://github.com/sireum/hamr-codegen/commit/5368789) update submodule

* [d5f4be3](https://github.com/sireum/hamr-codegen/commit/d5f4be3) update submodules

* [ddbf7f9](https://github.com/sireum/hamr-codegen/commit/ddbf7f9) add plugins

* [5859ec2](https://github.com/sireum/hamr-codegen/commit/5859ec2) Updated GitHub Action workflow files.

* [7156de2](https://github.com/sireum/hamr-codegen/commit/7156de2) Adapted to Slang changes.

* [98b3b49](https://github.com/sireum/hamr-codegen/commit/98b3b49) update submodule

* [b57a26b](https://github.com/sireum/hamr-codegen/commit/b57a26b) update submodule

* [5d7151a](https://github.com/sireum/hamr-codegen/commit/5d7151a) rename scripts

* [c13e21f](https://github.com/sireum/hamr-codegen/commit/c13e21f) update submodules

* [896ffe6](https://github.com/sireum/hamr-codegen/commit/896ffe6) update submodule

* [4ddd871](https://github.com/sireum/hamr-codegen/commit/4ddd871) update submodule

* [5316f0d](https://github.com/sireum/hamr-codegen/commit/5316f0d) continue on next line when end marker has been found
</details>
<br>
<!-- end 4.20221110.3001643 -->

<!-- begin 4.20221006.c8a44f5 -->
# [4.20221006.c8a44f5](https://github.com/sireum/kekinian/releases/tag/4.20221006.c8a44f5) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20221006.c8a44f5 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [9bba045](https://github.com/sireum/hamr-codegen/commit/9bba045) update submodule

* [f172b3c](https://github.com/sireum/hamr-codegen/commit/f172b3c) return cached results for structurally equiv annexes

* [a6bce8d](https://github.com/sireum/hamr-codegen/commit/a6bce8d) Adapted to Slang AST changes.
</details>
<br>
<!-- end 4.20221006.c8a44f5 -->

<!-- begin 4.20220926.e3e8203 -->
# [4.20220926.e3e8203](https://github.com/sireum/kekinian/releases/tag/4.20220926.e3e8203) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20220926.e3e8203 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [9738d4a](https://github.com/sireum/hamr-codegen/commit/9738d4a) update submodule

* [76d249c](https://github.com/sireum/hamr-codegen/commit/76d249c) adapt to ive config changes

* [e1b0920](https://github.com/sireum/hamr-codegen/commit/e1b0920) update submodules

* [950dc2d](https://github.com/sireum/hamr-codegen/commit/950dc2d) expose name providers

* [bcac65a](https://github.com/sireum/hamr-codegen/commit/bcac65a) add osate api

* [455897c](https://github.com/sireum/hamr-codegen/commit/455897c) update submodules

* [a38f7d7](https://github.com/sireum/hamr-codegen/commit/a38f7d7) allow multiple visitors to handle annex

* [66a84a6](https://github.com/sireum/hamr-codegen/commit/66a84a6) add tipe and ive modes

* [b312c99](https://github.com/sireum/hamr-codegen/commit/b312c99) sym rename

* [d208f62](https://github.com/sireum/hamr-codegen/commit/d208f62) Update CI-camkes.yml

* [94dc904](https://github.com/sireum/hamr-codegen/commit/94dc904) stop after first transpiler error

* [9ab0d0a](https://github.com/sireum/hamr-codegen/commit/9ab0d0a) update submodule

* [243a71d](https://github.com/sireum/hamr-codegen/commit/243a71d) pass separate reporter to transpiler callback method

* [f29f437](https://github.com/sireum/hamr-codegen/commit/f29f437) update submodules

* [4b7bb88](https://github.com/sireum/hamr-codegen/commit/4b7bb88) switch to name provider

* [d350bae](https://github.com/sireum/hamr-codegen/commit/d350bae) Update CI-windows.yml

* [5b29cd2](https://github.com/sireum/hamr-codegen/commit/5b29cd2) update submodule
</details>
<br>
<!-- end 4.20220926.e3e8203 -->

<!-- begin 4.20220822.8603817 -->
# [4.20220822.8603817](https://github.com/sireum/kekinian/releases/tag/4.20220822.8603817) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20220822.8603817 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [e625646](https://github.com/sireum/hamr-codegen/commit/e625646) update submodules

* [926b757](https://github.com/sireum/hamr-codegen/commit/926b757) ignore ext projects

* [20624e3](https://github.com/sireum/hamr-codegen/commit/20624e3) update script

* [4cb228f](https://github.com/sireum/hamr-codegen/commit/4cb228f) update submodule

* [9e3c6b0](https://github.com/sireum/hamr-codegen/commit/9e3c6b0) add support for slang binary op precedence

* [b279255](https://github.com/sireum/hamr-codegen/commit/b279255) Added support for In(this).

* [fe956b0](https://github.com/sireum/hamr-codegen/commit/fe956b0) update submodules

* [0cd2ddc](https://github.com/sireum/hamr-codegen/commit/0cd2ddc) update submodule

* [fdb118d](https://github.com/sireum/hamr-codegen/commit/fdb118d) Changed GclResolver.libraryReporter to memoize def instead of val to prevent issues with Graal native-image.

* [bd54c77](https://github.com/sireum/hamr-codegen/commit/bd54c77) update arsit

* [ad6262f](https://github.com/sireum/hamr-codegen/commit/ad6262f) update submodule

* [a83d560](https://github.com/sireum/hamr-codegen/commit/a83d560) Updated arsit.

* [d08326e](https://github.com/sireum/hamr-codegen/commit/d08326e) Added support for qualified name in reads/modifies clauses. Removed Old(...) spec exp. Added At(...) spec exp.

* [34d65c8](https://github.com/sireum/hamr-codegen/commit/34d65c8) update submodules

* [4fe5dda](https://github.com/sireum/hamr-codegen/commit/4fe5dda) add support for osate domain_mapping

* [9c43f07](https://github.com/sireum/hamr-codegen/commit/9c43f07) Added type variable annotations.

* [cc3d9e6](https://github.com/sireum/hamr-codegen/commit/cc3d9e6) Update arsit submodule for John's simple comment additions

* [fda4723](https://github.com/sireum/hamr-codegen/commit/fda4723) update submodules

* [5af55a5](https://github.com/sireum/hamr-codegen/commit/5af55a5) update submodules

* [93508d7](https://github.com/sireum/hamr-codegen/commit/93508d7) add support for pure method's Res symbol

* [45e6518](https://github.com/sireum/hamr-codegen/commit/45e6518) update submodules

* [3cd47d2](https://github.com/sireum/hamr-codegen/commit/3cd47d2) add library visitor
</details>
<br>
<!-- end 4.20220822.8603817 -->

<!-- begin 4.20220701.e3f6d0e -->
# [4.20220701.e3f6d0e](https://github.com/sireum/kekinian/releases/tag/4.20220701.e3f6d0e) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20220701.e3f6d0e https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [3eb6137](https://github.com/sireum/hamr-codegen/commit/3eb6137) add gcl library

* [4abdce6](https://github.com/sireum/hamr-codegen/commit/4abdce6) allow MustSend without expected value for event data ports

* [f691982](https://github.com/sireum/hamr-codegen/commit/f691982) update submodules

* [ebb9144](https://github.com/sireum/hamr-codegen/commit/ebb9144) only allow state vars in In exprs

* [669c6e5](https://github.com/sireum/hamr-codegen/commit/669c6e5) resolve uifs

* [35dc033](https://github.com/sireum/hamr-codegen/commit/35dc033) update submodules

* [426fe29](https://github.com/sireum/hamr-codegen/commit/426fe29) resolve general assume/guarantee

* [5196740](https://github.com/sireum/hamr-codegen/commit/5196740) Update CI-camkes.yml

* [d9f3e25](https://github.com/sireum/hamr-codegen/commit/d9f3e25) Update CI-camkes.yml

* [a5f0217](https://github.com/sireum/hamr-codegen/commit/a5f0217) update submodule

* [b455eb6](https://github.com/sireum/hamr-codegen/commit/b455eb6) update submodule

* [6dcb3b9](https://github.com/sireum/hamr-codegen/commit/6dcb3b9) update submodules

* [7c8df57](https://github.com/sireum/hamr-codegen/commit/7c8df57) update submodules

* [11f45ad](https://github.com/sireum/hamr-codegen/commit/11f45ad) update submodule

* [622b615](https://github.com/sireum/hamr-codegen/commit/622b615) update submodule

* [f523456](https://github.com/sireum/hamr-codegen/commit/f523456) add logika test options

* [7c1bbd9](https://github.com/sireum/hamr-codegen/commit/7c1bbd9) update submodules

* [5cd7607](https://github.com/sireum/hamr-codegen/commit/5cd7607) add compute entrypoint support

* [1f7cd03](https://github.com/sireum/hamr-codegen/commit/1f7cd03) add compute entrypoint support

* [2a85510](https://github.com/sireum/hamr-codegen/commit/2a85510) rewrite api calls

* [c88f6dd](https://github.com/sireum/hamr-codegen/commit/c88f6dd) use uri

* [77b09e8](https://github.com/sireum/hamr-codegen/commit/77b09e8) handle empty case

* [ba6de67](https://github.com/sireum/hamr-codegen/commit/ba6de67) update tests

* [f085e17](https://github.com/sireum/hamr-codegen/commit/f085e17) update submodule

* [a11ba5a](https://github.com/sireum/hamr-codegen/commit/a11ba5a) add slang package info

* [761adb5](https://github.com/sireum/hamr-codegen/commit/761adb5) refine type hierarchy, add support for enums

* [1b8a791](https://github.com/sireum/hamr-codegen/commit/1b8a791) update submodules

* [30a39eb](https://github.com/sireum/hamr-codegen/commit/30a39eb) gumbo scripts

* [6b4f16a](https://github.com/sireum/hamr-codegen/commit/6b4f16a) update submodules

* [ca4e065](https://github.com/sireum/hamr-codegen/commit/ca4e065) adapt to gcl changes

* [4ba11b2](https://github.com/sireum/hamr-codegen/commit/4ba11b2) update version tags

* [c828c2e](https://github.com/sireum/hamr-codegen/commit/c828c2e) update script

* [de2b882](https://github.com/sireum/hamr-codegen/commit/de2b882) update submodules
</details>
<br>
<!-- end 4.20220701.e3f6d0e -->

<!-- begin 4.20220526.4bb6bfe -->
# [4.20220526.4bb6bfe](https://github.com/sireum/kekinian/releases/tag/4.20220526.4bb6bfe) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20220526.4bb6bfe https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [53edb9c](https://github.com/sireum/hamr-codegen/commit/53edb9c) add module names

* [99e96d3](https://github.com/sireum/hamr-codegen/commit/99e96d3) update submodules

* [4a59f4f](https://github.com/sireum/hamr-codegen/commit/4a59f4f) Update CI-camkes.yml

* [d453e19](https://github.com/sireum/hamr-codegen/commit/d453e19) update test submodule
</details>
<br>
<!-- end 4.20220526.4bb6bfe -->

<!-- begin 4.20220513.725f0c2 -->
# [4.20220513.725f0c2](https://github.com/sireum/kekinian/releases/tag/4.20220513.725f0c2) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20220513.725f0c2 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [983db91](https://github.com/sireum/hamr-codegen/commit/983db91) try emacs hack

* [1116c5a](https://github.com/sireum/hamr-codegen/commit/1116c5a) Update CI-camkes.yml

* [3ec855a](https://github.com/sireum/hamr-codegen/commit/3ec855a) recursive checkout

* [fdd98ad](https://github.com/sireum/hamr-codegen/commit/fdd98ad) update

* [c9cfb4b](https://github.com/sireum/hamr-codegen/commit/c9cfb4b) update camkes ci

* [b9ce765](https://github.com/sireum/hamr-codegen/commit/b9ce765) add camkes ci

* [42fa428](https://github.com/sireum/hamr-codegen/commit/42fa428) Merge branch 'master' of https://github.com/sireum/hamr-codegen

* [2d03677](https://github.com/sireum/hamr-codegen/commit/2d03677) Merge test submodule (updates to TempSensor behavior tests)

* [5b05c60](https://github.com/sireum/hamr-codegen/commit/5b05c60) correct var name

* [9177278](https://github.com/sireum/hamr-codegen/commit/9177278) Use both CVC4 and CVC5.

* [54ece80](https://github.com/sireum/hamr-codegen/commit/54ece80) fix file name

* [12281b7](https://github.com/sireum/hamr-codegen/commit/12281b7) update submodules

* [2c855ae](https://github.com/sireum/hamr-codegen/commit/2c855ae) install osate gumbo when ci

* [755c133](https://github.com/sireum/hamr-codegen/commit/755c133) Merge branch 'master' of https://github.com/sireum/hamr-codegen

* [bfb5fb0](https://github.com/sireum/hamr-codegen/commit/bfb5fb0) test submodule (adding TempControl)

* [52037fd](https://github.com/sireum/hamr-codegen/commit/52037fd) update instructions
</details>
<br>
<!-- end 4.20220513.725f0c2 -->

<!-- begin 4.20220502.83e1a78 -->
# [4.20220502.83e1a78](https://github.com/sireum/kekinian/releases/tag/4.20220502.83e1a78) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20220502.83e1a78 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [a3a7626](https://github.com/sireum/hamr-codegen/commit/a3a7626) sbt/mill project gen optional

* [b426809](https://github.com/sireum/hamr-codegen/commit/b426809) preserve final empty segment

* [f9d32de](https://github.com/sireum/hamr-codegen/commit/f9d32de) update submodule

* [29ab0aa](https://github.com/sireum/hamr-codegen/commit/29ab0aa) Add Temp Control Simple Temp to Behavior Tests (updating submodule)

* [50e718c](https://github.com/sireum/hamr-codegen/commit/50e718c) update submodule

* [28c0d46](https://github.com/sireum/hamr-codegen/commit/28c0d46) install osate gumbo when ci

* [49a9dc9](https://github.com/sireum/hamr-codegen/commit/49a9dc9) update submodule

* [adf6534](https://github.com/sireum/hamr-codegen/commit/adf6534) Update testing submodule

* [01c7b61](https://github.com/sireum/hamr-codegen/commit/01c7b61) update submodule

* [5d6bce8](https://github.com/sireum/hamr-codegen/commit/5d6bce8) update submodule

* [787e31f](https://github.com/sireum/hamr-codegen/commit/787e31f) update submodule

* [3c4d79c](https://github.com/sireum/hamr-codegen/commit/3c4d79c) Update CI-windows.yml

* [4c9cf0d](https://github.com/sireum/hamr-codegen/commit/4c9cf0d) update submodule

* [7d34f33](https://github.com/sireum/hamr-codegen/commit/7d34f33) move to gumbo package

* [2f54c3b](https://github.com/sireum/hamr-codegen/commit/2f54c3b) update submodule

* [cdbd60b](https://github.com/sireum/hamr-codegen/commit/cdbd60b) update submodule

* [ee893a2](https://github.com/sireum/hamr-codegen/commit/ee893a2) remove gumbo_models

* [ab0db06](https://github.com/sireum/hamr-codegen/commit/ab0db06) update preamble

* [1b13d70](https://github.com/sireum/hamr-codegen/commit/1b13d70) add repos

* [d4ae63a](https://github.com/sireum/hamr-codegen/commit/d4ae63a) update submodule

* [35ace04](https://github.com/sireum/hamr-codegen/commit/35ace04) update submodules

* [38a43e1](https://github.com/sireum/hamr-codegen/commit/38a43e1) add cligen for testing

* [fe3502f](https://github.com/sireum/hamr-codegen/commit/fe3502f) update submodules

* [45812e1](https://github.com/sireum/hamr-codegen/commit/45812e1) add external tests

* [487d1bd](https://github.com/sireum/hamr-codegen/commit/487d1bd) update submodules

* [be325b7](https://github.com/sireum/hamr-codegen/commit/be325b7) switch to test-ext
</details>
<br>
<!-- end 4.20220502.83e1a78 -->

<!-- begin 4.20220414.3ed18e3 -->
# [4.20220414.3ed18e3](https://github.com/sireum/kekinian/releases/tag/4.20220414.3ed18e3) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20220414.3ed18e3 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [6ea2656](https://github.com/sireum/hamr-codegen/commit/6ea2656) update submodule

* [ffec56e](https://github.com/sireum/hamr-codegen/commit/ffec56e) add back verbose check

* [6dfa78f](https://github.com/sireum/hamr-codegen/commit/6dfa78f) move test_tmp to test

* [cd3be2a](https://github.com/sireum/hamr-codegen/commit/cd3be2a) move test to tmp

* [a489b52](https://github.com/sireum/hamr-codegen/commit/a489b52) update submodules

* [eed4a46](https://github.com/sireum/hamr-codegen/commit/eed4a46) update submodules

* [e00b3b2](https://github.com/sireum/hamr-codegen/commit/e00b3b2) update submodules

* [35c86cc](https://github.com/sireum/hamr-codegen/commit/35c86cc) refine message printing

* [8176e7a](https://github.com/sireum/hamr-codegen/commit/8176e7a) update submodules

* [cf3950f](https://github.com/sireum/hamr-codegen/commit/cf3950f) add slang frontend to common's mill module

* [6f65fac](https://github.com/sireum/hamr-codegen/commit/6f65fac) check for dir

* [130a55e](https://github.com/sireum/hamr-codegen/commit/130a55e) update submodules

* [d29ecf6](https://github.com/sireum/hamr-codegen/commit/d29ecf6) allow for different test roots

* [5c223c6](https://github.com/sireum/hamr-codegen/commit/5c223c6) allow for different test roots

* [dce59d5](https://github.com/sireum/hamr-codegen/commit/dce59d5) resolve modifies for initializes

* [ba95ca1](https://github.com/sireum/hamr-codegen/commit/ba95ca1) add extra test resources

* [62aa126](https://github.com/sireum/hamr-codegen/commit/62aa126) load library reporter in object

* [02830c0](https://github.com/sireum/hamr-codegen/commit/02830c0) update submodules

* [91369b9](https://github.com/sireum/hamr-codegen/commit/91369b9) add empty type

* [53306d4](https://github.com/sireum/hamr-codegen/commit/53306d4) update submodules

* [9c6300c](https://github.com/sireum/hamr-codegen/commit/9c6300c) add lit interpolation support

* [e4254d5](https://github.com/sireum/hamr-codegen/commit/e4254d5) update submodules

* [6b33e9a](https://github.com/sireum/hamr-codegen/commit/6b33e9a) update submodules

* [7aecf60](https://github.com/sireum/hamr-codegen/commit/7aecf60) remove redundant error msg

* [f46ca5d](https://github.com/sireum/hamr-codegen/commit/f46ca5d) update submodules

* [751d9fd](https://github.com/sireum/hamr-codegen/commit/751d9fd) update submodules

* [5251b97](https://github.com/sireum/hamr-codegen/commit/5251b97) update submodule

* [a53df6c](https://github.com/sireum/hamr-codegen/commit/a53df6c) remove slang when cleaning

* [9540b59](https://github.com/sireum/hamr-codegen/commit/9540b59) remove symlink

* [9621a27](https://github.com/sireum/hamr-codegen/commit/9621a27) update submodules

* [62f4eac](https://github.com/sireum/hamr-codegen/commit/62f4eac) switch gcl to use slang exp

* [851d527](https://github.com/sireum/hamr-codegen/commit/851d527) switch to using IdPath
</details>
<br>
<!-- end 4.20220414.3ed18e3 -->

<!-- begin 4.20220321.26aca77 -->
# [4.20220321.26aca77](https://github.com/sireum/kekinian/releases/tag/4.20220321.26aca77) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20220321.26aca77 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [5c6cbdf](https://github.com/sireum/hamr-codegen/commit/5c6cbdf) update arsit

* [fbe8aac](https://github.com/sireum/hamr-codegen/commit/fbe8aac) update arsit

* [ac132a7](https://github.com/sireum/hamr-codegen/commit/ac132a7) update act

* [433760b](https://github.com/sireum/hamr-codegen/commit/433760b) update act
</details>
<br>
<!-- end 4.20220321.26aca77 -->

<!-- begin 4.20220302.7ee2ecc -->
# [4.20220302.7ee2ecc](https://github.com/sireum/kekinian/releases/tag/4.20220302.7ee2ecc) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20220302.7ee2ecc https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [e482e0d](https://github.com/sireum/hamr-codegen/commit/e482e0d) update submodules

* [0da270a](https://github.com/sireum/hamr-codegen/commit/0da270a) update act to support camkes-vm

* [9b425b0](https://github.com/sireum/hamr-codegen/commit/9b425b0) remove virt processor period requirement

* [d97b031](https://github.com/sireum/hamr-codegen/commit/d97b031) add api check flags

* [6cd7677](https://github.com/sireum/hamr-codegen/commit/6cd7677) update submodules

* [9a6cdb2](https://github.com/sireum/hamr-codegen/commit/9a6cdb2) update submodule

* [55d039d](https://github.com/sireum/hamr-codegen/commit/55d039d) update submodules
</details>
<br>
<!-- end 4.20220302.7ee2ecc -->

<!-- begin 4.20220211.d12a474 -->
# [4.20220211.d12a474](https://github.com/sireum/kekinian/releases/tag/4.20220211.d12a474) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20220211.d12a474 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [a3905c9](https://github.com/sireum/hamr-codegen/commit/a3905c9) update submodules

* [c131680](https://github.com/sireum/hamr-codegen/commit/c131680) resolve integration clauses
</details>
<br>
<!-- end 4.20220211.d12a474 -->

<!-- begin 4.20220128.7d1855b -->
# [4.20220128.7d1855b](https://github.com/sireum/kekinian/releases/tag/4.20220128.7d1855b) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20220128.7d1855b https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [80e9199](https://github.com/sireum/hamr-codegen/commit/80e9199) update submodules

* [a2f99d6](https://github.com/sireum/hamr-codegen/commit/a2f99d6) update submodules

* [cf99cd3](https://github.com/sireum/hamr-codegen/commit/cf99cd3) Merge branch 'master' of https://github.com/sireum/hamr-codegen

* [e33069d](https://github.com/sireum/hamr-codegen/commit/e33069d) update submodules

* [a264ac3](https://github.com/sireum/hamr-codegen/commit/a264ac3) Upgraded mill.

* [187bd82](https://github.com/sireum/hamr-codegen/commit/187bd82) Updated copyright years.

* [22b0a1a](https://github.com/sireum/hamr-codegen/commit/22b0a1a) Upgraded mill.

* [8def53c](https://github.com/sireum/hamr-codegen/commit/8def53c) Updated copyright years.

* [c3cae70](https://github.com/sireum/hamr-codegen/commit/c3cae70) update submodules

* [a9a3ad9](https://github.com/sireum/hamr-codegen/commit/a9a3ad9) add annex visitor trait

* [da78930](https://github.com/sireum/hamr-codegen/commit/da78930) add annex visitor trait

* [f988858](https://github.com/sireum/hamr-codegen/commit/f988858) update submodules

* [faffbc1](https://github.com/sireum/hamr-codegen/commit/faffbc1) add bool lit support

* [b24bb39](https://github.com/sireum/hamr-codegen/commit/b24bb39) update submodules

* [38ca7c1](https://github.com/sireum/hamr-codegen/commit/38ca7c1) tipe fixes

* [4a1cef5](https://github.com/sireum/hamr-codegen/commit/4a1cef5) update submodules

* [5c0094e](https://github.com/sireum/hamr-codegen/commit/5c0094e) diff off name

* [23d38dc](https://github.com/sireum/hamr-codegen/commit/23d38dc) update submodules

* [81553b3](https://github.com/sireum/hamr-codegen/commit/81553b3) added gumbo gen

* [5a85ef0](https://github.com/sireum/hamr-codegen/commit/5a85ef0) Merge branch 'dev' of https://github.com/sireum/hamr-codegen into dev

* [42fbeb6](https://github.com/sireum/hamr-codegen/commit/42fbeb6) added gumbo
</details>
<br>
<!-- end 4.20220128.7d1855b -->

<!-- begin 4.20211223.c717627 -->
# [4.20211223.c717627](https://github.com/sireum/kekinian/releases/tag/4.20211223.c717627) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20211223.c717627 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [3159829](https://github.com/sireum/hamr-codegen/commit/3159829) update submodules

* [10277c7](https://github.com/sireum/hamr-codegen/commit/10277c7) added gumbo

* [b81cd5a](https://github.com/sireum/hamr-codegen/commit/b81cd5a) Adapted to changes in runtime library.

* [54294f3](https://github.com/sireum/hamr-codegen/commit/54294f3) Generalized cvc4 to cvc to support both cvc4 and cvc5.

* [0ea7ab8](https://github.com/sireum/hamr-codegen/commit/0ea7ab8) Generalized cvc4 to cvc to support both cvc4 and cvc5.
</details>
<br>
<!-- end 4.20211223.c717627 -->

<!-- begin 4.20211207.54c5b35 -->
# [4.20211207.54c5b35](https://github.com/sireum/kekinian/releases/tag/4.20211207.54c5b35) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20211207.54c5b35 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [58b40f7](https://github.com/sireum/hamr-codegen/commit/58b40f7) Adapted to changes in runtime library.

* [4d75e95](https://github.com/sireum/hamr-codegen/commit/4d75e95) update submodules

* [308c233](https://github.com/sireum/hamr-codegen/commit/308c233) update submodules

* [6707535](https://github.com/sireum/hamr-codegen/commit/6707535) remove vm rewriter

* [a533f94](https://github.com/sireum/hamr-codegen/commit/a533f94) add secmf support
</details>
<br>
<!-- end 4.20211207.54c5b35 -->

<!-- begin 4.20211103.09b1e32 -->
# [4.20211103.09b1e32](https://github.com/sireum/kekinian/releases/tag/4.20211103.09b1e32) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20211103.09b1e32 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [a4ac29f](https://github.com/sireum/hamr-codegen/commit/a4ac29f) update submodules

* [699ef25](https://github.com/sireum/hamr-codegen/commit/699ef25) update submodules

* [f75d1f5](https://github.com/sireum/hamr-codegen/commit/f75d1f5) don't compile c code under window github ci

* [ee74fdd](https://github.com/sireum/hamr-codegen/commit/ee74fdd) try older cygwin

* [8eeec9b](https://github.com/sireum/hamr-codegen/commit/8eeec9b) try older cygwin

* [84121a0](https://github.com/sireum/hamr-codegen/commit/84121a0) update submodules

* [310c5cc](https://github.com/sireum/hamr-codegen/commit/310c5cc) update submodules

* [c5fa032](https://github.com/sireum/hamr-codegen/commit/c5fa032) update submodules

* [4945e58](https://github.com/sireum/hamr-codegen/commit/4945e58) update submodules

* [0818ad6](https://github.com/sireum/hamr-codegen/commit/0818ad6) add features to all components

* [048e4b5](https://github.com/sireum/hamr-codegen/commit/048e4b5) update submodules

* [8472166](https://github.com/sireum/hamr-codegen/commit/8472166) add period

* [b3b84df](https://github.com/sireum/hamr-codegen/commit/b3b84df) add dispatchable trait, drop support for hamr vm annotation

* [36fe0c1](https://github.com/sireum/hamr-codegen/commit/36fe0c1) update submodules

* [ba4a7da](https://github.com/sireum/hamr-codegen/commit/ba4a7da) add features to processes, add aadl maps

* [5ae3d8d](https://github.com/sireum/hamr-codegen/commit/5ae3d8d) update submodules

* [7c4ac66](https://github.com/sireum/hamr-codegen/commit/7c4ac66) update submodules

* [75581e2](https://github.com/sireum/hamr-codegen/commit/75581e2) update expected

* [0aba07d](https://github.com/sireum/hamr-codegen/commit/0aba07d) update submodules

* [50fe555](https://github.com/sireum/hamr-codegen/commit/50fe555) update submodules

* [970037a](https://github.com/sireum/hamr-codegen/commit/970037a) update submodules

* [ce115ec](https://github.com/sireum/hamr-codegen/commit/ce115ec) update expected

* [62e7d64](https://github.com/sireum/hamr-codegen/commit/62e7d64) update submodules

* [6e5c503](https://github.com/sireum/hamr-codegen/commit/6e5c503) update submodules

* [b640fa2](https://github.com/sireum/hamr-codegen/commit/b640fa2) update submodules

* [059433d](https://github.com/sireum/hamr-codegen/commit/059433d) update submodules

* [5b7b9a7](https://github.com/sireum/hamr-codegen/commit/5b7b9a7) update submodules
</details>
<br>
<!-- end 4.20211103.09b1e32 -->

<!-- begin 4.20211020.ddd6008 -->
# [4.20211020.ddd6008](https://github.com/sireum/kekinian/releases/tag/4.20211020.ddd6008) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20211020.ddd6008 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [0cb3f8b](https://github.com/sireum/hamr-codegen/commit/0cb3f8b) Tipe fixes.

* [e4e3505](https://github.com/sireum/hamr-codegen/commit/e4e3505) update submodules

* [3eebe26](https://github.com/sireum/hamr-codegen/commit/3eebe26) Update README.md

* [5a99eee](https://github.com/sireum/hamr-codegen/commit/5a99eee) update submodules

* [8b120bf](https://github.com/sireum/hamr-codegen/commit/8b120bf) use proyek tipe

* [4f505d5](https://github.com/sireum/hamr-codegen/commit/4f505d5) fix event data port issue, add smt solver downloads, add smt2 test mode

* [893280c](https://github.com/sireum/hamr-codegen/commit/893280c) remove github test

* [6d315af](https://github.com/sireum/hamr-codegen/commit/6d315af) github win debug

* [29664ec](https://github.com/sireum/hamr-codegen/commit/29664ec) tipe fixes

* [b938617](https://github.com/sireum/hamr-codegen/commit/b938617) update submodules

* [b99d69f](https://github.com/sireum/hamr-codegen/commit/b99d69f) pacer checks

* [3ba370f](https://github.com/sireum/hamr-codegen/commit/3ba370f) update submodules

* [b5bdb8c](https://github.com/sireum/hamr-codegen/commit/b5bdb8c) Update README.md

* [7be35e8](https://github.com/sireum/hamr-codegen/commit/7be35e8) update submodules

* [a4080cf](https://github.com/sireum/hamr-codegen/commit/a4080cf) split ci's
</details>
<br>
<!-- end 4.20211020.ddd6008 -->

<!-- begin 4.20210930.abd2495 -->
# [4.20210930.abd2495](https://github.com/sireum/kekinian/releases/tag/4.20210930.abd2495) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20210930.abd2495 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [cda3e08](https://github.com/sireum/hamr-codegen/commit/cda3e08) update submodules

* [b003db2](https://github.com/sireum/hamr-codegen/commit/b003db2) update submodules

* [a3a233f](https://github.com/sireum/hamr-codegen/commit/a3a233f) remove window hacks

* [40aa356](https://github.com/sireum/hamr-codegen/commit/40aa356) update submodules

* [0a064e3](https://github.com/sireum/hamr-codegen/commit/0a064e3) win fix

* [357632a](https://github.com/sireum/hamr-codegen/commit/357632a) update submodules

* [27f8cc5](https://github.com/sireum/hamr-codegen/commit/27f8cc5) update submodules

* [21a6475](https://github.com/sireum/hamr-codegen/commit/21a6475) update submodules

* [57aa4f2](https://github.com/sireum/hamr-codegen/commit/57aa4f2) update submodules

* [75885f7](https://github.com/sireum/hamr-codegen/commit/75885f7) try copying cache to c drive under windows

* [d71e722](https://github.com/sireum/hamr-codegen/commit/d71e722) update submodules

* [1a98962](https://github.com/sireum/hamr-codegen/commit/1a98962) 7z manually

* [d17b49f](https://github.com/sireum/hamr-codegen/commit/d17b49f) win path

* [2f6ecb3](https://github.com/sireum/hamr-codegen/commit/2f6ecb3) 7z testing win

* [03f98cf](https://github.com/sireum/hamr-codegen/commit/03f98cf) swtich to GitHub

* [88c01c2](https://github.com/sireum/hamr-codegen/commit/88c01c2) fix build.cmd

* [6114f32](https://github.com/sireum/hamr-codegen/commit/6114f32) retry fetching releases

* [371c3d0](https://github.com/sireum/hamr-codegen/commit/371c3d0) enable release download

* [32e29ca](https://github.com/sireum/hamr-codegen/commit/32e29ca) update submodules

* [0eef65f](https://github.com/sireum/hamr-codegen/commit/0eef65f) add proyek ive mode

* [75198c4](https://github.com/sireum/hamr-codegen/commit/75198c4) add missing symbols

* [ac120c1](https://github.com/sireum/hamr-codegen/commit/ac120c1) add missing symbols

* [ecf07cd](https://github.com/sireum/hamr-codegen/commit/ecf07cd) update submodules
</details>
<br>
<!-- end 4.20210930.abd2495 -->

<!-- begin 4.20210913.ab8f3db -->
# [4.20210913.ab8f3db](https://github.com/sireum/kekinian/releases/tag/4.20210913.ab8f3db) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20210913.ab8f3db https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [7e5b563](https://github.com/sireum/hamr-codegen/commit/7e5b563) update submodules

* [0a626b7](https://github.com/sireum/hamr-codegen/commit/0a626b7) update submodules

* [290404b](https://github.com/sireum/hamr-codegen/commit/290404b) update submodules

* [f2c23ca](https://github.com/sireum/hamr-codegen/commit/f2c23ca) update submodules

* [2063075](https://github.com/sireum/hamr-codegen/commit/2063075) update submodules

* [eb6d41d](https://github.com/sireum/hamr-codegen/commit/eb6d41d) add c arch instance name

* [5d5ee3f](https://github.com/sireum/hamr-codegen/commit/5d5ee3f) update submodules

* [facdc75](https://github.com/sireum/hamr-codegen/commit/facdc75) Update main.yml

* [3825033](https://github.com/sireum/hamr-codegen/commit/3825033) Update main.yml

* [4de5776](https://github.com/sireum/hamr-codegen/commit/4de5776) Update main.yml

* [81526d0](https://github.com/sireum/hamr-codegen/commit/81526d0) switch to gcc

* [490951e](https://github.com/sireum/hamr-codegen/commit/490951e) update submodules

* [d4276c4](https://github.com/sireum/hamr-codegen/commit/d4276c4) update submodules

* [b613486](https://github.com/sireum/hamr-codegen/commit/b613486) update submodules

* [4dd3fd3](https://github.com/sireum/hamr-codegen/commit/4dd3fd3) Update main.yml

* [93eab91](https://github.com/sireum/hamr-codegen/commit/93eab91) update submodules

* [15970f3](https://github.com/sireum/hamr-codegen/commit/15970f3) sfAssert

* [90f2581](https://github.com/sireum/hamr-codegen/commit/90f2581) update submodules

* [602a728](https://github.com/sireum/hamr-codegen/commit/602a728) revert yml

* [f650b8e](https://github.com/sireum/hamr-codegen/commit/f650b8e) update scripts

* [d140f05](https://github.com/sireum/hamr-codegen/commit/d140f05) Update main.yml

* [7318a7c](https://github.com/sireum/hamr-codegen/commit/7318a7c) update expected

* [9a5266c](https://github.com/sireum/hamr-codegen/commit/9a5266c) update submodules

* [7675303](https://github.com/sireum/hamr-codegen/commit/7675303) update submodules

* [95c7b94](https://github.com/sireum/hamr-codegen/commit/95c7b94) use symbol's method

* [ae7f5db](https://github.com/sireum/hamr-codegen/commit/ae7f5db) update submodules

* [f8f38de](https://github.com/sireum/hamr-codegen/commit/f8f38de) update submodules

* [3abf14a](https://github.com/sireum/hamr-codegen/commit/3abf14a) update submodules

* [de446d3](https://github.com/sireum/hamr-codegen/commit/de446d3) tipe fixes

* [08eb255](https://github.com/sireum/hamr-codegen/commit/08eb255) update submodules

* [4e940db](https://github.com/sireum/hamr-codegen/commit/4e940db) use converted content

* [09780ec](https://github.com/sireum/hamr-codegen/commit/09780ec) update arsit

* [447b336](https://github.com/sireum/hamr-codegen/commit/447b336) update arsit

* [7c83d20](https://github.com/sireum/hamr-codegen/commit/7c83d20) update expected

* [830329f](https://github.com/sireum/hamr-codegen/commit/830329f) add 'external' resources

* [ece9b3c](https://github.com/sireum/hamr-codegen/commit/ece9b3c) add back tipe

* [9e703b1](https://github.com/sireum/hamr-codegen/commit/9e703b1) update release script
</details>
<br>
<!-- end 4.20210913.ab8f3db -->

<!-- begin 4.20210901.36f6227 -->
# [4.20210901.36f6227](https://github.com/sireum/kekinian/releases/tag/4.20210901.36f6227) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20210901.36f6227 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [4c7a7a3](https://github.com/sireum/hamr-codegen/commit/4c7a7a3) temporarily disable tipe check

* [c1eee1d](https://github.com/sireum/hamr-codegen/commit/c1eee1d) update build props

* [5befad0](https://github.com/sireum/hamr-codegen/commit/5befad0) update submodules

* [74f2778](https://github.com/sireum/hamr-codegen/commit/74f2778) ensure OS property is Linux for virtual machines

* [29dc420](https://github.com/sireum/hamr-codegen/commit/29dc420) update transpiler test expected

* [a4c0d62](https://github.com/sireum/hamr-codegen/commit/a4c0d62) update submodules

* [d2525df](https://github.com/sireum/hamr-codegen/commit/d2525df) also use virtual processors to identify virtual machines

* [3b233bd](https://github.com/sireum/hamr-codegen/commit/3b233bd) update submodules

* [6062f47](https://github.com/sireum/hamr-codegen/commit/6062f47) github hook test

* [3c91172](https://github.com/sireum/hamr-codegen/commit/3c91172) update submodules
</details>
<br>
<!-- end 4.20210901.36f6227 -->

<!-- begin 4.20210824.72bece8 -->
# [4.20210824.72bece8](https://github.com/sireum/kekinian/releases/tag/4.20210824.72bece8) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20210824.72bece8 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [89b15d1](https://github.com/sireum/hamr-codegen/commit/89b15d1) github hook test

* [f17529d](https://github.com/sireum/hamr-codegen/commit/f17529d) update scripts

* [5b06a42](https://github.com/sireum/hamr-codegen/commit/5b06a42) update submodule

* [cb65e34](https://github.com/sireum/hamr-codegen/commit/cb65e34) update submodules

* [7694040](https://github.com/sireum/hamr-codegen/commit/7694040) update submodules

* [f753556](https://github.com/sireum/hamr-codegen/commit/f753556) Updated arsit and art.

* [4097fb9](https://github.com/sireum/hamr-codegen/commit/4097fb9) Updated art and arsit.

* [af979c6](https://github.com/sireum/hamr-codegen/commit/af979c6) update submodules

* [2770cac](https://github.com/sireum/hamr-codegen/commit/2770cac) update submodules

* [231271d](https://github.com/sireum/hamr-codegen/commit/231271d) update submodules
</details>
<br>
<!-- end 4.20210824.72bece8 -->

<!-- begin 4.20210816.dd5f584 -->
# [4.20210816.dd5f584](https://github.com/sireum/kekinian/releases/tag/4.20210816.dd5f584) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20210816.dd5f584 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [8aefd61](https://github.com/sireum/hamr-codegen/commit/8aefd61) update submodules

* [63e6050](https://github.com/sireum/hamr-codegen/commit/63e6050) update submodules

* [088a718](https://github.com/sireum/hamr-codegen/commit/088a718) update submodules

* [77af1e6](https://github.com/sireum/hamr-codegen/commit/77af1e6) update submodules

* [6daa23b](https://github.com/sireum/hamr-codegen/commit/6daa23b) update submodules

* [a30d968](https://github.com/sireum/hamr-codegen/commit/a30d968) t

* [3d92d7d](https://github.com/sireum/hamr-codegen/commit/3d92d7d) update submodules

* [9ffe3b1](https://github.com/sireum/hamr-codegen/commit/9ffe3b1) t

* [043fda6](https://github.com/sireum/hamr-codegen/commit/043fda6) update arsit

* [dc93cd5](https://github.com/sireum/hamr-codegen/commit/dc93cd5) scheduling tweaks

* [ee0e7b9](https://github.com/sireum/hamr-codegen/commit/ee0e7b9) update arsit

* [98e0807](https://github.com/sireum/hamr-codegen/commit/98e0807) helper methods

* [c193198](https://github.com/sireum/hamr-codegen/commit/c193198) add crlf

* [a18bf68](https://github.com/sireum/hamr-codegen/commit/a18bf68) update submodules

* [8bca1aa](https://github.com/sireum/hamr-codegen/commit/8bca1aa) update arsit

* [140a2d5](https://github.com/sireum/hamr-codegen/commit/140a2d5) update arsit

* [ec10a98](https://github.com/sireum/hamr-codegen/commit/ec10a98) slash transpile

* [e6197fd](https://github.com/sireum/hamr-codegen/commit/e6197fd) revert resource content back to ST

* [5504f8d](https://github.com/sireum/hamr-codegen/commit/5504f8d) update submodules

* [c53df5f](https://github.com/sireum/hamr-codegen/commit/c53df5f) standardize resource creation

* [7eb92f8](https://github.com/sireum/hamr-codegen/commit/7eb92f8) standardize resource creation

* [b3fd638](https://github.com/sireum/hamr-codegen/commit/b3fd638) update submodules

* [dc3e3e4](https://github.com/sireum/hamr-codegen/commit/dc3e3e4) add update site builder

* [60600e9](https://github.com/sireum/hamr-codegen/commit/60600e9) update subdmodules

* [90aa571](https://github.com/sireum/hamr-codegen/commit/90aa571) add proyek ive support

* [648d55f](https://github.com/sireum/hamr-codegen/commit/648d55f) update submodules

* [b81eaa9](https://github.com/sireum/hamr-codegen/commit/b81eaa9) tweak

* [4b0d8d5](https://github.com/sireum/hamr-codegen/commit/4b0d8d5) update submodules

* [c48f5ac](https://github.com/sireum/hamr-codegen/commit/c48f5ac) update submodules

* [3d9054f](https://github.com/sireum/hamr-codegen/commit/3d9054f) update art

* [05b00ec](https://github.com/sireum/hamr-codegen/commit/05b00ec) update submodules

* [54b95cd](https://github.com/sireum/hamr-codegen/commit/54b95cd) update submodules

* [be79e0c](https://github.com/sireum/hamr-codegen/commit/be79e0c) add pacing method

* [ab79ff0](https://github.com/sireum/hamr-codegen/commit/ab79ff0) disallow in/out ports

* [34c6d89](https://github.com/sireum/hamr-codegen/commit/34c6d89) update arsit

* [7534dc5](https://github.com/sireum/hamr-codegen/commit/7534dc5) handle ba/bless unary exp

* [d814181](https://github.com/sireum/hamr-codegen/commit/d814181) Removed dependency on com.sksamuel.diff.

* [82d701b](https://github.com/sireum/hamr-codegen/commit/82d701b) fix copyright (again)
</details>
<br>
<!-- end 4.20210816.dd5f584 -->

<!-- begin 4.20210617.8a885a8 -->
# [4.20210617.8a885a8](https://github.com/sireum/kekinian/releases/tag/4.20210617.8a885a8) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20210617.8a885a8 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [fda4caa](https://github.com/sireum/hamr-codegen/commit/fda4caa) update submodules

* [beb026e](https://github.com/sireum/hamr-codegen/commit/beb026e) fix copyright

* [676df90](https://github.com/sireum/hamr-codegen/commit/676df90) update submodules

* [63b00cb](https://github.com/sireum/hamr-codegen/commit/63b00cb) require cakeml components to be periodic

* [9c35dd0](https://github.com/sireum/hamr-codegen/commit/9c35dd0) Uniformized copyright years.

* [15b741b](https://github.com/sireum/hamr-codegen/commit/15b741b) Cleaned up.

* [5e343a1](https://github.com/sireum/hamr-codegen/commit/5e343a1) update submodules

* [b4ab7ac](https://github.com/sireum/hamr-codegen/commit/b4ab7ac) require cakeml components to be periodic

* [b9fa4f6](https://github.com/sireum/hamr-codegen/commit/b9fa4f6) Uniformized copyright years.

* [ba6887e](https://github.com/sireum/hamr-codegen/commit/ba6887e) Cleaned up.

* [fd7c8d6](https://github.com/sireum/hamr-codegen/commit/fd7c8d6) update submodules

* [fc40e11](https://github.com/sireum/hamr-codegen/commit/fc40e11) Merge branch 'master' of https://github.com/sireum/hamr-codegen

* [e4f57c8](https://github.com/sireum/hamr-codegen/commit/e4f57c8) update act
</details>
<br>
<!-- end 4.20210617.8a885a8 -->

<!-- begin 4.20210528.cf3c649 -->
# [4.20210528.cf3c649](https://github.com/sireum/kekinian/releases/tag/4.20210528.cf3c649) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20210528.cf3c649 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [5d49612](https://github.com/sireum/hamr-codegen/commit/5d49612) update submodules

* [346506c](https://github.com/sireum/hamr-codegen/commit/346506c) update submodules

* [28723a3](https://github.com/sireum/hamr-codegen/commit/28723a3) update submodules

* [54c129a](https://github.com/sireum/hamr-codegen/commit/54c129a) update submodules

* [79894ff](https://github.com/sireum/hamr-codegen/commit/79894ff) tipe fixes

* [39975e6](https://github.com/sireum/hamr-codegen/commit/39975e6) type checking

* [838aa9d](https://github.com/sireum/hamr-codegen/commit/838aa9d) start bts symbol/type resolution

* [40a86da](https://github.com/sireum/hamr-codegen/commit/40a86da) tipe fixes

* [f0f8378](https://github.com/sireum/hamr-codegen/commit/f0f8378) rewrite bts port out assignment expressions

* [38f3b86](https://github.com/sireum/hamr-codegen/commit/38f3b86) update submodules

* [462c3f9](https://github.com/sireum/hamr-codegen/commit/462c3f9) relax sel4 restrictions
</details>
<br>
<!-- end 4.20210528.cf3c649 -->

<!-- begin 4.20210512.a968fb3 -->
# [4.20210512.a968fb3](https://github.com/sireum/kekinian/releases/tag/4.20210512.a968fb3) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20210512.a968fb3 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [8a0e24b](https://github.com/sireum/hamr-codegen/commit/8a0e24b) update submodules

* [78d320f](https://github.com/sireum/hamr-codegen/commit/78d320f) check for Data_Size for unhandled data components (may be extending a base_type)(

* [e627e23](https://github.com/sireum/hamr-codegen/commit/e627e23) update submodules

* [1328a7d](https://github.com/sireum/hamr-codegen/commit/1328a7d) update submodules

* [49c218c](https://github.com/sireum/hamr-codegen/commit/49c218c) tipe fix

* [7b16d2c](https://github.com/sireum/hamr-codegen/commit/7b16d2c) reject models containing vms, wire protocol, cakeml components and platform is sel4_only or tb, move codegen option to common

* [142ce36](https://github.com/sireum/hamr-codegen/commit/142ce36) remove versions.properties

* [96f2a8e](https://github.com/sireum/hamr-codegen/commit/96f2a8e) update submodules

* [72514a8](https://github.com/sireum/hamr-codegen/commit/72514a8) del cli json

* [8a9bd9a](https://github.com/sireum/hamr-codegen/commit/8a9bd9a) update art

* [a0f87b7](https://github.com/sireum/hamr-codegen/commit/a0f87b7) update submodules

* [9557f15](https://github.com/sireum/hamr-codegen/commit/9557f15) update art

* [3d78eaa](https://github.com/sireum/hamr-codegen/commit/3d78eaa) update submodules

* [61a9e21](https://github.com/sireum/hamr-codegen/commit/61a9e21) update submodules

* [bf3828c](https://github.com/sireum/hamr-codegen/commit/bf3828c) update submodules

* [586a893](https://github.com/sireum/hamr-codegen/commit/586a893) update submodules

* [239bed6](https://github.com/sireum/hamr-codegen/commit/239bed6) restore old version of bit size annot check

* [4e84916](https://github.com/sireum/hamr-codegen/commit/4e84916) backoff strict bit size req

* [a19ff2e](https://github.com/sireum/hamr-codegen/commit/a19ff2e) update submodules
</details>
<br>
<!-- end 4.20210512.a968fb3 -->

<!-- begin 4.20210427.9cd2a8a -->
# [4.20210427.9cd2a8a](https://github.com/sireum/kekinian/releases/tag/4.20210427.9cd2a8a) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20210427.9cd2a8a https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [50c08e9](https://github.com/sireum/hamr-codegen/commit/50c08e9) test updates

* [45ca7b9](https://github.com/sireum/hamr-codegen/commit/45ca7b9) fix return val

* [10e01b9](https://github.com/sireum/hamr-codegen/commit/10e01b9) print error message when not verbose

* [22e612d](https://github.com/sireum/hamr-codegen/commit/22e612d) use verbose flag

* [978ac9e](https://github.com/sireum/hamr-codegen/commit/978ac9e) update submodules

* [814c920](https://github.com/sireum/hamr-codegen/commit/814c920) don't handle unbounded base types when using wire protocol

* [e745b10](https://github.com/sireum/hamr-codegen/commit/e745b10) update submdoules

* [ef472ae](https://github.com/sireum/hamr-codegen/commit/ef472ae) update submodules

* [f34859b](https://github.com/sireum/hamr-codegen/commit/f34859b) add bit size to types

* [3b4077c](https://github.com/sireum/hamr-codegen/commit/3b4077c) update plugin build steps

* [2913121](https://github.com/sireum/hamr-codegen/commit/2913121) update submodules

* [c2104b1](https://github.com/sireum/hamr-codegen/commit/c2104b1) add virtual processor symbol

* [90b548a](https://github.com/sireum/hamr-codegen/commit/90b548a) keep only 5 previous plugin releases

* [f18d0b3](https://github.com/sireum/hamr-codegen/commit/f18d0b3) update submodules

* [f11baa8](https://github.com/sireum/hamr-codegen/commit/f11baa8) switch to component_language to identify cakeml components

* [f623d5b](https://github.com/sireum/hamr-codegen/commit/f623d5b) update submodules

* [6c5f45a](https://github.com/sireum/hamr-codegen/commit/6c5f45a) update submodules

* [ff19405](https://github.com/sireum/hamr-codegen/commit/ff19405) update submodules

* [f0cb6e6](https://github.com/sireum/hamr-codegen/commit/f0cb6e6) move bit codec checks to resolver, add cakeml checks to resolver, resolve port connections

* [11ea448](https://github.com/sireum/hamr-codegen/commit/11ea448) update submodules

* [a114718](https://github.com/sireum/hamr-codegen/commit/a114718) update build props

* [4913df9](https://github.com/sireum/hamr-codegen/commit/4913df9) update submodules

* [f9f1efa](https://github.com/sireum/hamr-codegen/commit/f9f1efa) update submodules

* [64f0d3e](https://github.com/sireum/hamr-codegen/commit/64f0d3e) Merge branch 'master' into dev

* [9c7554f](https://github.com/sireum/hamr-codegen/commit/9c7554f) check in test util

* [9f55050](https://github.com/sireum/hamr-codegen/commit/9f55050) Updated act, arsit, and art.

* [16cbf81](https://github.com/sireum/hamr-codegen/commit/16cbf81) Removed -n.
</details>
<br>
<!-- end 4.20210427.9cd2a8a -->

<!-- begin 4.20210411.c273380 -->
# [4.20210411.c273380](https://github.com/sireum/kekinian/releases/tag/4.20210411.c273380) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20210411.c273380 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [9bf099d](https://github.com/sireum/hamr-codegen/commit/9bf099d) Updated act and arsit.

* [4248140](https://github.com/sireum/hamr-codegen/commit/4248140) Added optional usage description in CliOpt.Tool.

* [f88f26a](https://github.com/sireum/hamr-codegen/commit/f88f26a) update build.cmd to use proyek

* [3096997](https://github.com/sireum/hamr-codegen/commit/3096997) update submodules

* [3afd319](https://github.com/sireum/hamr-codegen/commit/3afd319) Updated act, arsit, and art. [skip ci].

* [a46c71c](https://github.com/sireum/hamr-codegen/commit/a46c71c) Updated project.cmd. [skip ci]

* [288bb0a](https://github.com/sireum/hamr-codegen/commit/288bb0a) Updated act, arsit, and art.

* [78bc371](https://github.com/sireum/hamr-codegen/commit/78bc371) Added m2 publish info.

* [261383b](https://github.com/sireum/hamr-codegen/commit/261383b) Updated art, act, and arsit.

* [6bbbd3b](https://github.com/sireum/hamr-codegen/commit/6bbbd3b) Ignored project.json. [skip ci]

* [7f15c23](https://github.com/sireum/hamr-codegen/commit/7f15c23) Updated line separator.

* [339ffb6](https://github.com/sireum/hamr-codegen/commit/339ffb6) Updated act, arsit, and art.

* [627e95c](https://github.com/sireum/hamr-codegen/commit/627e95c) Updated project.cmd.

* [f5bc897](https://github.com/sireum/hamr-codegen/commit/f5bc897) update submodules

* [ff71b12](https://github.com/sireum/hamr-codegen/commit/ff71b12) update submodules

* [e87017b](https://github.com/sireum/hamr-codegen/commit/e87017b) Merge branch 'master' into dev

* [5b54357](https://github.com/sireum/hamr-codegen/commit/5b54357) refine domain scheduling use detection

* [4a17ef2](https://github.com/sireum/hamr-codegen/commit/4a17ef2) Updated project.cmd.

* [40446b6](https://github.com/sireum/hamr-codegen/commit/40446b6) Added project.cmd.

* [0499d3e](https://github.com/sireum/hamr-codegen/commit/0499d3e) Updated art, act, and arsit.

* [11f0a40](https://github.com/sireum/hamr-codegen/commit/11f0a40) Added project.cmd.

* [d2aea55](https://github.com/sireum/hamr-codegen/commit/d2aea55) Added .gitattributes.

* [2ddf880](https://github.com/sireum/hamr-codegen/commit/2ddf880) update build props

* [a51f083](https://github.com/sireum/hamr-codegen/commit/a51f083) api name changes
</details>
<br>
<!-- end 4.20210411.c273380 -->

<!-- begin 4.20210318.5f39324 -->
# [4.20210318.5f39324](https://github.com/sireum/kekinian/releases/tag/4.20210318.5f39324) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20210318.5f39324 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [cfee8cd](https://github.com/sireum/hamr-codegen/commit/cfee8cd) update submodules

* [88f4298](https://github.com/sireum/hamr-codegen/commit/88f4298) update arsit

* [5bff736](https://github.com/sireum/hamr-codegen/commit/5bff736) write out arsit resources when transpiler not used

* [30fc314](https://github.com/sireum/hamr-codegen/commit/30fc314) update submodules
</details>
<br>
<!-- end 4.20210318.5f39324 -->

<!-- begin 4.20210301.ba1a6ba -->
# [4.20210301.ba1a6ba](https://github.com/sireum/kekinian/releases/tag/4.20210301.ba1a6ba) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20210301.ba1a6ba https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [fce64fe](https://github.com/sireum/hamr-codegen/commit/fce64fe) update submodules

* [597a3de](https://github.com/sireum/hamr-codegen/commit/597a3de) update cli

* [8faf001](https://github.com/sireum/hamr-codegen/commit/8faf001) update submodules

* [56f4c4a](https://github.com/sireum/hamr-codegen/commit/56f4c4a) update submodules

* [f7f7e5c](https://github.com/sireum/hamr-codegen/commit/f7f7e5c) fix c aux code dirs option
</details>
<br>
<!-- end 4.20210301.ba1a6ba -->

<!-- begin 4.20210223.a67b618 -->
# [4.20210223.a67b618](https://github.com/sireum/kekinian/releases/tag/4.20210223.a67b618) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20210223.a67b618 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [202c153](https://github.com/sireum/hamr-codegen/commit/202c153) Updated act.
</details>
<br>
<!-- end 4.20210223.a67b618 -->

<!-- begin 4.20210208.5e0cfa7 -->
# [4.20210208.5e0cfa7](https://github.com/sireum/kekinian/releases/tag/4.20210208.5e0cfa7) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20210208.5e0cfa7 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [0ca75a2](https://github.com/sireum/hamr-codegen/commit/0ca75a2) update submodules

* [913bb33](https://github.com/sireum/hamr-codegen/commit/913bb33) update submodules

* [581710a](https://github.com/sireum/hamr-codegen/commit/581710a) add aadl id

* [fba3d1c](https://github.com/sireum/hamr-codegen/commit/fba3d1c) update submodules

* [9613bd4](https://github.com/sireum/hamr-codegen/commit/9613bd4) update submodules

* [004083b](https://github.com/sireum/hamr-codegen/commit/004083b) update submodules

* [7f0217a](https://github.com/sireum/hamr-codegen/commit/7f0217a) add bts generator
</details>
<br>
<!-- end 4.20210208.5e0cfa7 -->

<!-- begin 4.20210120.9bbeb24 -->
# [4.20210120.9bbeb24](https://github.com/sireum/kekinian/releases/tag/4.20210120.9bbeb24) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20210120.9bbeb24 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [6d613ed](https://github.com/sireum/hamr-codegen/commit/6d613ed) update submodules

* [92ac71c](https://github.com/sireum/hamr-codegen/commit/92ac71c) update submodules

* [b610522](https://github.com/sireum/hamr-codegen/commit/b610522) update submodules

* [ba6e762](https://github.com/sireum/hamr-codegen/commit/ba6e762) update dir location

* [d48a74a](https://github.com/sireum/hamr-codegen/commit/d48a74a) update submodules

* [832ca6c](https://github.com/sireum/hamr-codegen/commit/832ca6c) add feature group ids

* [b102db4](https://github.com/sireum/hamr-codegen/commit/b102db4) remove feature group disambiguator

* [4e6096b](https://github.com/sireum/hamr-codegen/commit/4e6096b) update submodules

* [614d346](https://github.com/sireum/hamr-codegen/commit/614d346) switch back to main update site

* [2ad2965](https://github.com/sireum/hamr-codegen/commit/2ad2965) update submodules

* [ae8bb6f](https://github.com/sireum/hamr-codegen/commit/ae8bb6f) update submodules

* [8ffde7c](https://github.com/sireum/hamr-codegen/commit/8ffde7c) update submodules

* [3898d23](https://github.com/sireum/hamr-codegen/commit/3898d23) update submodules

* [9900ff5](https://github.com/sireum/hamr-codegen/commit/9900ff5) update submodules

* [7146adc](https://github.com/sireum/hamr-codegen/commit/7146adc) use sergen friendly type name
</details>
<br>
<!-- end 4.20210120.9bbeb24 -->

<!-- begin 4.20201221.b159c6f -->
# [4.20201221.b159c6f](https://github.com/sireum/kekinian/releases/tag/4.20201221.b159c6f) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20201221.b159c6f https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [939cca7](https://github.com/sireum/hamr-codegen/commit/939cca7) update submodules

* [0a5c832](https://github.com/sireum/hamr-codegen/commit/0a5c832) update submodules

* [4b3692d](https://github.com/sireum/hamr-codegen/commit/4b3692d) update submodules

* [bb7710b](https://github.com/sireum/hamr-codegen/commit/bb7710b) merge dev

* [53540e6](https://github.com/sireum/hamr-codegen/commit/53540e6) update submodules

* [35d7050](https://github.com/sireum/hamr-codegen/commit/35d7050) update submodules

* [2907889](https://github.com/sireum/hamr-codegen/commit/2907889) update submodules

* [19a3d49](https://github.com/sireum/hamr-codegen/commit/19a3d49) update submodules

* [426a116](https://github.com/sireum/hamr-codegen/commit/426a116) c bit-codec helper api

* [a5d290a](https://github.com/sireum/hamr-codegen/commit/a5d290a) update submodules

* [f5aab84](https://github.com/sireum/hamr-codegen/commit/f5aab84) update submodules

* [de181c5](https://github.com/sireum/hamr-codegen/commit/de181c5) update submodules

* [d39303d](https://github.com/sireum/hamr-codegen/commit/d39303d) reporter fix
</details>
<br>
<!-- end 4.20201221.b159c6f -->

<!-- begin 4.20201120.058f5f5 -->
# [4.20201120.058f5f5](https://github.com/sireum/kekinian/releases/tag/4.20201120.058f5f5) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20201120.058f5f5 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [e3f23ca](https://github.com/sireum/hamr-codegen/commit/e3f23ca) Updated arsit.

* [5ef626b](https://github.com/sireum/hamr-codegen/commit/5ef626b) Updated CI configs.

* [f80bb2e](https://github.com/sireum/hamr-codegen/commit/f80bb2e) Update main.yml
</details>
<br>
<!-- end 4.20201120.058f5f5 -->

<!-- begin 4.20201116.092a7d9 -->
# [4.20201116.092a7d9](https://github.com/sireum/kekinian/releases/tag/4.20201116.092a7d9) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20201116.092a7d9 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [ffd6ffd](https://github.com/sireum/hamr-codegen/commit/ffd6ffd) Updated arsit.

* [4c44151](https://github.com/sireum/hamr-codegen/commit/4c44151) Adapted to Os.Proc changes.

* [e001da7](https://github.com/sireum/hamr-codegen/commit/e001da7) update submodules

* [da12cbd](https://github.com/sireum/hamr-codegen/commit/da12cbd) update submodules

* [65972d0](https://github.com/sireum/hamr-codegen/commit/65972d0) move testos to common
</details>
<br>
<!-- end 4.20201116.092a7d9 -->

<!-- begin 4.20201109.deb4e5d -->
# [4.20201109.deb4e5d](https://github.com/sireum/kekinian/releases/tag/4.20201109.deb4e5d) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20201109.deb4e5d https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [e557518](https://github.com/sireum/hamr-codegen/commit/e557518) add testApi name

* [392bd2f](https://github.com/sireum/hamr-codegen/commit/392bd2f) update submodules

* [5cdb8b5](https://github.com/sireum/hamr-codegen/commit/5cdb8b5) update submodules

* [9f25d71](https://github.com/sireum/hamr-codegen/commit/9f25d71) move transformers to common

* [e9fc8b7](https://github.com/sireum/hamr-codegen/commit/e9fc8b7) update submodules

* [29af596](https://github.com/sireum/hamr-codegen/commit/29af596) update submodules

* [2b29a98](https://github.com/sireum/hamr-codegen/commit/2b29a98) update submodules

* [b3097dd](https://github.com/sireum/hamr-codegen/commit/b3097dd) update submodules

* [68dd86b](https://github.com/sireum/hamr-codegen/commit/68dd86b) update submodules

* [e14a116](https://github.com/sireum/hamr-codegen/commit/e14a116) update submodules

* [22b1c44](https://github.com/sireum/hamr-codegen/commit/22b1c44) remove printlns

* [d615108](https://github.com/sireum/hamr-codegen/commit/d615108) add pca-pump test case
</details>
<br>
<!-- end 4.20201109.deb4e5d -->

<!-- begin 4.20201009.ec05fb7 -->
# [4.20201009.ec05fb7](https://github.com/sireum/kekinian/releases/tag/4.20201009.ec05fb7) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20201009.ec05fb7 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [3b80f21](https://github.com/sireum/hamr-codegen/commit/3b80f21) update submodules

* [48e816c](https://github.com/sireum/hamr-codegen/commit/48e816c) remove space

* [bb2c988](https://github.com/sireum/hamr-codegen/commit/bb2c988) tipe fix, update tests

* [fd3d512](https://github.com/sireum/hamr-codegen/commit/fd3d512) Revert "move resources to resolve compilation issue"

* [8d6add7](https://github.com/sireum/hamr-codegen/commit/8d6add7) move resources to resolve compilation issue

* [719251b](https://github.com/sireum/hamr-codegen/commit/719251b) update submodules

* [9af2fcc](https://github.com/sireum/hamr-codegen/commit/9af2fcc) update submodules

* [11f2f74](https://github.com/sireum/hamr-codegen/commit/11f2f74) rename resource

* [07c822e](https://github.com/sireum/hamr-codegen/commit/07c822e) update submodules

* [ccf7a0a](https://github.com/sireum/hamr-codegen/commit/ccf7a0a) singleton

* [7e90c06](https://github.com/sireum/hamr-codegen/commit/7e90c06) update submodules

* [517d2f6](https://github.com/sireum/hamr-codegen/commit/517d2f6) update submodules

* [c2a71f5](https://github.com/sireum/hamr-codegen/commit/c2a71f5) update submodules

* [55f0f3c](https://github.com/sireum/hamr-codegen/commit/55f0f3c) point to 2.13 update site
</details>
<br>
<!-- end 4.20201009.ec05fb7 -->

<!-- begin 4.20200915.72510af -->
# [4.20200915.72510af](https://github.com/sireum/kekinian/releases/tag/4.20200915.72510af) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20200915.72510af https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [08491d7](https://github.com/sireum/hamr-codegen/commit/08491d7) scala fix

* [9fa1e52](https://github.com/sireum/hamr-codegen/commit/9fa1e52) update arsit

* [d62848d](https://github.com/sireum/hamr-codegen/commit/d62848d) Merge branch 'master' into dev

* [b745159](https://github.com/sireum/hamr-codegen/commit/b745159) update submodules
</details>
<br>
<!-- end 4.20200915.72510af -->

<!-- begin 4.20200902.3184e0c -->
# [4.20200902.3184e0c](https://github.com/sireum/kekinian/releases/tag/4.20200902.3184e0c) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20200902.3184e0c https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [f0e4ad0](https://github.com/sireum/hamr-codegen/commit/f0e4ad0) update submodules

* [b50ab45](https://github.com/sireum/hamr-codegen/commit/b50ab45) Updated submodules.

* [974aa9f](https://github.com/sireum/hamr-codegen/commit/974aa9f) Updated act, arsit, and art.

* [3d2592e](https://github.com/sireum/hamr-codegen/commit/3d2592e) Removed obsolete Slang Runner -s option.
</details>
<br>
<!-- end 4.20200902.3184e0c -->

<!-- begin 4.20200829.aeb1500 -->
# [4.20200829.aeb1500](https://github.com/sireum/kekinian/releases/tag/4.20200829.aeb1500) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20200829.aeb1500 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [29a2a56](https://github.com/sireum/hamr-codegen/commit/29a2a56) Updated art.

* [7a312ef](https://github.com/sireum/hamr-codegen/commit/7a312ef) update submodules

* [e15e463](https://github.com/sireum/hamr-codegen/commit/e15e463) update submodules

* [f142e24](https://github.com/sireum/hamr-codegen/commit/f142e24) Update README.md

* [2de66ad](https://github.com/sireum/hamr-codegen/commit/2de66ad) Update main.yml

* [a5a36b0](https://github.com/sireum/hamr-codegen/commit/a5a36b0) update submodules

* [1d328ce](https://github.com/sireum/hamr-codegen/commit/1d328ce) update submodules

* [63f767f](https://github.com/sireum/hamr-codegen/commit/63f767f) path util

* [047e69d](https://github.com/sireum/hamr-codegen/commit/047e69d) full hash

* [6642c2b](https://github.com/sireum/hamr-codegen/commit/6642c2b) test util

* [4482e1b](https://github.com/sireum/hamr-codegen/commit/4482e1b) tipe fix

* [9ff832f](https://github.com/sireum/hamr-codegen/commit/9ff832f) write contents when transpiling

* [cd3619b](https://github.com/sireum/hamr-codegen/commit/cd3619b) update submodules

* [399e413](https://github.com/sireum/hamr-codegen/commit/399e413) clean subprojects

* [1ae7dbd](https://github.com/sireum/hamr-codegen/commit/1ae7dbd) update submodules

* [2f76c11](https://github.com/sireum/hamr-codegen/commit/2f76c11) move resource

* [6d66fa6](https://github.com/sireum/hamr-codegen/commit/6d66fa6) update submodules

* [30024d5](https://github.com/sireum/hamr-codegen/commit/30024d5) Update README.md

* [95216d2](https://github.com/sireum/hamr-codegen/commit/95216d2) Update main.yml

* [a6fe3d3](https://github.com/sireum/hamr-codegen/commit/a6fe3d3) Update main.yml

* [25b5de2](https://github.com/sireum/hamr-codegen/commit/25b5de2) update submodules

* [569f99a](https://github.com/sireum/hamr-codegen/commit/569f99a) cleanup

* [0259aa4](https://github.com/sireum/hamr-codegen/commit/0259aa4) update submodules

* [2c47205](https://github.com/sireum/hamr-codegen/commit/2c47205) update submodules

* [3e4ac6e](https://github.com/sireum/hamr-codegen/commit/3e4ac6e) update submodules

* [c5ad267](https://github.com/sireum/hamr-codegen/commit/c5ad267) update submodules

* [c12266f](https://github.com/sireum/hamr-codegen/commit/c12266f) udpate submodules

* [87e1d0b](https://github.com/sireum/hamr-codegen/commit/87e1d0b) update submodules

* [2dd40c7](https://github.com/sireum/hamr-codegen/commit/2dd40c7) remove dev

* [1078b18](https://github.com/sireum/hamr-codegen/commit/1078b18) Update README.md

* [9025430](https://github.com/sireum/hamr-codegen/commit/9025430) Create README.md

* [4458ccf](https://github.com/sireum/hamr-codegen/commit/4458ccf) Update main.yml

* [5d6e5f7](https://github.com/sireum/hamr-codegen/commit/5d6e5f7) Create main.yml

* [e322454](https://github.com/sireum/hamr-codegen/commit/e322454) cleanup

* [9df8574](https://github.com/sireum/hamr-codegen/commit/9df8574) cleanup

* [41c578b](https://github.com/sireum/hamr-codegen/commit/41c578b) cleanup

* [76cc4e8](https://github.com/sireum/hamr-codegen/commit/76cc4e8) update submodules

* [55d9186](https://github.com/sireum/hamr-codegen/commit/55d9186) update submodules

* [b0a5b72](https://github.com/sireum/hamr-codegen/commit/b0a5b72) update submodules

* [d661ec9](https://github.com/sireum/hamr-codegen/commit/d661ec9) update act

* [79adbb2](https://github.com/sireum/hamr-codegen/commit/79adbb2) change cli desc

* [4349e93](https://github.com/sireum/hamr-codegen/commit/4349e93) Merge branch 'dev'

* [55659c6](https://github.com/sireum/hamr-codegen/commit/55659c6) update submodules

* [7ae9900](https://github.com/sireum/hamr-codegen/commit/7ae9900) update submodules

* [dfd91d9](https://github.com/sireum/hamr-codegen/commit/dfd91d9) update submodules

* [fc4edba](https://github.com/sireum/hamr-codegen/commit/fc4edba) t

* [d73a20f](https://github.com/sireum/hamr-codegen/commit/d73a20f) t

* [5b90455](https://github.com/sireum/hamr-codegen/commit/5b90455) add experimental options

* [f1d253a](https://github.com/sireum/hamr-codegen/commit/f1d253a) update submodules

* [96ac594](https://github.com/sireum/hamr-codegen/commit/96ac594) Merge branch 'dev'

* [a02dbf5](https://github.com/sireum/hamr-codegen/commit/a02dbf5) update submodules

* [1f1c450](https://github.com/sireum/hamr-codegen/commit/1f1c450) Merge branch 'dev'

* [6d7ad88](https://github.com/sireum/hamr-codegen/commit/6d7ad88) update submodules

* [f136e7c](https://github.com/sireum/hamr-codegen/commit/f136e7c) Merge branch 'dev'

* [b0bfa4c](https://github.com/sireum/hamr-codegen/commit/b0bfa4c) update submodules

* [81c2dab](https://github.com/sireum/hamr-codegen/commit/81c2dab) update submdoules

* [c62d228](https://github.com/sireum/hamr-codegen/commit/c62d228) update submodules

* [02d8a6b](https://github.com/sireum/hamr-codegen/commit/02d8a6b) update act

* [e79c9be](https://github.com/sireum/hamr-codegen/commit/e79c9be) add cakeml detection

* [f7094f6](https://github.com/sireum/hamr-codegen/commit/f7094f6) Merge branch 'dev'

* [b4dee0d](https://github.com/sireum/hamr-codegen/commit/b4dee0d) update submodules

* [1b144ed](https://github.com/sireum/hamr-codegen/commit/1b144ed) Merge branch 'dev'

* [db02b59](https://github.com/sireum/hamr-codegen/commit/db02b59) ffi fixes

* [60576d5](https://github.com/sireum/hamr-codegen/commit/60576d5) Merge branch 'dev'

* [896340e](https://github.com/sireum/hamr-codegen/commit/896340e) update submodules

* [e72afe8](https://github.com/sireum/hamr-codegen/commit/e72afe8) update submodules

* [f65b875](https://github.com/sireum/hamr-codegen/commit/f65b875) update submodules

* [bada908](https://github.com/sireum/hamr-codegen/commit/bada908) correct macro usage

* [d5a3aab](https://github.com/sireum/hamr-codegen/commit/d5a3aab) update arsit

* [e5b3132](https://github.com/sireum/hamr-codegen/commit/e5b3132) update arsit

* [3dc7516](https://github.com/sireum/hamr-codegen/commit/3dc7516) update submodules

* [99859df](https://github.com/sireum/hamr-codegen/commit/99859df) add cakeml ffis

* [b58d923](https://github.com/sireum/hamr-codegen/commit/b58d923) update submodules

* [ffa213b](https://github.com/sireum/hamr-codegen/commit/ffa213b) update submodules

* [6d8b70b](https://github.com/sireum/hamr-codegen/commit/6d8b70b) update submodules
</details>
<br>
<!-- end 4.20200829.aeb1500 -->

<!-- begin 4.20200614.8787cf0 -->
# [4.20200614.8787cf0](https://github.com/sireum/kekinian/releases/tag/4.20200614.8787cf0) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20200614.8787cf0 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [935e92e](https://github.com/sireum/hamr-codegen/commit/935e92e) update submodules

* [62684e9](https://github.com/sireum/hamr-codegen/commit/62684e9) update submodules

* [0e5d821](https://github.com/sireum/hamr-codegen/commit/0e5d821) t

* [1f2190f](https://github.com/sireum/hamr-codegen/commit/1f2190f) t

* [7193448](https://github.com/sireum/hamr-codegen/commit/7193448) update submodules

* [d23efb0](https://github.com/sireum/hamr-codegen/commit/d23efb0) remove message queue

* [e216b86](https://github.com/sireum/hamr-codegen/commit/e216b86) update submodules

* [bfa1057](https://github.com/sireum/hamr-codegen/commit/bfa1057) update submodules

* [52609a1](https://github.com/sireum/hamr-codegen/commit/52609a1) add vm support

* [b23ef20](https://github.com/sireum/hamr-codegen/commit/b23ef20) t

* [d17cfd5](https://github.com/sireum/hamr-codegen/commit/d17cfd5) update submodules

* [d6024e3](https://github.com/sireum/hamr-codegen/commit/d6024e3) update submodules

* [334662c](https://github.com/sireum/hamr-codegen/commit/334662c) update submodules

* [7acea4d](https://github.com/sireum/hamr-codegen/commit/7acea4d) update submodules

* [87f4075](https://github.com/sireum/hamr-codegen/commit/87f4075) update submodules

* [3f63da2](https://github.com/sireum/hamr-codegen/commit/3f63da2) update build.properties

* [ac7c535](https://github.com/sireum/hamr-codegen/commit/ac7c535) add common object - byte arrays

* [cbb5206](https://github.com/sireum/hamr-codegen/commit/cbb5206) location change

* [febe2d4](https://github.com/sireum/hamr-codegen/commit/febe2d4) update submodules

* [1b988b5](https://github.com/sireum/hamr-codegen/commit/1b988b5) update act

* [32f594b](https://github.com/sireum/hamr-codegen/commit/32f594b) update submodules

* [9ae2714](https://github.com/sireum/hamr-codegen/commit/9ae2714) update submodules

* [a0c9c33](https://github.com/sireum/hamr-codegen/commit/a0c9c33) update submodules

* [9acae0b](https://github.com/sireum/hamr-codegen/commit/9acae0b) update submodules

* [76c3599](https://github.com/sireum/hamr-codegen/commit/76c3599) update arsit

* [42fb015](https://github.com/sireum/hamr-codegen/commit/42fb015) update submodules

* [3a21919](https://github.com/sireum/hamr-codegen/commit/3a21919) update submodules

* [5bc43f5](https://github.com/sireum/hamr-codegen/commit/5bc43f5) update submodules

* [7a1c15d](https://github.com/sireum/hamr-codegen/commit/7a1c15d) update submodules

* [7c26017](https://github.com/sireum/hamr-codegen/commit/7c26017) update submodules

* [22063c9](https://github.com/sireum/hamr-codegen/commit/22063c9) update submodules

* [6bf9ae6](https://github.com/sireum/hamr-codegen/commit/6bf9ae6) x

* [33a6d51](https://github.com/sireum/hamr-codegen/commit/33a6d51) x

* [1785adc](https://github.com/sireum/hamr-codegen/commit/1785adc) update submodules

* [d76a182](https://github.com/sireum/hamr-codegen/commit/d76a182) update tests

* [951deca](https://github.com/sireum/hamr-codegen/commit/951deca) update submodules

* [431e895](https://github.com/sireum/hamr-codegen/commit/431e895) x

* [204c054](https://github.com/sireum/hamr-codegen/commit/204c054) update submodules

* [5057ace](https://github.com/sireum/hamr-codegen/commit/5057ace) use slang run

* [1e4953d](https://github.com/sireum/hamr-codegen/commit/1e4953d) update runtime

* [86e1176](https://github.com/sireum/hamr-codegen/commit/86e1176) update submodules

* [12eac33](https://github.com/sireum/hamr-codegen/commit/12eac33) update submodules

* [b022c8d](https://github.com/sireum/hamr-codegen/commit/b022c8d) props from file

* [801f3b8](https://github.com/sireum/hamr-codegen/commit/801f3b8) update submodules

* [e8d1646](https://github.com/sireum/hamr-codegen/commit/e8d1646) add art as submodule

* [6beca8b](https://github.com/sireum/hamr-codegen/commit/6beca8b) add mill

* [e9d49ca](https://github.com/sireum/hamr-codegen/commit/e9d49ca) update submodules

* [c891881](https://github.com/sireum/hamr-codegen/commit/c891881) update submodules

* [0a95e36](https://github.com/sireum/hamr-codegen/commit/0a95e36) update submodules, add bin dir

* [52b890a](https://github.com/sireum/hamr-codegen/commit/52b890a) slash script
</details>
<br>
<!-- end 4.20200614.8787cf0 -->

<!-- begin 4.20200214.5d56812 -->
# [4.20200214.5d56812](https://github.com/sireum/kekinian/releases/tag/4.20200214.5d56812) 

<details><summary>How to build</summary>

```
git clone --rec --depth 1 --branch 4.20200214.5d56812 https://github.com/sireum/kekinian.git
cd kekinian
./bin/build.cmd
```

</details>

<details><summary>Commits</summary>

* [60d36de](https://github.com/sireum/hamr-codegen/commit/60d36de) update submodules

* [a9e444c](https://github.com/sireum/hamr-codegen/commit/a9e444c) update submodules

* [5f84ed1](https://github.com/sireum/hamr-codegen/commit/5f84ed1) update submodules

* [2aa4f7b](https://github.com/sireum/hamr-codegen/commit/2aa4f7b) update submodules

* [2e3de08](https://github.com/sireum/hamr-codegen/commit/2e3de08) update tests

* [821d64f](https://github.com/sireum/hamr-codegen/commit/821d64f) update submodules

* [a3dbd03](https://github.com/sireum/hamr-codegen/commit/a3dbd03) Updated act.

* [992a7a8](https://github.com/sireum/hamr-codegen/commit/992a7a8) update tests

* [6b455ff](https://github.com/sireum/hamr-codegen/commit/6b455ff) update sumodules

* [cd3805f](https://github.com/sireum/hamr-codegen/commit/cd3805f) Build module tweak.

* [2c804e0](https://github.com/sireum/hamr-codegen/commit/2c804e0) Updated publish module names.

* [47bdaab](https://github.com/sireum/hamr-codegen/commit/47bdaab) update submodules

* [abb7d99](https://github.com/sireum/hamr-codegen/commit/abb7d99) model cleanup

* [640cf6c](https://github.com/sireum/hamr-codegen/commit/640cf6c) update tests

* [545e889](https://github.com/sireum/hamr-codegen/commit/545e889) update submodules

* [996248d](https://github.com/sireum/hamr-codegen/commit/996248d) update submodules

* [2490601](https://github.com/sireum/hamr-codegen/commit/2490601) update expected

* [3beb0ca](https://github.com/sireum/hamr-codegen/commit/3beb0ca) update submodules

* [b7e121a](https://github.com/sireum/hamr-codegen/commit/b7e121a) update expected

* [67d35fa](https://github.com/sireum/hamr-codegen/commit/67d35fa) update tests

* [82b12ab](https://github.com/sireum/hamr-codegen/commit/82b12ab) update act

* [6718489](https://github.com/sireum/hamr-codegen/commit/6718489) support programming prop

* [e7178aa](https://github.com/sireum/hamr-codegen/commit/e7178aa) add act/arsit as submods

* [733cdca](https://github.com/sireum/hamr-codegen/commit/733cdca) update test submodule

* [29ecdd6](https://github.com/sireum/hamr-codegen/commit/29ecdd6) initial
</details>
<br>
<!-- end 4.20200214.5d56812 -->
