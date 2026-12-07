# ROS 2 Python Nodes: Incorporating Cat's Pull Requests

**Status:** design accepted 2026-12-01, after two Codex review rounds the same day (briefs,
reviews and transcripts kept outside the repository). The five design decisions at the end are
settled; a few runtime choices are deliberately left to the milestones that need them (listed at
the end of "Semantics to define"). Records what the open pull requests contain, how master has
moved since they were written, the defects found in the generated Python, and the way to bring
the work in. Milestones 1 to 7 are implemented and on master (2026-12-07); follow-ups are in
doc/TODO.md.

## Goal

Make `--ros2-nodes-language Python` generate a working ROS 2 Python node package, built on the
generator Cat (GitHub `CatLiSantos`) wrote, so that a model can be realized with `rclpy` nodes
that keep the C++ nodes' component contract: the same base/user/runner arrangement, the same lax
and strict dispatch semantics, the same topics, and the same launch, interfaces, readme and
Makefile around them. Where the C++ contract is itself incomplete (see "Semantics to define"),
the Python work defines the behavior explicitly rather than copying the gap.

## Background

### The pull requests

| PR | Branch | Size | Commits | State |
|---|---|---|---|---|
| [sireum/hamr-codegen#5](https://github.com/sireum/hamr-codegen/pull/5) | `cat` → `master` | +1760 −921, 7 files (including a stray `.DS_Store` and a test-submodule pointer) | 18 | open; GitHub shows no reviews |
| [sireum/hamr-codegen-test#2](https://github.com/sireum/hamr-codegen-test/pull/2) | `cat` → `master` | +21758 −4, 604 files | 11 | open; GitHub shows no reviews |

The commits were rebased on 2025-07-24/25 (committer dates); their author dates span
2024-11-07 to 2025-07-25 for codegen and 2025-02-27 to 2025-07-25 for the tests. Both branch from
master as of 2025-07-21 (codegen `8961e7bf`, test `b4d7d40c`). Cat's earlier codegen PR #3,
merged in January 2025, created `GeneratorPy` and its runner/user split.

The codegen PR:

- **`GeneratorPy.scala`** (+1290 −443) completes the Python node generator that master carries
  but never calls. It emits an `ament_python` package per model: `setup.py`, `setup.cfg`,
  `package.xml` (with a preserved-additions region), the `resource/` index file, `__init__.py`
  files, the standard ament lint tests (`test_copyright.py`, `test_flake8.py`, and a
  misspelled `test_prep257.py`), and per thread a base class (`base_code/<node>_base_src.py`), a
  runner (`base_code/<node>_runner.py`) and a user subclass (`user_code/<node>_src.py`), plus an
  `enum_converter.py` when the model has enums. It covers strict and lax modes, sporadic and
  periodic dispatch, data/event/event-data ports, user-supplied initial values for data inputs,
  message printing, and example publishers in the user stubs. It returns four-field
  `(path, body, overwrite, markers)` tuples, but against the 2025 `Marker` class and overwrite
  conventions (see "Porting work").
- **`GeneratorLaunch.scala`** (new, 327 lines) and **`GeneratorInterfaces.scala`** (new, 136
  lines) move the launch and interfaces packages out of `Generator.scala` (−473) and parameterize
  them by node language, so package names follow it (`<model>_py_pkg_bringup`,
  `<model>_py_pkg_interfaces`).
- **`Ros2Codegen.scala`** (+6 −4) dispatches `Python` to `GeneratorPy.genPyNodePkg` and uses the
  two new generators.

The test PR adds 14 cases to `Ros2Tests` -- building_control_gen_mixed, isolette,
datatype-examples and fan_in_fan_out, each lax and strict; all but datatype-examples also with
inverted topics -- and their expected trees under `resources/expected/ros2/python-*/`. They are
not exact twins of the C++ cases: the Python datatype cases use the
`CodeGenTest_Base/datatype-examples` model, which comments out the multidimensional-array ports
and connections, where the C++ cases use `Ros2/datatype-examples`.

The Python package follows the C++ arrangement conceptually (base, runner and user per node;
shared enum converter), not file for file:

```
src/<model>_py_pkg/<model>_py_pkg/base_code/{<node>_base_src.py, <node>_runner.py, enum_converter.py}
src/<model>_py_pkg/<model>_py_pkg/user_code/<node>_src.py
src/<model>_py_pkg/{package.xml, setup.py, setup.cfg, resource/, test/}
src/<model>_py_pkg_bringup/{CMakeLists.txt, package.xml, launch/*.launch.py}
src/<model>_py_pkg_interfaces/{CMakeLists.txt, package.xml, msg/*.msg}
```

### Master today

`Ros2Codegen` reports "ROS2 Python node generation is not yet supported; use
--ros2-nodes-language Cpp" for Python. It does not return early: the launch, interfaces, readme
and Makefile resources are still assembled after the language switch. Neither Python node
implementation is called, and micro-ROS node generation currently sits inside the `Cpp` branch,
so a Python model would also lose its micro-ROS threads. The comment there gives the reasons the
existing code cannot simply be wired up: master's copy of `GeneratorPy` returns `(path, body)`
pairs and predates micro-ROS threads, platform-provided components, `Ros_Namespace` and
`Ros_Topic_Name`.

Master has moved a long way since 2025-07-21: 463 codegen commits, 21 of them touching `ros2/`,
and `Generator.scala` grew from 2,841 to 6,883 lines. The changes that matter here:

| Master change | Commit(s) | Effect on the PR |
|---|---|---|
| Launch package emits **both** XML and Python launch files for every model, including nested-system launch files; `ros2LaunchLanguage` is ignored and expected to be dropped | `0aef7c20`, `cae980d4` | Supersedes `GeneratorLaunch`; Cat's tests set `ros2LaunchLanguage = Python` |
| One `.msg` per ROS 2 datatype, not per AADL alias; only types the model touches | `119313ef`, `1e444a02` | Supersedes `GeneratorInterfaces` |
| Platform-provided components (stock executables) and platform-provided types (e.g. `geometry_msgs`) | `ffc544bc` | Python must skip platform-provided threads and import native types |
| Model-carried naming: `Ros_Namespace`, `Ros_Topic_Name`, `Ros_Node_Kind`; resolved topic bindings with peer namespace expansion | `ffc544bc`, `9114acd6` | Python must use master's resolved bindings, not rebuild names |
| micro-ROS nodes alongside ROS 2 nodes; micro-ROS agent in the launch file | `7fe98614`, `82b20a66` … | A Python model may still contain micro-ROS threads |
| Reserved `rosout` port: an out `rosout` is realized by rcl logging (no publisher, no `put_`), an in `rosout` binds to `/rosout`, and its handler must not log | `82b20a66` and later; `RosUtil.isInfrastructureRealized`, `Generator.generatedPorts` | Without these rules a Python logger node would feed on its own log records |
| Event-port queue handling: `9de8a75b` added it (including micro-ROS ring buffers); the current contract realizes depth one on both backends and `RosLinter.checkQueueSize` rejects larger `Queue_Size` on incoming event and event-data ports | `9de8a75b`, `cb5fdc8d` | Python's depth-one queues already match; the linter rejection must keep applying |
| Strict mode splits the node mutex into a state lock and a dispatch lock | `4c722033` | Python holds one lock around user code |
| Nanosecond timer periods from `periodPs` via `RosUtil.periodNs`, on a steady clock (`create_wall_timer`) | `c9efe30a` | Python computes seconds with integer division on a removed field |
| `LOG_*` logging, `MESSAGE_TO_STRING` printers, readme and Makefile with launch targets | `82b20a66`, `2c5265b1`, `cae980d4` | Python package needs matching readme/Makefile entries |
| Topic-graph consistency check before generating | `validateTopicConsistency` | Language-neutral; already applies |

## What to keep, what is superseded

**Keep, as contribution material:** `GeneratorPy` -- its package scaffolding, base/user/runner
structure, port and mode coverage, and user stubs. The dispatch machinery inside it is to be
redesigned deliberately (see "Python runtime correctness"), not carried over as is. Also keep the
14 test cases as the starting list.

**Superseded:** `GeneratorLaunch` and `GeneratorInterfaces`, and the extraction of their code
from `Generator.scala`. Master's `genLaunchPkg` and `genInterfacesPkg` cover more (platform-provided
components, micro-ROS, nested systems, both launch formats, per-datatype messages). What survives
of them is the one idea master lacks: when the nodes are Python, the launch package has to name
the Python package and its executables. That becomes a node-language parameter on master's
generators, not a second copy of them. The PR's expected trees are superseded too; they encode
July 2025 output.

## Porting work

The PR's `GeneratorPy` calls nothing in `Generator` or `RosUtil`; it has its own naming helpers.
Removed signatures are therefore not the main compilation problem; duplicated naming logic is the
main integration problem. The concrete work:

- **Datatypes.** Change `Map[AadlType, (String, ISZ[String])]` to master's
  `Map[AadlType, Ros2Datatype]`, including enum inspection and native-package handling.
- **Periods.** `component.period` no longer exists; use `periodPs` through `RosUtil.periodNs`.
- **Resource contract.** Master's `Marker` is a trait (`BlockMarker`), not the constructor the PR
  calls. Master treats non-empty markers as inverted preservation, which requires
  `overwrite = T`; the PR's `package.xml` returns `overwrite = F` with markers. Generated-file
  comments must pass `ResourceUtil`'s consistency checks, including in files without markers.
  Whole user files stay `overwrite = F`; the "additions preserved" comments printed in them are not
  registered markers.
- **Naming and topics.** Take each port's topics from `Generator.subscriptionTopicNames` and
  `Generator.publisherTopicNames`, not from the populated `topicBindings` map alone: they are
  master's resolver (including peer namespace expansion, which `RosUtil` alone does not cover) and
  they also enforce the `/rosout` binding. Take ports from `Generator.generatedPorts`, and reuse
  master's namespace handling and native dependency discovery.
- **Python type names.** C++ qualifies every message type by namespace; Python imports simple
  names (`from pkg.msg import Name`). Choose import aliases so that equal message names from
  different packages (a generated type and a platform-provided one, or two native packages) do
  not collide.
- **Package identities.** Keep the existing interfaces and bringup package names (design
  decision 1). Renaming the interfaces package for Python would break micro-ROS generation, which
  imports and depends on the existing interfaces package by name. Every place that derives the
  interfaces or bringup name by appending a suffix to the node package's name must instead take
  the identity explicitly: the launch package's dependencies and includes, the Makefile's
  variables, and `Ros2TestUtil`, which builds `<first generated package>_interfaces` and
  `<first generated package>_bringup` and copies interfaces for micro-ROS the same way. With a
  `<model>_py_pkg` node package those names do not exist.
- **Resource comments.** Every emitted resource, including the initially empty `__init__.py` and
  `resource/` index files, carries the current `CommentTemplate` text that `ResourceUtil` checks.
- **micro-ROS placement.** Move micro-ROS node generation out of the `Cpp` branch of
  `Ros2Codegen`, so a Python model keeps its micro-ROS threads. micro-ROS nodes always generate
  strict semantics whatever `--strict-aadl-mode` says, and
  `Generator.reportMicroRosDispatchSemantics` tells the user so in terms of "the rclcpp nodes";
  that wording must name the node language actually generated.

## Python runtime correctness

The PR's runner uses `MultiThreadedExecutor`, and every subscription and timer is in one
`ReentrantCallbackGroup`, which imposes no mutual exclusion. Callbacks therefore run concurrently.
The GIL does not make compound queue operations atomic.

| Problem | Concrete failure |
|---|---|
| Strict acceptors enqueue without the lock | Two arrivals on one port both see a non-empty deque; one pops and is preempted; the other pops the now-empty deque: `IndexError: pop from an empty deque` |
| Strict periodic dispatch takes no lock | A slow `timeTriggered` freezes inputs and blocks; the next timer callback replaces the application inputs; the first resumes and reads different values within one dispatch. Outputs can be mixed or flushed by the other dispatch |
| Reference aliasing (strict mode) | `put_x(msg)` keeps the caller's object, so mutating `msg` after `put_` changes what is published; `get_x()` returns the queued object itself, and freezing a data input shares one object between the infrastructure and application queues. Strict C++ copies values in all three places. (Lax C++ `get_` returns the stored `SharedPtr`, an alias; see the runtime contract) |
| One OS thread per strict arrival | Each event starts a daemon `threading.Thread`, even while dispatch is serialized or arrivals overwrite a depth-one queue: unbounded thread creation under sustained traffic, exceptions that escape the executor, and threads that shutdown does not join |
| Ordering | Neither backend guarantees global arrival order across ports: independent workers compete for the lock. The contract must not promise more |

Handlers calling the generated `put_`/`get_` do not deadlock today, because those methods take no
lock. A port that adds state locking while still holding the same non-reentrant lock around user
code would introduce exactly that deadlock; master's two-lock design is the model.

The races that actually occur within one node are: periodic timer versus subscription acceptor,
overlapping periodic callbacks, and sporadic acceptor versus dispatch worker. A sporadic node has
no periodic timer.

**Known limitation: lax nodes on Fast DDS.** On Jazzy's default Fast DDS (`rmw_fastrtps` 8.4.5)
the multi-threaded executor that lax nodes run on busy-loops while a sample is untaken
(ros2/rmw_fastrtps#929; Jazzy backport ros2/rmw_fastrtps#972 pending), and a busy lax node drops
most of its depth-one inputs. The generated runtime is sound on a working middleware -- the same
node handles every message on Cyclone DDS -- so it is kept; until the backport ships, lax Python
nodes need `RMW_IMPLEMENTATION=rmw_cyclonedds_cpp`, which the generated Makefile of such a workspace
sets (milestone 7), and the build checks run on Cyclone DDS (doc/TODO.md). Strict Python nodes, whose
subscriptions only queue arrivals for the dispatch thread, are not affected.

## Defects in the generated Python

Found in the PR's generator and confirmed in its expected trees:

| Defect | Evidence |
|---|---|
| The lax building-control user stub calls `get_currentTemp()` without `self.` | `NameError` on the first `fanAck` |
| Lax base classes import their user subclasses and the user subclasses import their bases | Importing a base module first fails; only runner/user-first import works |
| A lax periodic **event** subscription calls a no-argument wrapper that calls `handle_p()`, while the storage handler needs `handle_p(msg)` | `TypeError`. Master's C++ has the same mismatch (`event_handle_X` calls `handle_X()`); it should be confirmed and fixed there separately, not copied |
| Every enum's converter defines the same function `enumToString`, and each assigns `typedValue.data`, a field the messages do not have (`FanCmd` has `fan_cmd`) | Later definitions replace earlier ones; calling any raises `AttributeError`. The normal YAML printer never calls it, so example logging does not exercise it, and enum values print as numbers rather than the C++ converter's labels |
| Timer period `period / 1000` in Slang integer arithmetic | 500 ms becomes `create_timer(0, ...)`, a timer that fires continuously; 1500 ms becomes one second. Every model in the current test set has a 1000 ms period, so the expected trees do not show it; the repository does have a 5 ms model (PCA pump), whose ROS tests are ignored. A float number of seconds is no fix either: `rclpy` converts it back with `int(seconds * 1e9)`, so 1001 ms becomes 1,000,999,999 ns |
| Timer clock | `rclpy`'s `create_timer` follows ROS time by default, whereas C++ `create_wall_timer` uses a steady clock; with simulated time paused the two differ |
| All 14 generated `test_flake8.py` files have doubled line-continuation backslashes (`\\`) | They do not parse |
| A periodic component with no input data ports and no outputs gets a comment-only `timeTriggered` body | Invalid Python |

## Semantics to define

Copying master's C++ literally would preserve these gaps; the Python work should define them and
test them, and the C++ should follow where it is wrong:

- Every periodic input is placed in both the data and the event vectors. Periodic receive keeps
  the previous application event value when nothing new arrived, and the getters give no way to
  tell absence. Decide what a periodic component sees for an event input with no arrival.
- QoS history depth (hard-coded to one for publishers and subscribers) and the application
  queues are separate capacities; state which one `Queue_Size` governs if larger queues are ever
  supported.
- Fan-in and fan-out: normal binding fans publications out to destination topics; inverted
  binding fans subscriptions in from source topics. Check behavior under contention, not only the
  endpoint count.
- Text output: whether Python printing must match the C++ printers (enum labels in particular).

These, together with two choices the proposed design defers, are the runtime decisions still
open; each is settled in the milestone that needs it, not before milestone 1:

| Open choice | Settled in |
|---|---|
| What a periodic component sees for an event input with no arrival | milestone 3: nothing. An event or event-data input is consumed by the dispatch that sees it; in a Python periodic node `get_<port>` returns `None` when nothing arrived since the last dispatch (and a data getter returns `None` before the first arrival), in strict and lax mode. C++ keeps its behavior (the last value stays visible) for now, a recorded follow-up |
| Strict dispatch on the executor or on one worker per node | milestone 3: one dispatch worker thread per node. Acceptors enqueue under the state lock and wake it; periodic ticks go through it too; it catches and logs handler exceptions. Shutdown is bounded: the dispatch and any publish in progress get 5 s together; then publishing is closed, so an entry point still running never publishes through the destroyed node. A publish already inside a publisher holds its handle, and rclpy defers destroying it; one that has not reached its publisher yet meets the destroyed handle, and its `InvalidHandle` is dropped. Limitation: the bound covers Python code only. rclpy (Jazzy) keeps the GIL while the middleware publishes, so a publish blocked there stops every thread of the process for as long as the middleware lets it block |
| Whether printed output must match the C++ printers | milestone 3: no. Python example code prints YAML (`message_to_yaml`, what `ros2 topic echo` shows), enum values as numbers; `enumToString` stays available to user code. The difference is documented |
| Whether and where the Python build runs in CI | milestone 6 |

**Known limitation: message names.** Milestone 2 added a check, run for every node language, on the
names of the messages the model generates (`RosUtil.validateGeneratedMessages`): rosidl's naming
patterns, Python, C and C++17 keywords, the field names rosidl's Python class defines itself, and two
messages whose names are equal ignoring case, the event ports' `Empty` included (their `.msg` files clash on
case-insensitive file systems; every clash of rosidl's generated file names is among these). It
catches the name problems found so far but is not a guarantee that the interfaces package builds and
imports: it does not reject names that standard C headers define as macros -- `NULL`, `EOF` or `BUFSIZ` as a message name,
`errno` or `stdin` as a field -- which also break the interfaces package's native build. That set is
large and open-ended, the problem predates the Python nodes (the C++ path has it too), and it needs a
general answer, such as mangling generated names, rather than another list.

## Approaches

| Approach | Work | Risk |
|---|---|---|
| A. Rebase or merge the PR onto master | resolve conflicts across `Generator.scala`, which master rewrote and the PR carved up; then all of the porting work and defects anyway | high: conflict resolution in code that no longer has the shape either side assumed |
| **B. Port `GeneratorPy` onto master selectively (chosen)** | take Cat's scaffolding and structure, drop `GeneratorLaunch`/`GeneratorInterfaces`, adopt master's datatype, period, resource and naming contracts, redesign the dispatch machinery, and add a node-language parameter to master's launch/readme/Makefile generators | moderate: one generator moves; the runtime is rewritten against a stated contract |
| C. Rewrite Python from scratch against the C++ generator | redo work Cat already did | wastes the contribution; no advantage over B |

## Proposed design (approach B)

1. **Generator layout.** `GeneratorPy` owns the Python node package only. Package and executable
   naming for both languages lives in one place, so the node, launch, interfaces, readme and
   Makefile generators agree. Master's `genLaunchPkg`, `genReadme` and `genMakefile` take the node
   language; the interfaces and bringup packages keep their current identities.
2. **Dispatch.** `Ros2Codegen` sends `Python` to `GeneratorPy.genPyNodePkg(...)` for the
   `ros2Threads` set, with the arguments `genCppNodePkg` receives (datatype map, strict mode,
   inverted topics, reporter). micro-ROS generation moves out of the `Cpp` branch so it runs for
   either node language; platform-provided threads keep their existing path.
3. **Runtime contract.**
   - Depth-one application queues, as master realizes them, with `RosLinter`'s rejection of
     larger `Queue_Size` still applying.
   - Strict mode: a dispatch lock serializes dispatches, periodic ones included; a state lock
     guards every queue operation, acceptors included, and is held for queue operations only:
     not while user code runs, and not while a value is deep-copied (milestone 3).
   - In strict mode, values are copied on `put_`, on `get_`, and when inputs are frozen for a
     dispatch, deeply (nested messages and sequences included), matching the C++ value
     semantics. Lax mode keeps master's behavior: the C++ lax `get_` returns the stored
     `SharedPtr` itself, so the Python lax `get_` returns the stored message object, and a handler
     that mutates it affects later reads. That aliasing is documented in the generated lax code,
     not silently changed.
   - Strict dispatch does not start an OS thread per arrival; it uses the executor or a single
     dispatch worker per node, decided during milestone 3 and stated in the generated code.
   - Periodic timers keep the period as an integer number of nanoseconds from
     `RosUtil.periodNs`, never passing through a float: create the timer on a steady clock (to
     match `create_wall_timer`) and set its integer `timer_period_ns`, as `rclpy` on Jazzy allows,
     or an equivalent that the timing tests show yields exactly `periodNs`.
   - Ports come from `Generator.generatedPorts`, and the `rosout` rules apply: no publisher or
     `put_` for an out `rosout`, `/rosout` binding for an in `rosout`, and no ROS logging in that
     port's generated handler.
   - Where the C++ explains a choice in a comment (e.g. why the user handler runs outside the
     state lock), the Python generator carries the same comment.
4. **User code ownership.** `user_code/` files are preserved on regeneration (`overwrite = F`)
   as the C++ `user_code/` is. `package.xml`'s additions region uses master's inverted-marker
   contract, and so does a region in `setup.py` (milestone 5), the counterpart of the C++
   `CMakeLists.txt` region: lists of extra data files, install requirements and console scripts
   that the generated `setup()` call appends to its own. `base_code/` and the runners are
   overwritten. A `setup.py` generated before milestone 5 has no region: regenerating over it
   reports the missing markers and writes the new file beside it as `setup.py_fixme`, from which
   the region is copied in once (codegen's usual handling of a file without its markers).
5. **Option cleanup.** `ros2LaunchLanguage` stays ignored, as master documents; the Python tests
   stop setting it.

## Milestones

Executable correctness comes before any expected tree is accepted:

1. **Generate compatibly with master.** Datatype map, periods (integer nanoseconds), markers,
   resource comments, package identities (including `Ros2TestUtil`'s and the Makefile's derived
   names), Python import aliases, micro-ROS placement and its diagnostic wording, resolved topics.
   Existing C++ and micro-ROS output must stay unchanged in this milestone; later milestones may
   change C++ output deliberately where they fix C++ defects (such as the periodic event-port
   handler), each such change called out.
2. **Every generated file is valid.** Parse each `.py` without writing bytecode; import every
   base and user module independently; instantiate each generated node class; exercise the
   setuptools console entry points; call every generated enum converter directly (imports and
   example logging never reach them). Use the same datatype model as the C++ cases (including the
   multidimensional arrays), and include a periodic component with no ports. Fix here the defects
   that stop this: the base/user import cycle, the missing `self.`, the invalid
   `test_flake8.py`, comment-only method bodies, and the enum converter.
3. **Dispatch semantics.** Focused runtime tests for both modes, both dispatch protocols and
   every port kind: concurrent arrivals, slow handlers, input stability within a dispatch,
   mutation after `put_`/`get_` (copied in strict, aliased in lax), depth-one replacement,
   rejection of larger queues, event absence, exceptions in handlers, and shutdown. Fix the
   runtime defects here: the strict-mode races, aliasing, thread per arrival, and the periodic
   event-port handler.
4. **Timing and topology.** Periods of 5 ms, 500 ms, 1001 ms and 1500 ms, asserting that the
   timer's integer period equals `periodNs` (1001 ms is the case a float conversion gets wrong);
   paused simulated time; fan-in and fan-out in both topic orientations; disconnected ports;
   relative and absolute topics across namespaces; native types, including equal message names
   from different packages; platform-provided nodes; mixed Python and micro-ROS; `/rosout`
   feedback prevention.
5. **Regeneration.** Edit user files and the preserved `package.xml` region, regenerate, and check
   that the edits survive while generated sections update. The existing marker tests are
   ignored; this needs live tests.
6. **Build, lint and run.** `colcon build` and `colcon test` (inspecting the results, which include
   the generated flake8 and pep257 tests) in the `ros:jazzy` container, then exercise
   representative message paths in a running graph.
7. **Documentation.** Readme generation, and the HAMR ROS 2 user documentation. The workspace
   readme gains an Application Code section for both node languages (each node's user file, what
   regeneration keeps and rewrites, the preserved package regions) and, for Python nodes, a Jazzy
   prerequisite, the package's linters and, when lax, a Middleware section; a lax Python
   workspace's Makefile exports `RMW_IMPLEMENTATION ?= rmw_cyclonedds_cpp`. The HAMR website's ROS 2
   chapters describe Python nodes (component development: a Python Nodes section; build and run;
   the overview and `/rosout` notes).

## Tests

- **Expected trees.** The 14 cases, plus those milestones 2–5 add. Throughout the work, produce
  actual-output trees and review their diffs; the checked-in expected trees are updated only when
  that is explicitly requested. `testRos` compares against the expected trees by default, so
  milestone 1 needs a way to generate and inspect actual output without accepting it (the
  results directory a failing comparison leaves, or a generate-only mode); the colcon build runs
  only under `TestMode.compile`.
- **Topic parity.** The default port bindings live in node code; the launch files carry package,
  executable and namespace information plus preserved regions for launch arguments,
  parameters, remappings and node overrides, which can change the effective topology. Compare
  the generated endpoints (topic, type, direction per port) of each Python case with its C++
  twin for freshly generated output; a running-graph comparison must account for any launch
  customizations. Milestone 4 does this in a running graph (`ros2-tools/topic_parity_test.py`):
  each system is launched from its generated bringup package in a ROS domain of its own, and must
  reach the launch file's node count and keep it. The per-node endpoints (topic, and each
  endpoint's type and QoS) must be equal. The test publishes on every subscribed topic no system
  node publishes, standing in for micro-ROS nodes and off-model peers. The topics the system's
  nodes then publish on must be equal and not empty, every publisher of a topic with several must
  be heard (messages are attributed to publishers by gid, which a small rclcpp program reports),
  and every arrival-driven input (a sporadic node's event or event-data input) whose topic carries
  messages must log handling them. On every single-integer topic two publishers interleave
  increasing values: an arrival-driven input must handle enough of them to compare the publishers,
  and values from both, in order in strict mode (lax handlers run concurrently, and their order is
  reported, not required); one short of either gets more rounds, injected at twice the rate of any
  generated node publishing to its topic. A sampled input must keep each publisher's values in
  order in strict mode, and, held at a sentinel value published far faster than the system's own
  while its node dispatches, must log it. Every Python input the generated example code logs must
  log when its topic carries messages. A node that subscribes to /rosout must receive the injected records
  without logging them back (in the Python system a probe counts the calls of its callback and of
  its user handler, which must run). Launch files are read with Python's parser, so a customized
  one's nodes -- also inside wrapping actions such as a `TimerAction` -- names, namespaces and
  remappings (resolved as ROS does, private and relative names included) are followed; forms the
  test cannot resolve, such as a non-literal executable, wildcard or deprecated-form remappings or
  a pushed namespace, are refused, and every binding the test derives must be a subscription in the
  running graph. The
  micro-ROS nodes themselves are not run (they need an agent and their hardware), so
  the micro-ROS side of a mixed system is covered by its generated endpoints and the stand-in
  traffic, not by execution. `ros2-tools/timing_test.py` checks the Ros2/periods model's timers in
  both languages: the integer period, the steady clock, and the rate of running nodes with
  simulated time paused. The checks run the nodes on Cyclone DDS (see "Known limitation:
  lax nodes on Fast DDS").
- **Regeneration.** `Ros2TestUtil.testRosRegeneration` (milestone 5) generates a case, edits it
  as a user would, regenerates it with the topic orientation inverted (which changes node and
  launch code but not the user stubs) and compares the result with a fresh generation of that
  configuration. What each file does on regeneration comes from the resources codegen reports:
  every user file gets a line appended, every preserved region a line after its begin marker, and
  every other generated file a stale line that regeneration must drop; the regenerated tree must
  be the fresh one with exactly the user's edits. It also pins the contract itself: user code is
  the user's, a node package's `package.xml`, `setup.py` or `CMakeLists.txt` and every launch file
  have preserved regions, and the Python base code is regenerated whole. `Ros2Tests` runs it for
  both node languages on fan-in/fan-out (lax and strict), isolette (per-process launch files) and
  the mixed micro-ROS temperature control. It replaces the C++ marker test, which had been ignored
  and whose expected tree had gone stale.
- **Build, lint and CI** (milestone 6). The generated Python passes the packages' own flake8 test
  (ament_flake8: Google import order, single quotes, 99 columns): GeneratorPy renders each file's
  imports from what its code uses (`pyImportBlock`), and finishes each file (`pyFinish`: blank
  lines, trailing whitespace, comment wrapping, and line breaking). A code line over 99 columns
  is split as a formatter would (`pyBreakLine`): an assignment or `return` in parentheses, an
  `if`/`elif`/`while`/`match` condition at its top-level operators, otherwise one argument per
  line, continuations indented 4 and a compound statement's header closing on a line of its own.
  `# noqa: E501` marks only a line nothing could split -- one dotted name or string literal (a
  long model or port name), after moving its closing brackets off when that lets it fit; in the
  test models, isolette's import paths and two of its topic names. Long-name stress models (names
  of 20 to 85 characters) checked this: flake8-clean, and their ASTs equal to the short-name
  ones. Python subscription and publisher attributes are named by port alone
  (`self.<port>_subscription_`). `Ros2TestUtil`'s checks run `colcon test` on the Python package
  besides the validator, dispatch, timing and topic parity tests. CI: `CI_linux` (Jazzy) runs
  `Ros2Tests` in a matrix row of its own with Cyclone DDS, turtlesim and the ament linters
  installed; `CI-microROS` (Humble) builds and checks only the C++ and micro-ROS cases of
  `MicroRosTests` -- `Ros2TestUtil` skips a Python case's build and checks on a local ROS 2 other
  than Jazzy, saying so -- whose Python cases are covered by the Docker path and, for the Jazzy
  ones in `Ros2Tests`, by `CI_linux`.

## Credit

History stays linear, so the PR is not merged as is. The port commit names Cat as co-author
(`Co-authored-by: CatLiSantos <cat@santoslab.org>`, the identity on the PR's commits), its message
links both PRs, and each PR is closed with a comment pointing to the commit that brought the work
in.

## Design decisions

All five were decided on 2026-12-01:

1. **Package naming.** *Decided:* keep the interfaces and bringup package identities
   independent of node language and unchanged at first; only the node package is `<model>_py_pkg`.
   A language switch should not silently change a model's message package. A language-neutral
   rename of the existing `_cpp_pkg_interfaces`/`_cpp_pkg_bringup` names is a separate,
   coordinated change. A `_cpp_pkg_interfaces` package does not make its messages C++-only; the
   practical cost is the downstream code that derives these names from the node package's name
   (see "Porting work").
2. **Mixed node languages.** *Decided:* keep the per-model `--ros2-nodes-language` option for
   the first implementation, still supporting Python together with micro-ROS and platform-provided
   threads. The option governs only the generated ROS 2 nodes: micro-ROS nodes stay C and always
   strict, and platform-provided components stay the stock executables. Per-thread C++/Python
   selection is a follow-up (below); nothing in the per-model design has to be undone for it.
3. **Python version and style.** *Decided:* target Jazzy's Python 3.12; the generated code
   must parse, import, and pass the generated flake8 and pep257 tests. Add type hints on the
   generated APIs where useful, without blocking runtime correctness on them. No wildcard imports.
4. **Who ports, and review.** *Decided:* a maintainer familiar with the current ROS 2 generator
   owns the port; Cat is not asked to review it.
5. **Example values.** *Decided:* keep inline default constructors in the user stubs; add an
   `example_types.py` only if Python needs richer shared sample values. Repair the enum converter
   independently.

## Follow-up: per-thread node language

Once single-language Python is correct, let a model mix C++ and Python ROS 2 nodes -- for example
a C++ control loop with a Python planner or perception node that uses Python libraries.

**Precedent.** Per-thread selection already exists in two places. The ROS 2 backend picks micro-ROS
per thread from `HAMR_ROS::Ros_Node_Kind => microRos` (`RosUtil.isMicroRos`). The Microkit
backend picks Rust or C per thread from `HAMR::Implementation_Language`, falling back to the
older `HAMR::Microkit_Language` (`MicrokitUtil`); the ROS 2
backend currently reads that property only to warn when it is set on a platform-provided
component (`RosUtil.validatePlatformProvidedComponents`). The natural design reads
`HAMR::Implementation_Language` on each ROS 2 thread, with `--ros2-nodes-language` as the default
for threads that do not set it.

**What it adds on top of the per-model design:**

- Two node packages in one workspace, `<model>_cpp_pkg` (ament_cmake) and `<model>_py_pkg`
  (ament_python), each generated for its own threads only. Both depend on the one shared
  interfaces package, which design decision 1 keeps language-independent.
- `Ros2Codegen` partitions `ros2Threads` by language and calls both node generators; the launch,
  readme and Makefile generators reference both packages and pick each node's executable from its
  own package.
- Validation: a Python or C++ language value on a micro-ROS thread is an error (micro-ROS nodes
  are C); the `rosout` and platform-provided rules apply per thread as they do now.
- Cross-language semantics: lax and strict mode must give the same guarantees in both runtimes
  -- value copying, what a dispatch sees, the (limited) ordering the contract promises -- so a
  C++ node publishing to a Python node, and the reverse, behaves as the contract says. The
  observed schedules need not be identical. Each topology case needs a mixed C++/Python variant,
  and a running-graph test that exchanges messages across the language boundary.

**Not started until** the per-model milestones are done. Its own design pass must settle: the
accepted property values and the diagnostic for unsupported ones; precedence between
`Implementation_Language` and `Ros_Node_Kind => microRos` on one thread; how the property is
treated on platform-provided components (today it only draws a warning); the package/launch
layout; and the mixed test matrix.
