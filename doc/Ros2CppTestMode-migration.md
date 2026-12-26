# Regenerating a ROS 2 workspace generated before C++ test mode

This note is for ROS 2 workspaces with C++ nodes that HAMR generated before milestones 2 and 3 of
`CppPythonTestingAndMonitoring-design.md` (December 2026), when they are regenerated with a HAMR that
has them. It lists what regeneration changes for you, what it leaves alone and needs a manual change,
and the behaviour that changes at run time: first for C++ test mode (milestone 2), then for the
property tests of strict C++ nodes with GUMBO contracts (milestone 3, last section). A freshly
generated workspace needs none of this; its readme describes the current layout. The text is meant to
be carried into the release notes.

## What regeneration updates

Every regenerated file is rewritten as before: the base code (`src/base_code/`,
`include/<pkg>/base_headers/`), the runners, the generated part of `CMakeLists.txt` and `package.xml`.
New regenerated files appear:

- `src/base_code/<node>_ctor.cpp`, the user class's constructor (it moved out of the runner);
- `include/<pkg>/base_headers/hamr_ros2_support.hpp`, shared by the package's nodes and tests;
- `include/<pkg>/test/<node>_test_api.hpp`, each node's test API.

Your user code (`src/user_code/`, `include/<pkg>/user_headers/`) and the preserved blocks of
`CMakeLists.txt` are kept. No new preserved block is needed, so a workspace regenerates without a
`CMakeLists.txt_fixme`.

**Build structure.** Each node is now a static library `<node>_lib` (the base code, the constructor and
your user code) and an executable `<node>_exe` with only the runner's `main`. The executable keeps its
name, so launch files and `ros2 run` are unchanged. An enum converter moved from every executable into
a package library that the node libraries link.

## What needs a manual change

The workspace's `Makefile` and `readme.md` are generated once, so regeneration does not touch them. To
get `make test`, change the `Makefile` as a fresh workspace has it:

1. Add `test` to the `.PHONY` line.
2. Build without tests in the `build` recipe: `colcon build --cmake-args -DBUILD_TESTING=OFF`.
3. Add the `test` target after `build` (the recipe lines start with a tab):

   ```make
   test: check-ros2
   	bash -c "$(SOURCE_ROS) && colcon build --cmake-args -DBUILD_TESTING=ON && colcon test-result --delete-yes > /dev/null && colcon test && colcon test-result --verbose"
   	@bash -c "$(SOURCE_ROS) && colcon test-result" | grep -q '^Summary: [1-9]' || { echo "ERROR: no test ran: no package here defines a test (a C++ node's test is src/$(ROS2_PKG)/test/<node>_test.cpp)."; exit 1; }
   ```

A node's unit test is a GoogleTest file you write, `src/<pkg>/test/<node>_test.cpp`. When it exists,
the generated `CMakeLists.txt` builds it as `<node>_test` (do not define that target yourself), linking
`<node>_lib` and anything you list in the preserved block as `set(<node>_TEST_LIBRARIES ...)`. The test
uses `include/<pkg>/test/<node>_test_api.hpp`; a freshly generated readme describes that API.

## Behaviour that changes at run time

These are production changes: a regenerated node behaves differently even with no test.

- **Strict nodes consume their events.** An event is seen by one dispatch only: a periodic node's
  `get_<event port>()` no longer returns an event from an earlier period. Check `has_<port>()` first.
  `get_` of an absent event logs an error, at most every 10 s per port, and returns a
  default-constructed message; before, it read an empty queue (undefined behaviour).
- **Lax periodic nodes hand events over.** `get_<event port>()` returns the event that arrived since the
  previous period, or `nullptr` when none did; before, the last event stayed until the next arrival.
  **Code that dereferences an event pointer without checking it can now crash between arrivals.** An
  event arriving while `timeTriggered()` runs is kept for the next period. A tick that comes while the
  previous `timeTriggered()` still runs is skipped and logged (at most every 10 s), instead of running
  concurrently with it. Data ports are unchanged.
- **Dispatch_Trigger is honoured by strict sporadic nodes.** Only an arrival on a port the thread's
  `Dispatch_Trigger` names starts a dispatch (every event port when it names none, as before). The
  events of the other event ports wait for a trigger's dispatch, which freezes and consumes them with
  its own; the trigger's handler reads them with `has_<port>()`/`get_<port>()`, which those ports now
  have. An event that arrives alone on a non-trigger port waits (ART's composition would consume it
  without running a handler). A strict C++ thread whose `Dispatch_Trigger` names no in event port is now
  a generation error; lax nodes still dispatch on every event port and get a warning about the
  property.
- **Initialization outputs are released.** What `initialize()` puts on its output ports is published
  once, right after the node is constructed, as ART releases initialization outputs. Before, it waited
  for the first dispatch and was lost when that dispatch put the same port. The release is volatile,
  like every publish: the regenerated runner first waits up to 2 s for the subscribers of the node's
  connected outputs, and a subscriber that appears later misses it. This is strict C++ only; Python
  and micro-ROS follow later.
- **Unchanged:** one dispatch at a time, the topics, and the threading model (a detached thread per
  strict arrival, the Reentrant callback group).

The design and its decisions are in `CppPythonTestingAndMonitoring-design.md` (section 2, "As built for
C++"; decisions D33 to D37).

## Property tests (milestone 3)

This part concerns strict C++ nodes whose threads have a GUMBO subclause. A workspace without such
nodes, lax workspaces (whose nodes get no property tests yet, an info message says so), and Python and
micro-ROS packages regenerate with no change from it.

### What regeneration updates

- **GUMBO state variables are generated.** A thread's GUMBO state variables become protected members of
  its node's base class (`include/<pkg>/base_headers/<node>_base_src.hpp`), with the names the contracts
  use and the message type a port of the same type carries: a model record or enum is its message, a
  base type its wrapper message (a `Base_Types::Unsigned_32` state variable `seen` is
  `<pkg>_interfaces::msg::Unsigned32 seen`, read as `seen.data`). Each starts default-constructed until
  `initialize()` sets it. The test API gets `get_<state variable>()` and `put_<state variable>(...)`.
  A state-only type (used by a state variable and by no port) now gets its message in the interfaces
  package.
- **The C GUMBOX and the property tests** are new regenerated files: `include/<pkg>/gumbox/` and
  `src/gumbox/` (the contracts in C, built as the library `<pkg>_gumbox`), the harness, properties and
  generators under `include/<pkg>/test/`, and `test/<node>_gumbox_test.cpp`, built as
  `<node>_gumbox_test` and registered with CTest. The generated part of `CMakeLists.txt` builds them
  when testing is on.
- **New generated-once files**, written only when absent and then yours: `test/<node>_gumbox_configs.hpp`
  (the configurations and `test_reset()`), `test/<node>_gumbox_profiles.hpp` (the profiles), and, for a
  node with property tests that has no unit test yet, an example `test/<node>_test.cpp`. An existing
  `test/<node>_test.cpp` is kept; when the property tests are built, the generated `CMakeLists.txt` also
  links it with `<pkg>_gumbox` and RapidCheck, so the replay tests the property tests print (which include
  `test/<node>_gumbox_configs.hpp` for its `test_reset()`) can be pasted into it.

### What needs a manual change

- **A member you declared for a state variable must go.** Before, the user code had to keep a GUMBO
  state variable in a member of its own. A member of the node's class with the name of a state variable
  would hide the generated one (the harness and the contracts see the base member), so the regenerated
  `src/base_code/<node>_ctor.cpp` refuses it at compile time: "`<node>` declares `<name>`, which hides the
  GUMBO state variable `<name>` of `<node>_base`: remove the declaration". Delete the declaration from the
  preserved block of `include/<pkg>/user_headers/<node>_src.hpp`; the code using it then uses the base
  member, whose type may differ from yours (a wrapper message for a base type: use `.data`).
- **State variable names.** A state variable may no longer be named like a C++ keyword, a generated
  member or method (`get_...`, `put_...`, `handle_...` and the other generated prefixes, the node's name
  followed by `_`), start with `_`, contain `__` or end with `_`. Codegen reports such a name as an
  error; rename it in the model.
- **The readme is generated once**, so a regenerated workspace's readme lacks the new Property Tests
  section. Generate the model into an empty folder to read it, or copy it from there.

### Building

- **RapidCheck is fetched.** With testing on (colcon's default, and `make test`), CMake fetches the
  pinned RapidCheck commit the property tests use when it configures the package, so a build of a
  package with property tests needs the network once. To build offline, pass
  `-DFETCHCONTENT_SOURCE_DIR_RAPIDCHECK=<an unpacked copy of that commit>`, or leave the property tests
  out with `-DHAMR_PROPERTY_TESTS=OFF`. A fresh workspace's `make build` builds with
  `-DBUILD_TESTING=OFF` and fetches nothing (an older `Makefile`: see "What needs a manual change"
  above). The property tests need CMake 3.15 or later.
- `set(<node>_TEST_LIBRARIES ...)` in the preserved block is linked into the property test too.

### Behaviour that changes at run time

Nothing changes in production beyond the state variables now living in the base class: the C GUMBOX,
RapidCheck and the property tests are built only with testing on.

