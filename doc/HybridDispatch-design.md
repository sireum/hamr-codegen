# Hybrid Threads in the ROS 2 and micro-ROS Backends: Design

**Status:** accepted 2026-12-15 after two reviews. Step 1 (lax C++ nodes) is implemented; the later steps are not.

## Problem

A common ROS 2 node reacts to messages as they arrive and also runs on a timer, with state shared
between the two. AADL has a dispatch protocol for this, **Hybrid**. Before step 1, HAMR supported only
Periodic and Sporadic (`AadlSymbols.scala`, `Dispatch_Protocol`), so a modeler had to distort such a node:

- **As Periodic**, with the message handling folded into the period, arrivals between two dispatches
  collapse into one. A short button press can be lost.
- **As two threads**, the shared state is split across two nodes, which can then fail or reorder
  independently.

Declaring Hybrid was worse than an error. `PropertyUtil.getDispatchProtocol` returned `None` for
it, and `SymbolResolver` warned "Dispatch Protocol not specified for thread …, assuming Sporadic". The
generated node had no timer.

## Scope

- **Step 1 implements Hybrid for lax C++ nodes only.** Every other backend and mode rejects it with an
  error.
- **The dispatch rules and their GUMBO meaning are settled here for all ROS 2 and micro-ROS nodes**, so
  that later steps add backends without changing what a Hybrid thread or its contracts mean.

"The testing design" below is `CppPythonTestingAndMonitoring-design.md`, the plan for GUMBOX testing
and monitoring of ROS 2 nodes.

## What AADL says

From AS5506C, sections 5.4.2 and 8.3 (paraphrased; paragraph numbers in parentheses):

- A Hybrid thread combines aperiodic and periodic dispatch. It is dispatched by an arrival on a
  trigger port and at every `Period` (42). `Period` is required.
- The compute entry point of the port that triggered the dispatch is called, or else the thread's (42).
- By default every incoming event and event data port is a trigger; `Dispatch_Trigger` can name a
  subset (31, 37).
- A thread runs one dispatch at a time.
- A dispatch takes input from the trigger port that caused it and from the ports that cannot trigger. The
  input of other trigger ports is left queued (5.4 (7); 8.3.2 (22)).
- Among several nonempty ports, higher `Urgency` goes first, then the oldest arrival (43; 8.3 (36)).
  The order of a periodic dispatch and an arrival that are due together is not given.

`Timed` is a different protocol, whose period is a time-out since the last dispatch of any kind (41). It
is out of scope.

## Dispatch rules

### Rules every backend must meet

Contracts, testing and monitoring rely on these.

- **R1. One dispatch, one cause.** A dispatch is caused by one arrival on one trigger port, or by the
  period. The second kind is a **tick**. An arrival calls `handle_<port>`; a tick calls
  `timeTriggered`.
- **R2. One at a time.** No two dispatches of a thread overlap, whatever their causes.
- **R3. A tick sees no events.** It neither consumes an event waiting on a port nor lets user code read
  it. That event gets its own dispatch. This is the AADL default when every event port is a trigger.
- **R4. A handler sees only its own event**, as in sporadic nodes today. Event ports have no getters.
  What a tick needs from an event, the handler stores in the component's state.
- **R5. Data ports do not change during a dispatch.**
- **R6. No order is promised between causes.** A tick and waiting arrivals may run in any order. User
  code and contracts must hold for every order.
- **R7. Late ticks collapse.** If dispatches run past one or more periods, one tick follows, not one per
  missed period. This is HAMR's choice for overload; the standard does not prescribe it.

### What a backend must state

These depend on the middleware. Each backend documents its own answer and tests it.

- how many arrivals can wait, where, and which is dropped;
- the order of arrivals on one port;
- what happens when the thread is overloaded;
- when the first tick is due, and when the next is due after a late one.

### Not supported

`Urgency` and arrival order across ports (R6) are not implemented. A generated Hybrid thread is rejected
if the model gives it any of these:

- `Dispatch_Trigger`, even if it lists every event port;
- a provided subprogram access, whose calls would trigger dispatches;
- a Behavior Annex dispatch condition that names triggers or frozen ports;
- `Urgency`, `Dispatch_Offset`, `First_Dispatch_Time`, `Dequeued_Items`, `Input_Time` (even the default), a
  false `Dispatch_Able`, or a dequeue, queue-processing or overflow protocol other than the default.
  (`Queue_Size` above 1 is already rejected.) On an out port these do not affect dispatch and are accepted.

**Gap:** only properties that reach AIR can be checked. The SysML front end drops every property missing from
`InstantiateUtil.handledProperties` without a message, these among them, so a SysML model that states one is
generated as if it did not. Models from OSATE are checked.

In AADL an event can be consumed by a tick in two ways, after which its handler does not run for it: the
port is left out of `Dispatch_Trigger`, or the code requests the port's input explicitly during the tick.
HAMR's ROS 2 nodes have no such request, and the first is rejected because it breaks R3, on which contracts
rely (below). An event that ticks should poll, with no handler, could be supported later if the cause of a
dispatch is passed to the contract predicates.

## Step 1: lax C++

### Structure

The timer and **all** subscriptions, data ports included, go into one `MutuallyExclusive` callback
group:

- **R2** holds because the executor runs one callback of the group at a time.
- **R5** holds because no data port can be relatched while a dispatch runs.
- **R3 and R4** hold because there is nothing to read; see the next section.
- **R7** holds because the executor does not select the timer while the group is busy. Periods that
  expire meanwhile collapse when it is selected, which is also when its next deadline is set.

R7 was checked with a small program on Jazzy: a 20 ms timer and a 207 ms callback, three runs. Sharing
a group gave one tick immediately after the long callback. Giving the timer its own group and taking a
mutex inside the callback, as strict mode does, gave two.

`holder_mutex_` is redundant here and is kept so that the getters stay the same. `put_<port>` publishes
at once, as in every lax node. The user class has the sporadic node's `handle_<port>` methods and the
periodic node's `timeTriggered`.

### Keeping events out of ticks

A tick's user code has no way to reach an event, so breaking R3 by accident is a compile error, not a rule
to remember:

- **No getter.** Only data ports get `get_<port>`.
- **No stored event.** An event subscription passes its message straight to the handler. Unlike a periodic
  node, the base class keeps no holder for it.
- **Private subscriptions.** They are private members of the base class, so user code cannot take a waiting
  message from them.

Lax sporadic nodes are already generated this way. Two things remain possible and are outside the rules:
user code can create its own subscription to the topic, and it can call `handle_<port>` itself with a message
it made up. Neither consumes the waiting event.

State that a handler saved from an event is readable in a tick. That is the intended route (R4).

### This backend's answers

- **Waiting arrivals:** one per *subscription*, in the middleware; a newer one replaces it. By default a
  port has one subscription, which all its publishers share. With inverted topic binding it has one for each
  distinct topic, and can hold one message for each.
- **Order on one port:** arrival order within a subscription, none between subscriptions.
- **Data ports:** a dispatch reads the last value delivered before it started. A newer one may still be
  waiting in the middleware.
- **Overload:** the rclcpp executor looks for ready timers before subscriptions. If ticks alone use up
  the whole period, events and data may never be delivered. If the handlers together need more time than is
  left, messages are replaced while waiting, and not evenly: with two ports overloaded alike, one was handled
  45 times and the other 232. No service bound is promised; the readme says so.
- **First tick:** one period after the timer is created, which is in the base constructor, before
  `initialize()`, as in periodic nodes. If `initialize()` takes longer than a period, the first tick is due as
  soon as the node starts spinning.
- **After a late tick** the timer keeps its original phase, so the next tick can follow sooner than a period.
- **Executor:** single-threaded, unlike other C++ nodes. More threads could not run more dispatches, since all
  are in one group, and in rclcpp 28.1 a multi-threaded executor spins while a message waits behind a running
  tick: with ticks of 10 ms every 20 ms it used 41 % of a core, against 1 %.
  **Restriction:** nothing else in the node runs during a dispatch either, such as its parameter services or a
  callback group the user creates. An entry point that calls a service and waits for the reply waits forever,
  even if the client has its own group; take the reply in a callback instead. A thread the user starts is outside
  the dispatch rules and needs its own synchronization and shutdown.
- **Shutdown:** as in other nodes, the executor stops and its callbacks finish before the node is destroyed.
  A Hybrid lax node starts no threads of its own.

### Generator changes

- **Enum and validation.** Add `Hybrid`. Extend the "must specify Period" check (`Linter.scala`), which
  covers only Periodic and skips threads bound to a VM; without it, timer generation halts in
  `RosUtil.periodNs`.
- **Two new questions.** Most generator code asks `isSporadic` and treats everything else as periodic,
  so Hybrid would silently take the periodic path. Add *dispatches on arrival* and *has a period*, and
  use whichever each site means. `isPeriodic` and `isSporadic` keep their exact meaning, since other
  code relies on it.
- **Sites that now choose one branch and need both:** the user class and its stubs, the base header, the
  timer and callback sections, and the readme.
- **Rejections,** made before anything is generated and naming the thread and the reason: strict mode,
  micro-ROS, Python, JVM/Slang, seL4, Microkit, and the unsupported features above. They are in
  `RosLinter.checkHybridThreads` and, for the other platforms, `CodeGen`. They cannot be in the common
  `Linter`, which the SysML front end also runs, without knowing the platform.
- **Contracts.** Thread-wide clauses, invariants and integration constraints are accepted, and are not
  enforced, as for every ROS 2 node today. `handle` and tick clauses, `monitor` clauses, and compositions that
  name the thread, its ports or its state are rejected until their step.
- **Platform-provided threads** may be Hybrid in ROS 2 in every mode and language, because the annotation
  generates nothing. It is a statement about the executable that HAMR does not check.
- **Other protocols.** Aperiodic, Timed and Background keep today's fallback, since existing models use
  them, but the warning should say the protocol is unsupported, not that it is missing.

Existing models' expected trees should not change. Text added to the readme appears only when a model has
a Hybrid thread.

**Changing an existing thread to Hybrid** adds methods that its user source, generated once, does not
define. The build fails until they are written. The readme and the user source are never regenerated, so the
note that explains this is in the user header, which is, and which declares the methods.

### Acceptance

Models: one with event, event data and data ports and a timer; one with fan-in; and the rejected cases.
The new expected trees are for the maintainer to review. Tests that force each situation:

- a handler and a tick that record entry and exit never overlap, with slow handlers on every port;
- a data port written during a dispatch reads the same at its start and end;
- the base class has no getter or holder for an event port, and an event that waits during a tick is handled
  after it;
- while a dispatch blocks for ten periods no tick runs, and afterwards there is one collapsed tick and then none
  before the timer's next phase point (the dispatch ends halfway between two, to tell them apart);
- messages on one subscription are handled in order;
- fan-in with default binding shares one waiting message; with inverted binding each topic keeps its own;
- on an idle machine, one message per period over a full sweep of its phase against the timer: none lost (the
  test allows three attempts, since a busy machine can hold the node up);
- a stop signal while messages arrive ends the process cleanly.

ThreadSanitizer and phase sweeps add confidence. They do not replace the forced cases.

## GUMBO contracts

ROS 2 nodes have no contract support yet; the testing design plans it.

### Which clauses apply to which dispatch

| Clause | Sporadic today | Periodic today | Hybrid |
|---|---|---|---|
| thread-wide `assume`, `guarantee`, `cases` | every handler dispatch | every dispatch | **every dispatch, tick or arrival** |
| `handle p:` | dispatches caused by `p` | rejected | dispatches caused by `p` |
| tick clause | none | none needed | **new: ticks only** |

Applying thread-wide clauses to every dispatch is what `GumboGen.scala` does for sporadic handlers.

**The tick clause** has a handler's body and is written `timeTriggered:` here, after the method it describes;
the syntax is open. It adds no expressive power, since "no trigger port has an event implies …" says the
same, but that has to list every event port and be kept up to date. The clause also gives tools a name for the
obligation. It needs its own construct in the grammar and AST: `handle period:` is already legal syntax and
means a port called `period`.

A tick clause that mentions an event input of the thread is an error, since R3 makes it always absent.

Adding it means more than grammar and resolver work:

- the GUMBO grammars (SysML v2 and the OSATE plugin), the AST and the resolver, whose rule that handlers
  need a sporadic component becomes "a component that dispatches on arrival";
- Slang GumboX and the C core: the clause's predicate and guard, `In` values, `modifies`, and clause
  identities in reports;
- **the condition that decides whether a post-condition check is generated at all**
  (`GumboXGen.scala` ~978). If it overlooks tick clauses, a thread with only tick guarantees passes
  without being checked. The same omission for handler guarantees was fixed recently;
- the testing design's "not checked" warning (its D25) for `assume`s and `cases` inside the clause;
- a way to generate only the Slang predicates for conformance tests, because arsit's architecture
  generator accepts only Periodic and Sporadic threads.

Until that step lands, a Hybrid thread with `handle` or tick clauses is rejected, as today.

### The cause can be read from the inputs

The testing design's C predicates take every input as a parameter, with events as optional values, and
mask events that did not cause the dispatch. Under R1, R3 and R4 a Hybrid dispatch is always one of:

- **arrival on `p`:** exactly `p`'s event is present;
- **tick:** no event is present.

So predicate signatures and containers keep their shape. Handler guarantees stay guarded by their event's
presence, and tick guarantees by the absence of every event.

This holds only for the supported subset. A non-trigger event port, or a dispatch caused by a remote call,
would break it. Reports and replay files also record the cause explicitly, and a mismatch with the events
present is an error.

### Counting ticks instead of time

GUMBO has no notion of time, and Hybrid does not add one. But a contract can count ticks. "Send no steering
command if the last Joy is older than 100 ms", for a 20 ms period:

```
state ticksSinceJoy: Base_Types::Integer_32;      // 5 means stale

initialize
  modifies ticksSinceJoy;
  guarantee neverReceived: ticksSinceJoy == 5 [s32];
  guarantee quietAtStart:  NoSend(steeringCmd);
compute
  modifies ticksSinceJoy;
  assume    range:     (0 [s32] <= ticksSinceJoy) and (ticksSinceJoy <= 5 [s32]);
  guarantee rangeKept: (0 [s32] <= ticksSinceJoy) and (ticksSinceJoy <= 5 [s32]);
  handle joy:
    modifies ticksSinceJoy;
    guarantee reset:           ticksSinceJoy == 0 [s32];
    guarantee joySendsNothing: NoSend(steeringCmd);
  handle gearReport:
    modifies ticksSinceJoy;
    guarantee notTouched:       ticksSinceJoy == In(ticksSinceJoy);
    guarantee gearSendsNothing: NoSend(steeringCmd);
  timeTriggered:
    modifies ticksSinceJoy;
    guarantee count:
      (In(ticksSinceJoy) < 5 [s32]) implies (ticksSinceJoy == In(ticksSinceJoy) + 1 [s32]);
    guarantee saturate:
      (In(ticksSinceJoy) == 5 [s32]) implies (ticksSinceJoy == 5 [s32]);
    guarantee staleIsQuiet:
      (In(ticksSinceJoy) == 5 [s32]) implies NoSend(steeringCmd);
```

Only ticks send, and after a Joy the next five ticks may, while the sixth may not. With ideal ticks the fifth
starts at most 100 ms after the handler ran. Apart from the `timeTriggered:` line the syntax and types are
accepted by HAMR today (checked by placing the tick clause's guarantees under a handler).

The contract can be tested and monitored without a clock, on a microcontroller too. It is not a bound on
real time:

- age starts when the handler runs, not when the message was sent or received;
- ordinary timer jitter already moves a tick past 100 ms, and late or collapsed ticks (R7) count less time
  than has passed, so an input looks fresher than it is;
- a command leaves some time after its tick starts.

A node that needs a bound on real time must use receipt times, outside its contracts.

## GUMBOX testing and monitoring

Hybrid needs these amendments to the testing design, made when this document is accepted:

| Testing design | Amendment |
|---|---|
| Lax nodes under monitoring (section 8, D23, milestone 8) | The exclusive group is a Hybrid node's normal configuration. Turning monitoring off must **not** restore the Reentrant group. |
| Test-mode operations (section 2) | A tick is `receiveInputs({})`, which still copies the data ports, `invoke_timeTriggered()`, `clearEvents({})`, `sendOutputs()`. |
| micro-ROS staging (section 2) | A micro-ROS Hybrid node whose callbacks call the handlers directly has no production `pending` flags, so test mode needs its own record of which events are present. Otherwise an old payload left in static storage could make a tick look like an arrival, and its guarantees would be skipped. |
| Unit-test vectors (section 3) | Zero or one event. Zero selects a tick. Shrinking keeps the cause. |
| Trial counts (section 3) | Counted per cause, for executed checks only, so that a run cannot pass without exercising ticks. |
| Harness slots (section 4) | Explicit cause sequences, below. |
| Replay and reports (sections 3, 8) | Record the cause, and the cause sequence for a system test. |
| Sampling (section 8) | Settable and counted per cause. |

**Monitoring.** A "before" snapshot is meaningful only if nothing else runs during the dispatch. R2 and R5
give that in every Hybrid node, so enabling monitoring changes no concurrency. It still adds work to each
dispatch, which can delay ticks or let more arrivals be replaced.

**System harness.** ART's scheduler gives a thread one slot per pass, and has no Hybrid. Fixed orders are
not enough: if handler A enables commands and handler B disables them, only a tick *between* them sends
one. So at its slot, a Hybrid thread:

1. moves the waiting events, with their values, out of its mailboxes into a snapshot. Later arrivals,
   including those it causes itself, wait in the mailboxes for the next slot, so a slot always ends and
   consuming an old event cannot remove a new one;
2. runs a **cause sequence**: each event in the snapshot once, and one tick, in some order. The sequence
   refers to events by their delivery number, not only by port;
3. treats each as its own dispatch, with data inputs read afresh at its start, and its own checks. Outputs
   are released as the node's mode does: in lax mode at each `put_`. Data that a dispatch feeds back to its
   own thread becomes visible in the next dispatch (R5).

The default sequence is events by delivery number, then the tick. A test can give another, and
property-based tests generate, shrink and replay them. Events on one port keep their order.

The harness keeps the testing design's mailboxes, one waiting event per port. That is the model's behavior. A
lax C++ node with inverted binding can hold more (above), and the harness does not reproduce that.

**Compositions** (`A then B`) describe one dispatch per named occurrence. A Hybrid thread can have several
in one slot, so naming one as a component, or through a port or state alias, is an error until designed.

**Conformance and proof.** Predicates are compared with Slang's on containers, without running a
component. System behavior has no reference until ART supports Hybrid. Static proof fits: each handler and
`timeTriggered` is a function with its own contract. R2 is what makes proving them separately valid, so the
runtime's serialization is part of the trusted base. R2U2 `monitor` clauses on a Hybrid thread are rejected
until it is decided which dispatches advance them.

## Later steps

Each needs its own short design against the rules above before it replaces the rejection.

**micro-ROS.** The rclc executor is single-threaded, which gives R2 and R5. Open:

- *Waiting arrivals.* Generated subscriptions use rclc's default quality of service, so more than one
  message can wait, unlike C++.
- *Freshness.* A data port is the executor's receive buffer, filled when its handle is processed. Whether a
  tick sees a sample that arrived just before it depends on handle order and on the executor's semantics.
  Both must be fixed by the generator and matched by the harness.
- *Ownership.* A message passed to a handler lives in the subscription's buffer. Assigning the struct to
  state copies the pointers of its sequences and strings, not their contents. State kept for a later tick
  must be plain values or separately owned storage.
- *Keeping events out of ticks.* The node's C struct is visible to user code, subscription buffers included, so
  R3 cannot be enforced by the compiler as in C++. At least, no getter is generated and the buffers are marked
  internal; hiding them behind an opaque type is worth considering.
- *Monitoring cost.* Checks run inline, so each check delays every other cause. Sampling lowers the average,
  not the worst case. Memory, worst-case time and what happens to an oversized report without a log need
  limits, checked on a real microcontroller and not only on Linux.

**Strict C++.** Today each arrival starts a detached thread that competes for `dispatch_mutex_`. Adding a
timer to that breaks R7 (measured above) and gives no order or fairness. Hybrid needs one dispatcher per
node that keeps a bounded set of pending causes, at most one tick among them, and stops with the node.

**Python.** The lax node can use one `MutuallyExclusiveCallbackGroup`. The strict node's dispatch worker can
take a tick request beside its per-port ones. Both need the step 1 tests on rclpy's executor.

## Order of work

1. Lax C++, with the rejections and corrected warnings.
2. The testing design's amendments, as text.
3. The tick clause: GUMBO front end and Slang predicates. Independent of 4 and 5.
4. micro-ROS, then strict C++, then Python.
5. GUMBOX for ROS 2, following the testing design's own milestones, with Hybrid included from the start.

## Alternatives

- **A user-created timer in a Sporadic node.** No codegen change, but the model would not state the period,
  and the timer would be outside every rule above: not serialized, tested or monitored.
- **Let a tick read waiting events.** The same event could then be seen by a tick and by its handler, and a
  contract could not tell the cause of a dispatch from its inputs.
- **Make thread-wide clauses mean "ticks" in a Hybrid thread.** The same clause would then mean different
  things in Sporadic and Hybrid threads.
- **Support all backends at once.** The strict and micro-ROS questions above would hold up the simple case.

## Decisions to make

| ID | Question | Recommended |
|---|---|---|
| D1 | How a contract names ticks | a distinct tick clause; syntax open |
| D2 | Data ports of a lax C++ Hybrid node | in the exclusive group: needed for R5 and for monitoring |
| D3 | `Dispatch_Trigger`, remote calls, `Urgency` and other non-default dispatch features on a Hybrid thread | reject |
| D4 | A Hybrid thread's slot in the system harness | a snapshot and an explicit cause sequence |
| D5 | Existing lax Sporadic and Periodic nodes, whose callbacks can overlap | leave; a separate change with its own review, since it alters running systems |
| D6 | First step | lax C++ only; everything else rejects Hybrid |
