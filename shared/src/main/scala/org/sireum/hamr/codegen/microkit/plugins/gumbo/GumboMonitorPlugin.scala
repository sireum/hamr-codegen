// #Sireum
package org.sireum.hamr.codegen.microkit.plugins.gumbo

import org.sireum._
import org.sireum.hamr.codegen.common.CommonUtil
import org.sireum.hamr.codegen.common.CommonUtil._
import org.sireum.hamr.codegen.common.containers.Resource
import org.sireum.hamr.codegen.common.symbols.{AadlPortConnection, AadlThread, GclAnnexClauseInfo, SymbolTable}
import org.sireum.hamr.codegen.common.templates.CommentTemplate
import org.sireum.hamr.codegen.common.types.{AadlTypes, TypeUtil}
import org.sireum.hamr.codegen.common.util.{HamrCli, ModelUtil, ResourceUtil}
import org.sireum.hamr.codegen.microkit.connections._
import org.sireum.hamr.codegen.microkit.plugins.c.connections.CConnectionProviderPlugin
import org.sireum.hamr.codegen.microkit.plugins.c.types.CTypePlugin
import org.sireum.hamr.codegen.microkit.plugins.monitors.{MonitorInjector, UserLandMonitorInjector, UserLandMonitorPlugin}
import org.sireum.hamr.codegen.microkit.plugins.rust.apis.{CRustApiPlugin, ComponentApiContributions}
import org.sireum.hamr.codegen.microkit.plugins.rust.component.{CRustComponentPlugin, ComponentContributions}
import org.sireum.hamr.codegen.microkit.plugins.{ComponentGenProfile, MicrokitFinalizePlugin, MicrokitPlugin, StoreUtil}
import org.sireum.hamr.codegen.microkit.types.{MicrokitTypeUtil, QueueTemplate}
import org.sireum.hamr.codegen.microkit.util.{MicrokitUtil, RustUtil}
import org.sireum.hamr.codegen.microkit.{rust => RAST}
import org.sireum.hamr.ir
import org.sireum.hamr.ir.{Aadl, GclStateVar}
import org.sireum.message.Reporter

object GumboMonitorPlugin {




  val stateVarPortPrefix: String = "sv_"

  @strictpure def stateVarPortName(stateVarName: String): String =
    s"${stateVarPortPrefix}${stateVarName}"

  @strictpure def monitorStateVarPortName(threadId: String, stateVarName: String): String =
    s"${threadId}_${stateVarPortPrefix}${stateVarName}"

  val KEY_RUST_MONITORING: String = "KEY_RUST_MONITORING"


  @strictpure def getRustMonitoringStore(store: Store): Option[RustMonitoringStore] =
    store.get(KEY_RUST_MONITORING).asInstanceOf[Option[RustMonitoringStore]]

  /** Module-level items of a runtime monitor's app module that place each of its runs in the
    * schedule: MonitorRun, what one run learned; MonitorSync, which tracks the runs against
    * the slot_seq the scheduler publishes; and RunSink, the sink the checks report through.
    * Both layers of a monitor (gumbo_monitor, sys_assert_monitor) take the same MonitorRun.
    * The monitor's own channel is the `<monitorThreadId>_MON` constant UserLandMonitorPlugin
    * emits beside them. */
  @strictpure def monitorSyncItems(monitorThreadId: String, appApiType: String): ST =
    st"""/// Where one run of this monitor stands in the schedule, and how far what it read can be
        |/// trusted.  Both layers of the monitor -- the threads' contracts and the system
        |/// assertions -- take it from MonitorSync::begin, so they agree on the slot they run in
        |/// and check the same snapshot.
        |pub struct MonitorRun {
        |  /// the schedule state the run started in
        |  pub state: hamr::SchedState,
        |  /// its timeslice index
        |  pub idx: usize,
        |  /// whether this is the monitor's first run
        |  pub first: bool,
        |  /// What the run read describes its own slot: the scheduler had started a slot of this
        |  /// monitor, and had published nothing more once everything was read
        |  pub coherent: bool,
        |  /// Coherent, and no slot of this monitor went by unrun since its previous coherent
        |  /// run -- for the first run, it runs in the first hyperperiod with no user slot before it
        |  pub in_step: bool,
        |  /// The monitor fell out of step and has not yet been back in step for long enough
        |  /// (see MonitorSync): the checks keep their bookkeeping but report nothing
        |  pub quiet: bool,
        |  /// In step, and the next user slot is a hyperperiod's first: no user thread of that
        |  /// hyperperiod has been dispatched yet
        |  pub frame_start: bool,
        |}
        |
        |/// Tracks this monitor's runs against the schedule.  The scheduler publishes, at the start
        |/// of every slot, the slot's index and slot_seq, the slots started so far.  A run is in
        |/// step when it runs in a slot of this monitor and the slots since its previous run reach
        |/// exactly the next one -- the index alone cannot tell, since it comes round every
        |/// hyperperiod.  Out of step, a slot of this monitor went by unrun or a run strayed past
        |/// its slot: dispatches and completions went unobserved, and the checks' bookkeeping
        |/// (saved pre-states, event cursors, received-input latches, the system layer's marking)
        |/// may describe some other dispatch.  The checks then report nothing again until a
        |/// hyperperiod start at least n + 2 slots after the first coherent run since the loss,
        |/// in step throughout.  A check at or after it is of a dispatch whose thread's previous
        |/// dispatch -- at most n slots before -- was observed from a coherent run (the one before
        |/// it, at least 2 + n slots before the hyperperiod start): so every thread's event
        |/// cursors, latches and pre-state were refreshed by a dispatch the monitor saw.  The
        |/// system layer restarts its frame at that hyperperiod start.
        |pub struct MonitorSync {
        |  /// the schedule's slots, read at the first run
        |  n: usize,
        |  timeslice_ch: hamr::ScheduleChannels,
        |  is_user_partition: hamr::ScheduleUserPartitions,
        |  /// per slot, the nearest user channels before and after it (buildUserChannelTables)
        |  prev_user_ch: hamr::ScheduleChannels,
        |  next_user_ch: hamr::ScheduleChannels,
        |  started: bool,
        |  /// slot_seq and index of the latest coherent run
        |  last: Option<(u32, usize)>,
        |  /// The checks report nothing: the monitor fell out of step, and since (the slot_seq of
        |  /// its first coherent run after that, if there has been one) it has been in step
        |  resync: bool,
        |  since: Option<u32>,
        |}
        |
        |#[cfg(feature = "sel4")]
        |extern "C" {
        |  fn ${UserLandMonitorInjector.schedStatePortName}_is_empty() -> bool;
        |}
        |
        |/// Whether the scheduler has published nothing since this monitor last read sched_state.
        |/// A read that overlaps a publish returns the state before it, but leaves the queue
        |/// holding the new one, so this tells that apart from a read with nothing new.
        |fn sched_state_settled() -> bool {
        |  #[cfg(feature = "sel4")]
        |  {
        |    unsafe { ${UserLandMonitorInjector.schedStatePortName}_is_empty() }
        |  }
        |  #[cfg(not(feature = "sel4"))]
        |  {
        |    true
        |  }
        |}
        |
        |impl MonitorSync {
        |  pub fn new() -> Self {
        |    MonitorSync {
        |      n: 0,
        |      timeslice_ch: [0; hamr::hamr_ScheduleChannels_DIM_0],
        |      is_user_partition: [false; hamr::hamr_ScheduleUserPartitions_DIM_0],
        |      prev_user_ch: [0; hamr::hamr_ScheduleChannels_DIM_0],
        |      next_user_ch: [0; hamr::hamr_ScheduleChannels_DIM_0],
        |      started: false,
        |      last: None,
        |      resync: false,
        |      since: None,
        |    }
        |  }
        |
        |  /// Whether slot `i` is this monitor's
        |  fn own(&self, i: usize) -> bool {
        |    i < self.n && !self.is_user_partition[i] && self.timeslice_ch[i] == ${monitorThreadId}_MON
        |  }
        |
        |  /// The slots from `i` to this monitor's next slot after it
        |  fn to_next_own(&self, i: usize) -> usize {
        |    for d in 1..=self.n {
        |      if self.own((i + d) % self.n) {
        |        return d;
        |      }
        |    }
        |    0
        |  }
        |
        |  /// Whether the next user slot after `i` is the schedule's first
        |  fn before_first_user(&self, i: usize) -> bool {
        |    for d in 1..=self.n {
        |      let j = (i + d) % self.n;
        |      if self.is_user_partition[j] {
        |        return (0..j).all(|k| !self.is_user_partition[k]);
        |      }
        |    }
        |    false
        |  }
        |
        |  /// Places this run in the schedule, and reads everything its checks read
        |  /// (begin_monitor_run) -- then whether the scheduler published anything since it read
        |  /// the state, which would mean it moved on while the run read.
        |  pub fn begin<API: ${monitorThreadId}_Full_Api>(&mut self, api: &mut $appApiType<API>) -> MonitorRun {
        |    let state = api.get_sched_state();
        |    let first = !self.started;
        |    if first {
        |      self.started = true;
        |      let schedule = api.get_sched_schedule();
        |      self.n = core::cmp::min(schedule.num_timeslices as usize, hamr::hamr_ScheduleChannels_DIM_0);
        |      self.timeslice_ch = schedule.timeslice_ch;
        |      self.is_user_partition = schedule.is_user_partition;
        |      buildUserChannelTables(&schedule, &mut self.prev_user_ch, &mut self.next_user_ch);
        |    }
        |    begin_monitor_run(api);
        |    // Nothing published since the state was read: neither during the reads above nor
        |    // during that read itself, which would then have returned an older state
        |    let settled = sched_state_settled();
        |    let idx = state.current_timeslice as usize;
        |    let coherent = settled && state.slot_seq != 0 && self.own(idx);
        |    let in_step = coherent && match self.last {
        |      Some((seq, i)) => state.slot_seq.wrapping_sub(seq) as usize == self.to_next_own(i),
        |      // the first run: in the first hyperperiod, with no user slot dispatched before it
        |      None => first && state.slot_seq as usize == idx + 1 && (0..idx).all(|k| !self.is_user_partition[k]),
        |    };
        |    if coherent {
        |      self.last = Some((state.slot_seq, idx));
        |    }
        |    let frame_start = in_step && self.before_first_user(idx);
        |    if !in_step {
        |      if !self.resync {
        |        if first {
        |          log::warn!("*** MONITOR STARTED LATE: threads may have run before its first run: checks report nothing until it has been in step with the schedule for a hyperperiod ***");
        |        } else {
        |          log::warn!("*** MONITOR OUT OF STEP: a slot of this monitor went by unrun, or a run strayed past its slot: checks report nothing until it has been in step with the schedule for a hyperperiod ***");
        |        }
        |      }
        |      self.resync = true;
        |      self.since = if coherent { Some(state.slot_seq) } else { None };
        |    } else if self.resync && self.since.is_none() {
        |      // in step again right after an incoherent run: the count starts here
        |      self.since = Some(state.slot_seq);
        |    } else if self.resync && frame_start {
        |      if let Some(since) = self.since {
        |        if state.slot_seq.wrapping_sub(since) as usize >= self.n + 2 {
        |          self.resync = false;
        |          self.since = None;
        |          log::warn!("monitor back in step with the schedule: checks report again");
        |        }
        |      }
        |    }
        |    MonitorRun {
        |      state: state,
        |      idx: idx,
        |      first: first,
        |      coherent: coherent,
        |      in_step: in_step,
        |      quiet: self.resync,
        |      frame_start: frame_start,
        |    }
        |  }
        |}
        |
        |/// LogSink, but silent while the monitor re-synchronizes with the schedule (MonitorRun::quiet)
        |pub struct RunSink {
        |  pub quiet: bool,
        |}
        |
        |/// How many violations of each thread's check have come with their explanation, of
        |/// EXPLAIN_BUDGET, for the whole run (one past it once that has been said)
        |static mut EXPLAINED: [u8; ${ContractObserverPlugin.crateName}::NUM_THREADS * ${ContractObserverPlugin.crateName}::NUM_CHECKS] =
        |  [0; ${ContractObserverPlugin.crateName}::NUM_THREADS * ${ContractObserverPlugin.crateName}::NUM_CHECKS];
        |const EXPLAIN_BUDGET: u8 = 3;
        |
        |impl ${ContractObserverPlugin.crateName}::ViolationSink for RunSink {
        |  fn report(&mut self, e: ${ContractObserverPlugin.crateName}::Event) {
        |    if !self.quiet {
        |      ${ContractObserverPlugin.crateName}::ViolationSink::report(&mut LogSink, e);
        |    }
        |  }
        |
        |  /// The first EXPLAIN_BUDGET violations of each thread's check come with their
        |  /// explanation; later ones are reported without it, and without working it out, so a
        |  /// violation that recurs every hyperperiod costs the slot no more than it did before.
        |  fn explain(&mut self, thread: ${ContractObserverPlugin.crateName}::Thread, check: ${ContractObserverPlugin.crateName}::Check) -> bool {
        |    if self.quiet {
        |      return false;
        |    }
        |    let i = thread as usize * ${ContractObserverPlugin.crateName}::NUM_CHECKS + check as usize;
        |    unsafe {
        |      let n = EXPLAINED[i];
        |      if n < EXPLAIN_BUDGET {
        |        EXPLAINED[i] = n + 1;
        |        return true;
        |      }
        |      if n == EXPLAIN_BUDGET {
        |        EXPLAINED[i] = n + 1;
        |        log::warn!("{:?} {}: its further violations are reported without explanation", thread, check.name());
        |      }
        |    }
        |    false
        |  }
        |}"""


}

@datatype class RustMonitoringStateVarInfo(val name: String)

@datatype class RustMonitoringStore(val entries: HashSMap[ISZ[String], ISZ[RustMonitoringStateVarInfo]]) extends StoreValue

@sig trait GumboMonitorPlugin
  extends UserLandMonitorPlugin with MicrokitFinalizePlugin {

  @strictpure override def getMonitorName: String = "gumbo_monitor"

  // The gumbo and sys-assert monitors derive their behavior entirely from GUMBO
  // contracts; users aren't expected to edit them, and their bodies use exec-only
  // implication macros that can't live inside Verus. So they are fully generated:
  // plain Rust (no Verus), overwritten on regen (no markers), and no test harness.
  // (Inherited by GumboSysAssertMonitorPlugin.)
  @strictpure override def getMonitorGenProfile: ComponentGenProfile =
    ComponentGenProfile(verusVerified = F, userEditable = F, emitTestHarness = F)

  // Phase store keys derived from getMonitorName so each subtype gets its own namespace
  @strictpure def keyModelTransformed: String = s"KEY_${getMonitorName}_Model_Transformed"

  @strictpure def keyModelHandled: String = s"KEY_${getMonitorName}_Model_handled"

  @strictpure def keyRustFinalized: String = s"KEY_${getMonitorName}_RustFinalized"

  @strictpure def keyMonitorMethod: String = s"KEY_${getMonitorName}_MonitorMethod"

  @strictpure def haveHandledModelTransform(store: Store): B = store.contains(keyModelTransformed)

  @strictpure def hasHandled(store: Store): B = store.contains(keyModelHandled)

  @strictpure def haveRustFinalized(store: Store): B = store.contains(keyRustFinalized)

  @strictpure def haveHandledMonitorMethod(store: Store): B = store.contains(keyMonitorMethod)

  @strictpure override def getRetainedNonModelPorts(store: Store): ISZ[IdPath] =
    for (id <- StoreUtil.getSyntheticElements(store) if id.nonEmpty && ops.StringOps(id(id.lastIndex)).startsWith(GumboMonitorPlugin.stateVarPortPrefix)) yield id

  @pure override def canHandleModelTransform(model: Aadl,
                                             options: HamrCli.CodegenOption,
                                             types: AadlTypes,
                                             symbolTable: SymbolTable,
                                             store: Store,
                                             reporter: Reporter): B = {
    // Gated on contracts, not on state variables: a monitor checks a thread's contracts over
    // its ports alone when it has no state variables, and wires sv_ ports only for those
    // that do (wireMonitorStateVars).
    return (
      canHandleModelTransformHelper(model, options, types, symbolTable, store, reporter) &&
        ContractObserverPlugin.hasThreadContracts(symbolTable) &&
        !haveHandledModelTransform(store))
  }

  override def handleModelTransform(origModel: Aadl,
                                    options: HamrCli.CodegenOption,
                                    origTypes: AadlTypes,
                                    origSymbolTable: SymbolTable,
                                    origStore: Store,
                                    reporter: Reporter): Option[(Store, Aadl, AadlTypes, SymbolTable)] = {
    // Inject and wire one monitor per name: size-1 for the component-level gumbo
    // monitor, one per composition for the sys-assert monitor (design D8,
    // approach (i)). Setting KEY_UserLandMonitorPlugin_Model_Transformed
    // replicates the side effect of the prior super[UserLandMonitorPlugin].
    // handleModelTransform call. Each iteration re-resolves, so the shared
    // source-side sv_ ports (guarded by existingThreadFeatureNames against the
    // current symbol table) are created on the first iteration and reused after.
    var localStore: Store = origStore + keyModelTransformed ~> BoolValue(T) +
      UserLandMonitorPlugin.KEY_UserLandMonitorPlugin_Model_Transformed ~> BoolValue(T)
    var curModel = origModel
    var curTypes = origTypes
    var curSymbolTable = origSymbolTable

    for (mName <- monitorNames(origSymbolTable)) {
      val sysPath = curModel.components(0).identifier.name
      val mProcessPath = monitorProcessPathNamed(sysPath, mName)
      val mThreadPath = monitorThreadPathNamed(sysPath, mName)

      // monitor names are unique (gumbo_monitor; sys_<composition id>_monitor per
      // composition), so each monitor's crate drops the thread id's
      // <..>_process_<..>_thread suffix (crates/<monitorName>); only crate-level
      // names (crates/ dir, Cargo package, staticlib) are affected
      localStore = StoreUtil.putCrateNameOverride(mThreadPath, mName, localStore)

      injectMonitorPDNamed(curModel, mProcessPath, mThreadPath, options, curSymbolTable, localStore, reporter) match {
        case Some((s, m, t, st)) =>
          localStore = s
          curModel = m
          curTypes = t
          curSymbolTable = st
        case _ => return None()
      }

      wireMonitorStateVars(curModel, options, curSymbolTable, mProcessPath, mThreadPath, localStore, reporter) match {
        case Some((s, m, t, st)) =>
          localStore = s
          curModel = m
          curTypes = t
          curSymbolTable = st
        case _ => return None()
      }
    }

    return Some((localStore, curModel, curTypes, curSymbolTable))
  }

  // Wires each source thread's state-variable (sv_) ports to the given monitor:
  // source-side ports are created once (guarded by existingThreadFeatureNames
  // against the passed symbol table) and the monitor-side ports, delegations,
  // fan-out connections, and connection instances are created for this monitor.
  // Factored out of handleModelTransform so each monitor (one per composition
  // for the sys-assert monitor, design D8 (i)) is wired in turn.
  def wireMonitorStateVars(model: Aadl,
                           options: HamrCli.CodegenOption,
                           symbolTable: SymbolTable,
                           monitorProcessPath: IdPath,
                           monitorThreadPath: IdPath,
                           store: Store,
                           reporter: Reporter): Option[(Store, Aadl, AadlTypes, SymbolTable)] = {
        var localStore = store

        val system = model.components(0)
        val systemPath = system.identifier.name

        var updatedSubComponents: ISZ[ir.Component] = system.subComponents
        var additionalMonitorThreadFeatures: ISZ[ir.Feature] = ISZ()
        var additionalMonitorProcessFeatures: ISZ[ir.Feature] = ISZ()
        var additionalMonitorProcessConnections: ISZ[ir.Connection] = ISZ()
        var systemFanOutConnections: ISZ[ir.Connection] = ISZ()
        var systemConnectionInstances: ISZ[ir.ConnectionInstance] = ISZ()

        // Track which source threads already have sv_ ports (from a prior
        // monitor plugin's transform). These are shared across monitors.
        val existingThreadFeatureNames: Set[String] = {
          var s = Set.empty[String]
          for (thread <- symbolTable.getThreads()) {
            for (f <- thread.component.features) {
              s = s + CommonUtil.getLastName(f.identifier)
            }
          }
          s
        }

        // Track which ports the current monitor thread already has (from a
        // prior plugin that shares the same monitor thread, if any)
        val existingMonitorFeatureNames: Set[String] = {
          var s = Set.empty[String]
          symbolTable.componentMap.get(monitorThreadPath) match {
            case Some(monThread) =>
              for (f <- monThread.component.features) {
                s = s + CommonUtil.getLastName(f.identifier)

              }
            case _ =>
          }
          s
        }

        for (thread <- symbolTable.getThreads()) {
          val stateVars = getStateVars(thread.path, symbolTable)
          if (stateVars.nonEmpty) {
            val srcProcess = thread.getParent(symbolTable)

            var additionalThreadFeatures: ISZ[ir.Feature] = ISZ()
            var additionalProcessFeatures: ISZ[ir.Feature] = ISZ()
            var additionalProcessConnections: ISZ[ir.Connection] = ISZ()

            for (sv <- stateVars) {
              val svPortName = GumboMonitorPlugin.stateVarPortName(sv.name)
              val monPortName = GumboMonitorPlugin.monitorStateVarPortName(MicrokitUtil.getComponentIdPath(thread), sv.name)
              val classifier = Some(ir.Classifier(sv.classifier))
              val threadPortPath: ISZ[String] = thread.path :+ svPortName
              val processPortPath: ISZ[String] = srcProcess.path :+ svPortName

              // Thread-side and process-side sv_ ports are shared across monitor instances and
              // normally created already by StateVarPortsPlugin -- only add them if missing
              if (!existingThreadFeatureNames.contains(svPortName)) {
                val (tf, pf, deleg) = StateVarPortsPlugin.sourcePortElements(thread.path, srcProcess.path, sv)
                localStore = StoreUtil.addSyntheticElement(threadPortPath, localStore)
                additionalThreadFeatures = additionalThreadFeatures :+ tf
                additionalProcessFeatures = additionalProcessFeatures :+ pf
                additionalProcessConnections = additionalProcessConnections :+ deleg
              }

              // Monitor-side ports, delegations, fan-out connections, and
              // connection instances — skip if a prior monitor plugin already
              // added them to this monitor thread
              if (!existingMonitorFeatureNames.contains(monPortName)) {

                // Input data port on monitor thread
                val monitorThreadPortPath: ISZ[String] = monitorThreadPath :+ monPortName

                // Input data port on monitor process
                val monitorProcessPortPath: ISZ[String] = monitorProcessPath :+ monPortName

                additionalMonitorThreadFeatures = additionalMonitorThreadFeatures :+ ir.FeatureEnd(
                  identifier = ir.Name(name = monitorThreadPortPath, pos = None()),
                  direction = ir.Direction.In,
                  category = ir.FeatureCategory.DataPort,
                  classifier = classifier,
                  properties = ISZ(),
                  uriFrag = "")

                additionalMonitorProcessFeatures = additionalMonitorProcessFeatures :+ ir.FeatureEnd(
                  identifier = ir.Name(name = monitorProcessPortPath, pos = None()),
                  direction = ir.Direction.In,
                  category = ir.FeatureCategory.DataPort,
                  classifier = classifier,
                  properties = ISZ(),
                  uriFrag = "")

                // Delegation: monitorProcess.port → monitorThread.port (In-to-In going down)
                val monitorDelegConnName: ISZ[String] = monitorProcessPath :+ s"deleg_${monPortName}"
                additionalMonitorProcessConnections = additionalMonitorProcessConnections :+
                  ir.Connection(
                    name = ir.Name(name = monitorDelegConnName, pos = None()),
                    src = ISZ(ir.EndPoint(
                      component = ir.Name(name = monitorProcessPath, pos = None()),
                      feature = Some(ir.Name(name = monitorProcessPortPath, pos = None())),
                      direction = Some(ir.Direction.In))),
                    dst = ISZ(ir.EndPoint(
                      component = ir.Name(name = monitorThreadPath, pos = None()),
                      feature = Some(ir.Name(name = monitorThreadPortPath, pos = None())),
                      direction = Some(ir.Direction.In))),
                    kind = ir.ConnectionKind.Port,
                    isBiDirectional = F,
                    connectionInstances = ISZ(),
                    properties = ISZ(),
                    uriFrag = "")

                // System-level fan-out: srcProcess.svPort → monitorProcess.port
                val systemFanOutConnName: ISZ[String] = systemPath :+ s"sv_mon_${monPortName}"
                systemFanOutConnections = systemFanOutConnections :+
                  ir.Connection(
                    name = ir.Name(name = systemFanOutConnName, pos = None()),
                    src = ISZ(ir.EndPoint(
                      component = ir.Name(name = srcProcess.path, pos = None()),
                      feature = Some(ir.Name(name = processPortPath, pos = None())),
                      direction = Some(ir.Direction.Out))),
                    dst = ISZ(ir.EndPoint(
                      component = ir.Name(name = monitorProcessPath, pos = None()),
                      feature = Some(ir.Name(name = monitorProcessPortPath, pos = None())),
                      direction = Some(ir.Direction.In))),
                    kind = ir.ConnectionKind.Port,
                    isBiDirectional = F,
                    connectionInstances = ISZ(),
                    properties = ISZ(),
                    uriFrag = "")

                // ConnectionInstance: srcThread.svPort → monitorThread.port
                val connInstNameStr: String =
                  st"${(threadPortPath, ".")} -> ${(monitorThreadPortPath, ".")}".render
                systemConnectionInstances = systemConnectionInstances :+
                  ir.ConnectionInstance(
                    name = ir.Name(name = ISZ(connInstNameStr), pos = None()),
                    src = ir.EndPoint(
                      component = ir.Name(name = thread.path, pos = None()),
                      feature = Some(ir.Name(name = threadPortPath, pos = None())),
                      direction = Some(ir.Direction.Out)),
                    dst = ir.EndPoint(
                      component = ir.Name(name = monitorThreadPath, pos = None()),
                      feature = Some(ir.Name(name = monitorThreadPortPath, pos = None())),
                      direction = Some(ir.Direction.In)),
                    kind = ir.ConnectionKind.Port,
                    connectionRefs = ISZ(
                      ir.ConnectionReference(
                        name = ir.Name(name = systemFanOutConnName, pos = None()),
                        context = ir.Name(name = systemPath, pos = None()),
                        isParent = T),
                      ir.ConnectionReference(
                        name = ir.Name(name = monitorDelegConnName, pos = None()),
                        context = ir.Name(name = monitorProcessPath, pos = None()),
                        isParent = F)),
                    properties = ISZ())
              } // end if (!existingFeatureNames.contains(monPortName))
            }

            // Update the source thread and process with the new state var ports
            updatedSubComponents = StateVarPortsPlugin.updateThreadInModel(
              subComponents = updatedSubComponents,
              processPath = srcProcess.path,
              threadPath = thread.path,
              additionalThreadFeatures = additionalThreadFeatures,
              additionalProcessFeatures = additionalProcessFeatures,
              additionalProcessConnections = additionalProcessConnections)
          }
        }

        // Update the monitor process with the new state var ports
        updatedSubComponents = updateMonitorProcess(
          subComponents = updatedSubComponents,
          monitorProcessPath = monitorProcessPath,
          monitorThreadPath = monitorThreadPath,
          additionalMonitorThreadFeatures = additionalMonitorThreadFeatures,
          additionalMonitorProcessFeatures = additionalMonitorProcessFeatures,
          additionalMonitorProcessConnections = additionalMonitorProcessConnections)

        val updatedSystem = system(
          subComponents = updatedSubComponents,
          connections = system.connections ++ systemFanOutConnections,
          connectionInstances = system.connectionInstances ++ systemConnectionInstances)
        val updatedModel = model(components = ISZ(updatedSystem))

        if (!reporter.hasError) {
          val reResult = ModelUtil.resolve(updatedModel, updatedModel.components(0).identifier.pos, "", options, localStore, reporter)
          localStore = reResult._2
          if (reResult._1.nonEmpty) {
            return Some((localStore, reResult._1.get.model, reResult._1.get.types, reResult._1.get.symbolTable))
          }
        }
        return None()
  }


  // The plugin's handle method executes in 2 phases, each gated by a store key
  // so it runs exactly once per phase. Multiple phases are needed because each
  // depends on contributions from other plugins that run between phases.  The
  // thread side of state-variable observation (is_monitoring_enabled() and the
  // guarded put_sv_* methods) is StateVarPortsPlugin's, shared with system testing.
  //
  // Phase 2 (UserLand): Runs after the connection store is ready. Delegates to
  //   UserLandMonitorPlugin.handle to inject the monitor protection domain, its
  //   channels, and shared memory regions into the Microkit system description.
  //
  // Phase 3 (Monitor Method): Runs once ContractObserverPlugin has generated the observers
  //   crate (after GumboXRustPlugin, or without it when nothing has contracts) and
  //   CRustComponentPlugin has produced its contributions. Modifies the monitor thread's
  //   Rust ComponentContributions to add scheduling state fields to the struct, update
  //   new() and timeTriggered(), and append the monitor method with the per-component
  //   contract checking dispatch logic (see handleMonitorMethod).
  @pure override def canHandle(model: Aadl, options: HamrCli.CodegenOption, types: AadlTypes,
                               symbolTable: SymbolTable, store: Store, reporter: Reporter): B = {

    val commonBase =
      options.platform == HamrCli.CodegenHamrPlatform.Microkit &&
        !isDisabled(store) &&
        !reporter.hasError &&
        options.runtimeMonitoring &&
        haveHandledModelTransform(store)

    if (!commonBase) {
      return F
    } else {
      val canDoUserLandHandle: B =
        !hasHandled(store) &&
          canHandleHelper(model, options, types, symbolTable, store, reporter)

      val canDoMonitorMethod: B =
        !haveHandledMonitorMethod(store) &&
          ContractObserverPlugin.hasObservers(store) &&
          CRustComponentPlugin.hasCRustComponentContributions(store)

      return canDoUserLandHandle || canDoMonitorMethod
    }
  }

  @pure override def handle(model: Aadl, options: HamrCli.CodegenOption, types: AadlTypes,
                            symbolTable: SymbolTable, store: Store, reporter: Reporter): (Store, ISZ[Resource]) = {
    var localStore: Store = store
    var resources: ISZ[Resource] = ISZ()

    if (!hasHandled(localStore) &&
      canHandleHelper(model, options, types, symbolTable, localStore, reporter)) {
      localStore = localStore + keyModelHandled ~> BoolValue(T)

      // delegate to UserLandMonitorPlugin.handle to inject the monitor protection domain, its
      // channels, and shared memory regions into the Microkit system description.
      val s = super[UserLandMonitorPlugin].handle(model, options, types, symbolTable, localStore, reporter)

      localStore = s._1
      resources = resources ++ s._2
    }

    if (!haveHandledMonitorMethod(localStore) &&
      ContractObserverPlugin.hasObservers(localStore) &&
      CRustComponentPlugin.hasCRustComponentContributions(localStore)) {
      val r = handleMonitorMethod(model, options, types, symbolTable, localStore, reporter)
      localStore = r._1
      resources = resources ++ r._2
    }

    return (localStore, resources)
  }

  // Phase 3: Modifies the monitor thread's Rust ComponentContributions.  The scheduling
  // scaffolding is always added: the sync struct field (MonitorSync, which holds the
  // prev/next user channel tables the module-level buildUserChannelTables fills), the
  // MonitorRun/MonitorSync/RunSink items (monitorSyncItems), a timeTriggered() that starts
  // every run with self.sync.begin(api), and the MonitorView/LogSink adapter over the
  // monitor's API.  The GUMBO layer -- the shared ComponentContracts, the call
  // self.gumbo_monitor(api, &run), and the gumbo_monitor method, which dispatches on
  // prev_user_ch to check post-conditions and on next_user_ch to capture pre-state -- is
  // added only when some thread has contracts GUMBOX compiled (hasComponentLayer).  A
  // monitor that does not require it (requiresComponentLayer: the sys-assert monitor)
  // builds its own method on the scaffolding with monitorFn, so a composition is monitored
  // whether or not its threads have contracts.
  // The contract checks themselves live in crates/observers (ContractObserverPlugin): this
  // monitor only locates itself in the schedule -- which thread just yielded, which runs
  // next, whether this is its first run, and whether it is in step with the schedule --
  // and hands those to the shared ComponentContracts, reading through the monitor's own
  // API (MonitorView) and logging through RunSink, which is LogSink except while the
  // monitor re-synchronizes.
  @pure def handleMonitorMethod(model: Aadl, options: HamrCli.CodegenOption, types: AadlTypes,
                                symbolTable: SymbolTable, store: Store, reporter: Reporter): (Store, ISZ[Resource]) = {
    var localStore: Store = store + keyMonitorMethod ~> BoolValue(T)

    val info = ContractObserverPlugin.getInfo(localStore).get
    val obs = ContractObserverPlugin.crateName
    val gumboLayer: B = info.hasComponentLayer

    if (gumboLayer || !requiresComponentLayer) {
      // One monitor component per name: size-1 for the gumbo monitor, one per
      // composition for the sys-assert monitor (design D8, approach (i)).
      // Re-fetch contributions each iteration since the prior iteration updated
      // a (different) monitor component.
      for (monitorName <- monitorNames(symbolTable)) {
      val monitorThreadPath: ISZ[String] = monitorThreadPathNamed(symbolTable.rootSystem.path, monitorName)
      val contributions = CRustComponentPlugin.getCRustComponentContributions(localStore)
      contributions.componentContributions.get(monitorThreadPath) match {
        case Some(monitorContrib) =>
          // Plain-Rust (non-Verus) monitors get no external_body directive.
          val externalBodyAttr: String =
            if (!getMonitorGenProfile.verusVerified) ""
            else if (options.verusAttributeSyntax) "#[verus_verify(external_body)]"
            else "#[verifier::external_body]"

          val monitorThread = symbolTable.componentMap.get(monitorThreadPath).get.asInstanceOf[AadlThread]
          val monitorThreadId = MicrokitUtil.getComponentIdPath(monitorThread)
          val appApiType = CRustApiPlugin.applicationApiType(monitorThread)

          // The GUMBO layer's run.  MonitorSync::begin has already placed the run in the
          // schedule and read everything its checks read (see monitorSyncItems).
          val gumboMonitorBody: ST =
            st"""let idx = run.idx;
                |let mut view = MonitorView { api: api, focus: None };
                |let mut sink = RunSink { quiet: run.quiet };
                |
                |if !run.coherent {
                |  // What this run read may not describe its own slot: none of it is used, and no
                |  // saved pre-state is trusted
                |  self.components.forget();
                |  if run.first {
                |    init_checked();
                |  }
                |  return;
                |}
                |
                |// Whether every thread dispatched before this slot completed: the scheduler
                |// publishes the previous one's channel once it has, 0 while it is still running,
                |// and how many dispatches of any thread are still running.  A thread that overran
                |// its slot -- the previous one, or an earlier one still running past later slots --
                |// is still writing what this run would read.
                |let prev_ch = self.sync.prev_user_ch[idx];
                |let prev_running = run.state.last_yielded_ch != prev_ch;
                |let overran = !run.first && prev_ch != 0 && (prev_running || run.state.outstanding != 0);
                |
                |if run.first {
                |  // First compute phase, check initialization guarantees -- unless the monitor
                |  // started late, when threads may already have computed
                |  if run.in_step {
                |    self.components.on_init(&mut view, &mut sink);
                |  }
                |  init_checked();
                |} else if !run.in_step {
                |  // A slot of this monitor went by unrun: completions went unobserved, so no saved
                |  // pre-state describes what completes from here
                |  self.components.forget();
                |} else if overran {
                |  // Its completion is not checked, and no saved pre-state describes what runs from
                |  // here: every one is dropped, so each thread's next completion is skipped
                |  match thread_of(prev_ch) {
                |    Some(prev) if prev_running =>
                |      log::warn!("*** OVERRUN: {:?} did not complete within its slot: its completion is not checked ***", prev),
                |    _ =>
                |      log::warn!("*** OVERRUN: an earlier thread is still running past its slot: completions are not checked until it finishes ***"),
                |  }
                |  self.components.forget();
                |} else if let Some(prev) = thread_of(prev_ch) {
                |  // the thread that just yielded: check its post-condition
                |  self.components.on_complete(prev, &mut view, &mut sink);
                |}
                |
                |// the thread that runs next: save its pre-state, check its pre-condition -- unless
                |// the overran thread may still be writing what it reads
                |if !overran {
                |  if let Some(next) = thread_of(self.sync.next_user_ch[idx]) {
                |    self.components.on_dispatch(next, &mut view, &mut sink);
                |  }
                |}"""

          @strictpure def field(name: String, ty: ISZ[String]): RAST.Item =
            RAST.StructField(visibility = RAST.Visibility.Private, isGhost = F,
              ident = RAST.IdentString(name), fieldType = RAST.TyPath(ISZ(ty), None()))

          // Scheduling state struct fields -- where the monitor stands in the schedule, shared
          // by both layers -- and the shared contract checks
          val schedFields: ISZ[RAST.Item] =
            ISZ(field("sync", ISZ("MonitorSync"))) ++
              (if (gumboLayer) ISZ(field("components", ISZ(obs, "components", "ComponentContracts"))) else ISZ[RAST.Item]())

          val updatedStruct = monitorContrib.appStructDef(
            items = monitorContrib.appStructDef.items ++ schedFields)

          // Initializer values for new()
          val allInits: ISZ[ST] =
            ISZ(st"sync: MonitorSync::new(),") ++
              (if (gumboLayer) ISZ(st"components: $obs::components::ComponentContracts::new(),") else ISZ[ST]())

          // Update impl: replace new() and timeTriggered bodies -- a run starts by placing
          // itself in the schedule, then runs each layer -- and, with the GUMBO layer,
          // append the gumbo_monitor method
          val existingImpl = monitorContrib.appStructImpl.asInstanceOf[RAST.ImplBase]
          var updatedImplItems: ISZ[RAST.Item] = ISZ()
          for (item <- existingImpl.items) {
            item match {
              case fn: RAST.FnImpl =>
                if (fn.sig.ident.prettyST.render == "new") {
                  updatedImplItems = updatedImplItems :+ fn(
                    body = Some(RAST.MethodBody(ISZ(RAST.BodyItemSelf(allInits)))))
                } else if (fn.sig.ident.prettyST.render == "timeTriggered") {
                  val runLayers: ISZ[RAST.BodyItem] =
                    if (gumboLayer) ISZ(RAST.BodyItemST(st"self.gumbo_monitor(api, &run);"))
                    else ISZ()
                  val runStart: ISZ[RAST.BodyItem] = ISZ(RAST.BodyItemST(st"let run = self.sync.begin(api);"))
                  updatedImplItems = updatedImplItems :+ fn(
                    body = Some(RAST.MethodBody(runStart ++ runLayers)))
                } else {
                  updatedImplItems = updatedImplItems :+ item
                }
              case _ =>
                updatedImplItems = updatedImplItems :+ item
            }
          }
          if (gumboLayer) {
            updatedImplItems = updatedImplItems :+
              monitorFn(options, monitorThreadId, appApiType, "gumbo_monitor", gumboMonitorBody)
          }

          val updatedImpl = existingImpl(items = updatedImplItems)

          val buildUserChannelTablesFn = RAST.ItemST(
            st"""// For each timeslice index, finds the nearest preceding and following user
                |// partition channels. This lets the monitor know which thread just yielded
                |// (prev) and which will run next (next) so it can check post-conditions
                |// and capture pre-state at the right time.
                |$externalBodyAttr
                |pub fn buildUserChannelTables(
                |  sched: &hamr::Schedule,
                |  prev: &mut hamr::ScheduleChannels,
                |  next: &mut hamr::ScheduleChannels)
                |{
                |  let n = sched.num_timeslices as usize;
                |  for i in 0..n {
                |    let mut found_prev = false;
                |    let mut found_next = false;
                |    for offset in 1..n {
                |      if !found_prev {
                |        let backward = (i + n - offset) % n;
                |        if sched.is_user_partition[backward] {
                |          prev[i] = sched.timeslice_ch[backward];
                |          found_prev = true;
                |        }
                |      }
                |      if !found_next {
                |        let forward = (i + offset) % n;
                |        if sched.is_user_partition[forward] {
                |          next[i] = sched.timeslice_ch[forward];
                |          found_next = true;
                |        }
                |      }
                |      if found_prev && found_next {
                |        break;
                |      }
                |    }
                |  }
                |}""")

          val adapters = RAST.ItemST(ContractObserverPlugin.monitorAdapterItems(monitorThreadId, appApiType, info))

          val updatedContrib = monitorContrib(
            appStructDef = updatedStruct,
            appStructImpl = updatedImpl,
            moduleLevelEntries = monitorContrib.moduleLevelEntries :+ buildUserChannelTablesFn :+
              RAST.ItemST(GumboMonitorPlugin.monitorSyncItems(monitorThreadId, appApiType)) :+ adapters,
            crateDependencies = monitorContrib.crateDependencies :+ ContractObserverPlugin.crateDependency)

          localStore = CRustComponentPlugin.putComponentContributions(
            contributions.replaceComponentContributions(
              contributions.componentContributions + monitorThreadPath ~> updatedContrib),
            localStore)

        case _ =>
      }
      }
    }

    return (localStore, ISZ())
  }

  /** Whether this monitor needs the GUMBO layer (thread contracts GUMBOX compiled) to have
    * anything to check: the GUMBO monitor does, the sys-assert monitor does not. */
  @strictpure def requiresComponentLayer: B = T

  /** A monitor method `fnName(&mut self, api: &mut <application API><API>, run: &MonitorRun)`
    * with `body`: the shape of gumbo_monitor and of the sys-assert monitor's
    * sys_assert_monitor, each handed the run MonitorSync::begin placed in the schedule. */
  @pure def monitorFn(options: HamrCli.CodegenOption, monitorThreadId: String, appApiType: String,
                      fnName: String, body: ST): RAST.FnImpl = {
    // Plain-Rust (non-Verus) monitors get no external_body directive.
    val monitorVerus: B = getMonitorGenProfile.verusVerified
    val externalBodyAttrContent: ST =
      if (options.verusAttributeSyntax) st"verus_verify(external_body)"
      else st"verifier::external_body"
    val externalBodyAttributes: ISZ[RAST.Attribute] =
      if (!monitorVerus) ISZ()
      else ISZ(RAST.AttributeST(inner = F, content = externalBodyAttrContent))
    return RAST.FnImpl(
      sig = RAST.FnSig(
        ident = RAST.IdentString(fnName),
        generics = Some(RAST.Generics(ISZ(RAST.GenericParam(
          ident = RAST.IdentString("API"),
          attributes = ISZ(),
          bounds = RAST.GenericBoundFixMe(st"${monitorThreadId}_Full_Api"))))),
        fnDecl = RAST.FnDecl(
          inputs = ISZ(
            RAST.ParamFixMe(st"&mut self"),
            RAST.ParamImpl(
              ident = RAST.IdentString("api"),
              kind = RAST.TyRef(None(), RAST.MutTy(
                ty = RAST.TyPath(ISZ(ISZ(appApiType), ISZ("API")), None()), mutbl = RAST.Mutability.Mut))),
            RAST.ParamFixMe(st"run: &MonitorRun")),
          outputs = RAST.FnRetTyDefault()),
        verusHeader = None(), fnHeader = RAST.FnHeader(F)),
      comments = ISZ(), attributes = externalBodyAttributes, visibility = RAST.Visibility.Public, meta = ISZ(),
      verusAttributeSyntax = options.verusAttributeSyntax && monitorVerus, contract = None(),
      body = Some(RAST.MethodBody(ISZ(RAST.BodyItemST(body)))))
  }

  @pure override def canFinalizeMicrokit(model: Aadl, options: HamrCli.CodegenOption, types: AadlTypes,
                                         symbolTable: SymbolTable, store: Store, reporter: Reporter): B = {
    return (
      !reporter.hasError &&
        !isDisabled(store) &&
        GumboMonitorPlugin.getRustMonitoringStore(store).nonEmpty &&
        CRustComponentPlugin.hasCRustComponentContributions(store) &&
        store.contains(s"FINALIZED_DefaultCRustComponentPlugin") &&
        !haveRustFinalized(store))
  }

  // The GUMBOX and container modules the monitor crates used to carry in src/gumbox now
  // live in crates/observers (ContractObserverPlugin), shared with the test controller.
  // Nothing here writes a crate's src/lib.rs either: the observation points that post
  // state vars to shared memory are contributed to CRustComponentPlugin during handle.
  @pure override def finalizeMicrokit(model: Aadl, options: HamrCli.CodegenOption, types: AadlTypes,
                                      symbolTable: SymbolTable, store: Store, reporter: Reporter): (Store, ISZ[Resource]) = {
    return (store + keyRustFinalized ~> BoolValue(T), ISZ())
  }

  @pure def getStateVars(threadPath: ISZ[String], symbolTable: SymbolTable): ISZ[GclStateVar] = {
    symbolTable.annexClauseInfos.get(threadPath) match {
      case Some(clauses) =>
        for (clause <- clauses) {
          clause match {
            case gclInfo: GclAnnexClauseInfo =>
              return gclInfo.annex.state
            case _ =>
          }
        }
        return ISZ()
      case _ => return ISZ()
    }
  }

  @pure def updateMonitorProcess(subComponents: ISZ[ir.Component],
                                 monitorProcessPath: ISZ[String],
                                 monitorThreadPath: ISZ[String],
                                 additionalMonitorThreadFeatures: ISZ[ir.Feature],
                                 additionalMonitorProcessFeatures: ISZ[ir.Feature],
                                 additionalMonitorProcessConnections: ISZ[ir.Connection]): ISZ[ir.Component] = {
    var result: ISZ[ir.Component] = ISZ()
    for (comp <- subComponents) {
      if (comp.identifier.name == monitorProcessPath) {
        var updatedSubs: ISZ[ir.Component] = ISZ()
        for (sub <- comp.subComponents) {
          if (sub.identifier.name == monitorThreadPath) {
            updatedSubs = updatedSubs :+ sub(features = sub.features ++ additionalMonitorThreadFeatures)
          } else {
            updatedSubs = updatedSubs :+ sub
          }
        }
        result = result :+ comp(
          features = comp.features ++ additionalMonitorProcessFeatures,
          subComponents = updatedSubs,
          connections = comp.connections ++ additionalMonitorProcessConnections)
      } else {
        result = result :+ comp
      }
    }
    return result
  }
}

@datatype class DefaultGumboMonitorPlugin extends GumboMonitorPlugin {

  val name: String = "DefaultGumboMonitorPlugin"
}
