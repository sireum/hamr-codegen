// #Sireum
package org.sireum.hamr.codegen.microkit.plugins.gumbo

import org.sireum._
import org.sireum.hamr.codegen.common.CommonUtil._
import org.sireum.hamr.codegen.common.resolvers.GclResolver
import org.sireum.hamr.codegen.common.sysvc.{ScheduleNextRel, VCGenerator}
import org.sireum.hamr.codegen.common.containers.Resource
import org.sireum.hamr.codegen.common.symbols.{AadlThread, SymbolTable}
import org.sireum.hamr.codegen.common.templates.CommentTemplate
import org.sireum.hamr.codegen.common.types.AadlTypes
import org.sireum.hamr.codegen.common.util.{HamrCli, ResourceUtil}
import org.sireum.hamr.codegen.microkit.plugins.rust.apis.CRustApiPlugin
import org.sireum.hamr.codegen.microkit.plugins.rust.component.CRustComponentPlugin
import org.sireum.hamr.codegen.microkit.plugins.rust.types.CRustTypePlugin
import org.sireum.hamr.codegen.microkit.util.MicrokitUtil
import org.sireum.hamr.codegen.microkit.{rust => RAST}
import org.sireum.hamr.ir.{Aadl, GclBodyMethod, GclComposition, GclSpecMethod}
import org.sireum.message.Reporter

object GumboSysAssertMonitorPlugin {


  @strictpure def hasCompositions(symbolTable: SymbolTable): B =
    VCGenerator.hasCompositions(symbolTable)

  @strictpure def getCompositions(symbolTable: SymbolTable): ISZ[GclComposition] =
    VCGenerator.getCompositions(symbolTable)

  // The per-composition monitor name: sys_<id>_monitor -- composition-first so a
  // composition's artifacts (sys_<id>_proof, sys_<id>_monitor) group together. Each
  // composition gets its own monitor component/crate (design D8, approach (i)); the
  // id-derived name feeds the PD process/thread paths, the sys_<id>_monitor.{meta.py,mk}
  // bundle, the per-composition store sub-keys, and (via the crate-name override
  // registered at model transform) the monitor's crates/sys_<id>_monitor crate -- the
  // name is unique per composition, so the crate does not need the thread id's longer
  // <..>_process_<..>_thread suffix.
  @strictpure def monitorNameForComposition(id: String): String =
    s"sys_${id}_monitor"

}

// Extends GumboMonitorPlugin to create a separate monitor protection domain for
// system-level assertion checking based on the composition schema. Inherits all phases
// from GumboMonitorPlugin — each plugin instance gets its own store key namespace
// via getMonitorName, so the two monitors operate independently. Overrides
// handleMonitorMethod to generate the sys assert dispatch logic derived from
// the schedule's Petri net walk. Activates when the root system implementation has a
// composition in its GUMBO subclause, whether or not any thread has contracts: the system
// layer reads ports and state variables, not the threads' contracts.
@sig trait GumboSysAssertMonitorPlugin extends GumboMonitorPlugin {

  @strictpure override def getMonitorName: String = "sys_assert_monitor"

  // One monitor per composition (design D8, approach (i)): each phase loops over
  // these names. getMonitorName above remains the plugin's lifecycle/store-key
  // namespace; the per-composition artifacts use these id-derived names.
  @strictpure override def monitorNames(symbolTable: SymbolTable): ISZ[String] =
    for (c <- GumboSysAssertMonitorPlugin.getCompositions(symbolTable))
      yield GumboSysAssertMonitorPlugin.monitorNameForComposition(c.id)

  @pure override def canHandleModelTransform(model: Aadl,
                                              options: HamrCli.CodegenOption,
                                              types: AadlTypes,
                                              symbolTable: SymbolTable,
                                              store: Store,
                                              reporter: Reporter): B = {
    // not super's gate: that one asks for thread contracts, which the system layer does not need
    return (
      canHandleModelTransformHelper(model, options, types, symbolTable, store, reporter) &&
        GumboSysAssertMonitorPlugin.hasCompositions(symbolTable) &&
        !haveHandledModelTransform(store))
  }

  // The scheduling scaffolding is enough: with no thread contracts the monitor checks the
  // compositions alone.
  @strictpure override def requiresComponentLayer: B = F


  @pure override def canHandle(model: Aadl, options: HamrCli.CodegenOption, types: AadlTypes,
                                symbolTable: SymbolTable, store: Store, reporter: Reporter): B = {
    return super.canHandle(model, options, types, symbolTable, store, reporter) &&
      GumboSysAssertMonitorPlugin.hasCompositions(symbolTable)
  }

  // The workflow-net walk and the system assertions live in crates/observers
  // (ContractObserverPlugin, one SysAssert_<id> per composition); this monitor locates
  // itself in the schedule and hands the thread that just yielded to it.
  @pure override def handleMonitorMethod(model: Aadl, options: HamrCli.CodegenOption, types: AadlTypes,
                                          symbolTable: SymbolTable, store: Store, reporter: Reporter): (Store, ISZ[Resource]) = {

    val (parentStore, parentResources) = super.handleMonitorMethod(model, options, types, symbolTable, store, reporter)

    var localStore = parentStore

    val compositions = GumboSysAssertMonitorPlugin.getCompositions(symbolTable)
    if (compositions.isEmpty) {
      return (localStore, parentResources)
    }

    val obs = ContractObserverPlugin.crateName

    // One monitor component per composition (design D8, approach (i)): each
    // composition's dispatch/check body is baked into its own id-named monitor
    // component (sys_assert_<id>_monitor). Re-fetch the contributions each
    // iteration since the prior iteration updated a (different) monitor component.
    for (composition <- compositions) {
      val monitorName = GumboSysAssertMonitorPlugin.monitorNameForComposition(composition.id)
      val monitorThreadPath: ISZ[String] = monitorThreadPathNamed(symbolTable.rootSystem.path, monitorName)
      val contributions = CRustComponentPlugin.getCRustComponentContributions(localStore)
      contributions.componentContributions.get(monitorThreadPath) match {
      case Some(monitorContrib) =>
        val existingImpl = monitorContrib.appStructImpl.asInstanceOf[RAST.ImplBase]
        val sysType: String =
          s"$obs::${ContractObserverPlugin.sysAssertModuleName(composition.id)}::${ContractObserverPlugin.sysAssertTypeName(composition.id)}"
        // this composition's index among the model's, for SystemView::frame_ended
        val compIdx: Z = ops.ISZOps(ContractObserverPlugin.getInfo(localStore).get.compositionIds).indexOf(composition.id)

        // The system layer's run.  MonitorSync::begin has already placed the run in the
        // schedule and read everything its checks read; the GUMBO layer, when there is one,
        // ran first on the same MonitorRun.
        val sysAssertBody: ST =
          st"""let idx = run.idx;
              |let mut view = MonitorView { api: api, focus: None };
              |let mut sink = RunSink { quiet: run.quiet };
              |
              |if run.first {
              |  // the schedule itself: reported whatever the monitor's timing
              |  $sysType::validate_schedule(self.sync.n, &self.sync.timeslice_ch,
              |    &self.sync.is_user_partition, thread_of, &mut LogSink);
              |}
              |
              |if !run.coherent {
              |  // What this run read may not describe its own slot: none of it is used, and the
              |  // marking no longer follows the hyperperiod
              |  self.sys_assert_suspended = true;
              |  return;
              |}
              |
              |if run.first {
              |  // First compute phase — initialize ready set and cascade -- suspended at once if the
              |  // monitor started late, when threads may already have computed
              |  self.sys_assert.on_init(&mut view, &mut sink);
              |  if !run.in_step {
              |    self.sys_assert_suspended = true;
              |  }
              |  if let Some(next) = thread_of(self.sync.next_user_ch[idx]) {
              |    note_dispatch(next);
              |    latch_received(next, &mut view);
              |  }
              |  return;
              |}
              |
              |// Whether every thread dispatched before this slot completed: the scheduler
              |// publishes the previous one's channel once it has, 0 while it is still running,
              |// and how many dispatches of any thread are still running
              |let prev_ch = self.sync.prev_user_ch[idx];
              |let prev_running = run.state.last_yielded_ch != prev_ch;
              |let overran = prev_ch != 0 && (prev_running || run.state.outstanding != 0);
              |
              |if !run.in_step {
              |  // A slot of this monitor went by unrun: completions went unobserved, so the marking
              |  // no longer follows the hyperperiod
              |  self.sys_assert_suspended = true;
              |} else if self.sys_assert_suspended {
              |  // Checking resumes at the start of a hyperperiod -- before its first user dispatch,
              |  // with nothing outstanding -- once the monitor is back in step.  After an overrun:
              |  // its late output reaches its consumers in the frame it ran in, which then mixes two
              |  // dispatches of the thread, so the next hyperperiod is the first clean one
              |  if run.frame_start && !overran && !run.quiet {
              |    self.sys_assert_suspended = false;
              |    $obs::SystemView::frame_ended(&mut view, $compIdx);
              |    self.sys_assert.restart_frame(&mut view, &mut sink);
              |    log::warn!("system assertions of composition ${composition.id} resumed");
              |  }
              |} else if overran {
              |  self.sys_assert_suspended = true;
              |  match thread_of(prev_ch) {
              |    Some(prev) if prev_running =>
              |      log::warn!("*** OVERRUN: {:?} did not complete within its slot: the system assertions of composition ${composition.id} are suspended until a hyperperiod with nothing outstanding ***", prev),
              |    _ =>
              |      log::warn!("*** OVERRUN: an earlier thread is still running past its slot: the system assertions of composition ${composition.id} are suspended until a hyperperiod with nothing outstanding ***"),
              |  }
              |} else if let Some(prev) = thread_of(prev_ch) {
              |  // the thread that just yielded: fire its transition and check the assertions
              |  producer_completed(prev);
              |  self.sys_assert.on_complete(prev, &mut view, &mut sink);
              |}
              |
              |// the thread that runs next: what it receives on an input a composition aliases is
              |// latched now, once the completion above has ended the frame if it was the last --
              |// so it belongs to the frame the thread runs in (the GUMBO layer read it earlier in
              |// this run; the per-run cache gives the same value)
              |if let Some(next) = thread_of(self.sync.next_user_ch[idx]) {
              |  note_dispatch(next);
              |  latch_received(next, &mut view);
              |}"""

        // Update impl: append sys_assert_monitor call to timeTriggered,
        // add the sys-assert field inits to new(), add sys_assert_monitor method
        var updatedImplItems: ISZ[RAST.Item] = ISZ()
        for (item <- existingImpl.items) {
          item match {
            case fn: RAST.FnImpl if fn.sig.ident.prettyST.render == "timeTriggered" =>
              val existingItems: ISZ[RAST.BodyItem] = fn.body match {
                case Some(mb) => mb.items
                case _ => ISZ()
              }
              // The scaffolding's body places the run in the schedule (MonitorSync::begin) and,
              // with the GUMBO layer, runs gumbo_monitor; the system layer runs after it
              updatedImplItems = updatedImplItems :+ fn(
                body = Some(RAST.MethodBody(existingItems :+ RAST.BodyItemST(st"self.sys_assert_monitor(api, &run);"))))
            case fn: RAST.FnImpl if fn.sig.ident.prettyST.render == "new" =>
              var updatedBodyItems: ISZ[RAST.BodyItem] = ISZ()
              fn.body match {
                case Some(mb) =>
                  for (bi <- mb.items) {
                    bi match {
                      case bis: RAST.BodyItemSelf =>
                        updatedBodyItems = updatedBodyItems :+ bis(items = bis.items :+
                          st"sys_assert: $sysType::new()," :+ st"sys_assert_suspended: false,")
                      case other =>
                        updatedBodyItems = updatedBodyItems :+ other
                    }
                  }
                case _ =>
              }
              updatedImplItems = updatedImplItems :+ fn(
                body = Some(RAST.MethodBody(updatedBodyItems)))
            case _ =>
              updatedImplItems = updatedImplItems :+ item
          }
        }

        // built on the scheduling scaffolding (channel tables, adapter), which the parent adds
        // whether or not the GUMBO layer is there
        val monitorThread = symbolTable.componentMap.get(monitorThreadPath).get.asInstanceOf[AadlThread]
        updatedImplItems = updatedImplItems :+ monitorFn(options, MicrokitUtil.getComponentIdPath(monitorThread),
          CRustApiPlugin.applicationApiType(monitorThread), "sys_assert_monitor", sysAssertBody)

        val updatedStruct = monitorContrib.appStructDef(
          items = monitorContrib.appStructDef.items :+
            RAST.StructField(
              visibility = RAST.Visibility.Private, isGhost = F,
              ident = RAST.IdentString("sys_assert"),
              fieldType = RAST.TyPath(ISZ(ISZ(sysType)), None())) :+
            // after a thread overran its slot, or the monitor fell out of step, until a clean
            // hyperperiod start
            RAST.StructField(
              visibility = RAST.Visibility.Private, isGhost = F,
              ident = RAST.IdentString("sys_assert_suspended"),
              fieldType = RAST.TyPath(ISZ(ISZ("bool")), None())))

        val updatedContrib = monitorContrib(
          appStructDef = updatedStruct,
          appStructImpl = existingImpl(items = updatedImplItems))

        localStore = CRustComponentPlugin.putComponentContributions(
          contributions.replaceComponentContributions(
            contributions.componentContributions + monitorThreadPath ~> updatedContrib),
          localStore)

      case _ =>
      }
    }

    return (localStore, parentResources)
  }
}

@datatype class DefaultGumboSysAssertMonitorPlugin extends GumboSysAssertMonitorPlugin {

  val name: String = "DefaultGumboSysAssertMonitorPlugin"
}
