// #Sireum
package org.sireum.hamr.codegen.microkit.plugins.linters

import org.sireum._
import org.sireum.hamr.codegen.common.CommonUtil
import org.sireum.hamr.codegen.common.CommonUtil.{Store, StoreValue}
import org.sireum.hamr.codegen.common.symbols._
import org.sireum.hamr.codegen.common.types.{AadlType, AadlTypes}
import org.sireum.hamr.codegen.common.util.HamrCli
import org.sireum.hamr.codegen.microkit.MicrokitCodegen
import org.sireum.hamr.codegen.microkit.plugins.{MicrokitLintPlugin, StoreUtil}
import org.sireum.hamr.codegen.microkit.plugins.rust.apis.CRustApiUtil
import org.sireum.hamr.codegen.microkit.types.MicrokitTypeUtil
import org.sireum.hamr.codegen.microkit.util.MicrokitUtil
import org.sireum.hamr.ir.{Aadl, ConnectionInstance, Direction}
import org.sireum.message.Reporter

object MicrokitLinterPlugin {
  val KEY_MicrokitLinter: String = "KEY_MicrokitLinter"

  @strictpure def getTouchedTypesOpt(store: Store): Option[TouchedTypes] = store.get(KEY_MicrokitLinter).asInstanceOf[Option[TouchedTypes]]

  @strictpure def getTouchedTypes(store: Store): TouchedTypes = getTouchedTypesOpt(store).get
}

@datatype class TouchedTypes(val orderedDependencies: ISZ[String],
                             val substitutionTypeMap: Map[String, AadlType]) extends StoreValue

@sig trait MicrokitLinterPlugin extends MicrokitLintPlugin {
  @pure override def validModel(model: Aadl, options: HamrCli.CodegenOption, types: AadlTypes,
                                symbolTable: SymbolTable, store: Store, reporter: Reporter): (Store, B) = {
    val modelPos = symbolTable.rootSystem.component.identifier.pos

    if (isDisabled(store)) {
      return (store, T)
    }
    var localStore = store

    val allProcesses = symbolTable.getProcesses()

    // getAllTouchedTypes also lints the touched types
    val touchedTypes = MicrokitTypeUtil.getAllTouchedTypes(types, symbolTable, options.maxStringSize, localStore, reporter)
    localStore = localStore + MicrokitLinterPlugin.KEY_MicrokitLinter ~>
      TouchedTypes(touchedTypes._1, touchedTypes._2)

    if (types.rawConnections) {
      reporter.error(modelPos, MicrokitCodegen.toolName, "Raw connections are not currently supported")
    }

    if (options.systemTesting && !MicrokitUtil.isMCS(options, symbolTable.rootSystem)) {
      // the test scheduler drives the user-land (MCS) scheduler, so a domain-scheduled
      // system gets no system-testing variant; say so rather than generate nothing silently
      reporter.warn(modelPos, CommonUtil.optionWarningKind,
        "--system-testing requires UserLand (MCS) scheduling, so no system-testing variant is generated for this domain-scheduled system")
    }

    val boundProcessors = symbolTable.getAllActualBoundProcessors()
    if (boundProcessors.size !=1) {
      reporter.error(modelPos, MicrokitCodegen.toolName, s"Model must contain exactly one actual bound processor, found ${boundProcessors.size}")
      return (localStore, F)
    }

    for (process <- allProcesses) {
      process.getBoundProcessor(symbolTable) match {
        case Some(x) =>
          val actualProcessor: AadlProcessor =
            x match {
              case avp: AadlVirtualProcessor =>
                symbolTable.getActualBoundProcessors(avp) match {
                  case ISZ(ap) => ap
                  case x if x.size > 1 =>
                    reporter.error(avp.component.identifier.pos, MicrokitCodegen.toolName, s"Only a single bound processor is supported but found ${x.size}")
                    return (localStore, F)
                  case _ =>
                    reporter.error(avp.component.identifier.pos, MicrokitCodegen.toolName, "Virtual processors must be bound to an actual processor")
                    return (localStore, F)
                }
              case ap: AadlProcessor => ap
            }
          if (actualProcessor.clockPeriodPs.isEmpty) {
            reporter.error(actualProcessor.component.identifier.pos, MicrokitCodegen.toolName, "Bound processors must be assigned a clock period.")
          }
          if (actualProcessor.framePeriodPs.isEmpty) {
            reporter.error(actualProcessor.component.identifier.pos, MicrokitCodegen.toolName, "Bound processors must be assigned a frame period.")
          }
        case _ =>
          reporter.error(process.component.identifier.pos, MicrokitCodegen.toolName, "Processes must be bound to an actual processor")
      }
    }

    var assignedDomains: Map[Z, AadlProcess] = Map.empty
    for (process <- allProcesses){
      if (process.getThreads().size > 1) {
        reporter.error(process.component.identifier.pos, MicrokitCodegen.toolName, "Processes can only contain a single thread.")
      }
      process.getDomain(symbolTable) match {
        case Some(dom) =>
          assignedDomains.get(dom) match {
            case Some(other) =>
              reporter.error(process.component.identifier.pos, MicrokitCodegen.toolName, s"Domain $dom has already been assigned to ${other.identifier}.")
            case _ =>
              assignedDomains = assignedDomains + dom ~> process
          }
          // Only a warning: the real bound is the KernelNumDomains the SDK's kernel was
          // built with, which is not knowable here -- codegen is not given the SDK path
          // or the target board (MICROKIT_SDK/MICROKIT_BOARD are supplied to the generated
          // Makefile at build time). MicrokitUtil.KernelNumDomains is only the stock
          // Microkit default, and upstream describes it as an arbitrary value that an SDK
          // rebuild may raise. The microkit tool performs the authoritative check against
          // the actual kernel config when it processes the system description.
          if (dom >= MicrokitUtil.KernelNumDomains) {
            reporter.warn(process.component.identifier.pos, MicrokitCodegen.toolName,
              st"""Domain $dom assigned to ${process.identifier} is not less than the default KernelNumDomains of ${MicrokitUtil.KernelNumDomains}.
                  |Building this system requires an SDK whose kernel was built with a larger KernelNumDomains (seL4 permits up to 256).""".render)
          }
        case _ =>
          reporter.error(process.component.identifier.pos, MicrokitCodegen.toolName, s"Processes must be assigned to a scheduling domain.")
      }
    }

    for (thread <- symbolTable.getThreads()) {
      thread.dispatchProtocol match {
        case Dispatch_Protocol.Periodic =>
          if (thread.periodPs.isEmpty) {
            reporter.error(thread.component.identifier.pos, MicrokitCodegen.toolName, s"Periodic threads must be assigned a period property.")
          }
        case Dispatch_Protocol.Sporadic =>
        case s =>
          reporter.error(thread.component.identifier.pos, MicrokitCodegen.toolName, s"Dispatch protocol ${s.name} is not currently supported.")
      }

      for(p <- thread.getPorts()) {
        p.direction match {
          case Direction.In =>
            for (inConn <- symbolTable.getInConnections(p.path)) {
              checkConnection(inConn, symbolTable, reporter)

              // A thread's output feeding its own input is state the thread keeps across
              // dispatches (use a GUMBO state variable instead).  Checked here, at the input
              // end only, so the error is reported once.
              if (inConn.src.component.name == thread.path) {
                reporter.error(inConn.name.pos, MicrokitCodegen.toolName,
                  s"A component cannot be connected directly to itself but ${thread.identifier} is (${CommonUtil.getLastName(inConn.src.feature.get)} -> ${p.identifier})")
              }

              if (symbolTable.getInConnections(p.path).size > 1) {
                reporter.error(p.feature.identifier.pos, MicrokitCodegen.toolName, "Fan in connections (including event ports) are disallowed for Microkit")
              }
            }

            // A data port's first get must return a value its producer put in its initialize
            // entry point, so every incoming data port needs a producer (O3,
            // GumboVerusInvariants-design.md).  Event and event data ports hold no value.
            // Generated threads (injected monitors, the test controller) read through the
            // infrastructure, not connections.  Only a warning: an unconnected data input is a
            // legitimate environment input (e.g. Isolette's sensor `air`, or the inputs a system
            // test injects); the first-get guarantee then treats its value as assumed
            // (decided 2026-12-19).
            if (p.isInstanceOf[AadlDataPort] && !StoreUtil.isSynthetic(p.path, localStore) &&
              !StoreUtil.isSynthetic(thread.path, localStore) &&
              symbolTable.getInConnections(p.path).isEmpty) {
              reporter.warn(p.feature.identifier.pos, MicrokitCodegen.toolName,
                s"Incoming data port ${p.identifier} of ${thread.identifier} is not connected, so no producer initializes it: its first get returns the zero value unless the environment supplies one")
            }
          case Direction.Out =>
            for (outConn <- symbolTable.getOutConnections(p.path)) {
              checkConnection(outConn, symbolTable, reporter)
            }

            // A VM component's initialize entry point starts the guest and puts nothing, so
            // nothing initializes its output data ports yet (O3, GumboVerusInvariants-design.md)
            if (p.isInstanceOf[AadlDataPort] && !StoreUtil.isSynthetic(p.path, localStore) &&
              thread.toVirtualMachine(symbolTable)) {
              reporter.error(p.feature.identifier.pos, MicrokitCodegen.toolName,
                s"VM component ${thread.identifier} cannot have output data port ${p.identifier} yet: nothing initializes it")
            }

            // The Rust API's ghost port state has a `<p>_put` flag per application output data
            // port, next to the port fields themselves.  Synthetic ports (state-variable
            // mirrors) are not in the application API, so they neither get a flag nor clash
            // with one (Codex 0c review, P2).
            if (MicrokitUtil.isRusty(thread) && CRustApiUtil.hasPutFlag(p) &&
              !StoreUtil.isSynthetic(p.path, localStore)) {
              val flag = CRustApiUtil.putFlagName(p)
              for (q <- thread.getPorts() if q.identifier == flag && !StoreUtil.isSynthetic(q.path, localStore)) {
                reporter.error(q.feature.identifier.pos, MicrokitCodegen.toolName,
                  s"Port $flag of ${thread.identifier} clashes with the generated initialization flag of output data port ${p.identifier}; rename one of them")
              }
            }
          case Direction.InOut =>
            reporter.error(p.feature.identifier.pos, MicrokitCodegen.toolName, "Bidirectional ports are currently not supported")
          case Direction.None =>
            reporter.error(p.feature.identifier.pos, MicrokitCodegen.toolName, "Ports must either by in or out")
        }
      }
    }

    if (options.runtimeMonitoring) {
      for (thread <- symbolTable.getThreads()) {
        if (thread.toVirtualMachine(symbolTable)) {
          reporter.error(thread.component.identifier.pos, MicrokitCodegen.toolName,
            st"Runtime monitoring is not supported for models containing VM components (found VM thread '${thread.identifier}'). Disable runtime monitoring or remove VM components.".render)
        }
      }
    }

    return (localStore, !reporter.hasError)
  }

  @pure def checkConnection(connection: ConnectionInstance, symbolTable: SymbolTable, reporter: Reporter): Unit = {
    (symbolTable.componentMap.get(connection.src.component.name).get, symbolTable.componentMap.get(connection.dst.component.name).get) match {
      case (a: AadlThread, b: AadlThread) =>
      case (src, dst) =>
        reporter.error(connection.name.pos, MicrokitCodegen.toolName,
          s"Currently only supporting thread to thread connections but ${src.identifier} is connected to ${dst.identifier}")
    }

    (symbolTable.featureMap.get(connection.src.feature.get.name).get, symbolTable.featureMap.get(connection.dst.feature.get.name).get) match {
      case (srcPort: AadlPort, dstPort: AadlPort) =>
        if (!(
          (srcPort.isInstanceOf[AadlDataPort] && dstPort.isInstanceOf[AadlDataPort]) ||
            (srcPort.isInstanceOf[AadlEventPort] && dstPort.isInstanceOf[AadlEventPort]) ||
            (srcPort.isInstanceOf[AadlEventDataPort] && dstPort.isInstanceOf[AadlEventDataPort]))) {
          reporter.error(connection.name.pos, MicrokitCodegen.toolName, s"Connected ports must have the same port type")
        }
        if (MicrokitTypeUtil.getPortType(srcPort) != MicrokitTypeUtil.getPortType(dstPort)) {
          reporter.error(connection.name.pos, MicrokitCodegen.toolName, s"Connected ports must have the same payload type")
        }
      case (src, dst) =>
        reporter.error(connection.name.pos, MicrokitCodegen.toolName, s"Currently only supporting port to port connections but ${src.identifier} is connected to ${dst.identifier}")
    }
  }
}

@datatype class DefaultMicrokitLinterPlugin extends MicrokitLinterPlugin {
  @strictpure override def name: String = "DefaultMicrokitLinter"
}
