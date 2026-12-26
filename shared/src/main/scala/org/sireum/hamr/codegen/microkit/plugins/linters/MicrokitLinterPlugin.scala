// #Sireum
package org.sireum.hamr.codegen.microkit.plugins.linters

import org.sireum._
import org.sireum.hamr.codegen.common.CommonUtil
import org.sireum.hamr.codegen.common.CommonUtil.{Store, StoreValue}
import org.sireum.hamr.codegen.common.symbols._
import org.sireum.hamr.codegen.common.types.{AadlType, AadlTypes, RecordType}
import org.sireum.hamr.codegen.common.util.HamrCli
import org.sireum.hamr.codegen.microkit.MicrokitCodegen
import org.sireum.hamr.codegen.microkit.plugins.{MicrokitLintPlugin, StoreUtil}
import org.sireum.hamr.codegen.microkit.plugins.gumbo.{GumboRustPlugin, GumboRustUtil, GumboXRustUtil}
import org.sireum.hamr.codegen.microkit.plugins.rust.apis.CRustApiUtil
import org.sireum.hamr.codegen.microkit.types.MicrokitTypeUtil
import org.sireum.hamr.codegen.microkit.util.MicrokitUtil
import org.sireum.hamr.ir
import org.sireum.hamr.ir.{Aadl, ConnectionInstance, Direction}
import org.sireum.message.{Position, Reporter}

object MicrokitLinterPlugin {
  val KEY_MicrokitLinter: String = "KEY_MicrokitLinter"

  @strictpure def getTouchedTypesOpt(store: Store): Option[TouchedTypes] = store.get(KEY_MicrokitLinter).asInstanceOf[Option[TouchedTypes]]

  @strictpure def getTouchedTypes(store: Store): TouchedTypes = getTouchedTypesOpt(store).get

  /** Rust's keywords, strict and reserved (edition 2021): no generated identifier may be one */
  val rustKeywords: Set[String] = Set.empty[String] ++ ISZ[String](
    "as", "async", "await", "break", "const", "continue", "crate", "dyn", "else", "enum", "extern", "false", "fn",
    "for", "if", "impl", "in", "let", "loop", "match", "mod", "move", "mut", "pub", "ref", "return", "self", "Self",
    "static", "struct", "super", "trait", "true", "type", "unsafe", "use", "where", "while", "abstract", "become",
    "box", "do", "final", "macro", "override", "priv", "try", "typeof", "unsized", "virtual", "yield")

  /** Verus's words that break `verus!` code when used as a field, parameter or variable name (probed with the
    * pinned Verus, 2026-12-26: a struct field, a fn parameter, `old(s).x`/`final(s).x` in a contract, `s.x` in a
    * spec fn); `requires`, `spec`, `proof`, `old`, `forall`, `view` and the like are fine.  The generated
    * components, data types, data_inv crates and the observers' containers are Verus code. */
  val verusKeywords: Set[String] = Set.empty[String] ++ ISZ[String](
    "assert", "assume", "decreases", "default_ensures", "ensures", "exec", "ghost", "hide", "int", "invariant",
    "invariant_ensures", "invariant_except_break", "nat", "no_unwind", "opens_invariants", "proof_fn", "returns",
    "reveal", "tracked", "via", "when")

  /** Names a Rust component's generated code has in the scope of its ports' names, and what it uses them for */
  val reservedRustPortNames: Map[String, String] = Map.empty[String, String] ++ ISZ[(String, String)](
    ("api", "the API its entry points take and the API's field for the C bridge"),
    ("r2u2_monitor", "the R2U2 monitor in a monitored component's handler"))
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

    checkNames(options, types, symbolTable, touchedTypes._1, reporter)

    return (localStore, !reporter.hasError)
  }

  /** Model names the generated Rust can't use as given (name audit, 2026-12-26), as errors at the name:
    * Rust and Verus keywords (ports of Rust components, GUMBO state variables, functions and their parameters,
    * fields of the data types), names a Rust component's code needs beside its ports'
    * (reservedRustPortNames), and GUMBO state variables named like a function of their thread's
    * GUMBOX module (GumboXRustUtil.gumboxFunctionNames). Only when Rust is generated. */
  @pure def checkNames(options: HamrCli.CodegenOption, types: AadlTypes, symbolTable: SymbolTable,
                       touchedTypes: ISZ[String], reporter: Reporter): Unit = {
    val threads = symbolTable.getThreads()
    val gumboThreads: ISZ[AadlThread] =
      for (t <- threads if GumboRustUtil.getGumboSubclauseOpt(t.path, symbolTable).nonEmpty) yield t
    val rust: B = ops.ISZOps(threads).exists(t => MicrokitUtil.isRusty(t)) || gumboThreads.nonEmpty ||
      options.runtimeMonitoring || options.systemTesting
    if (!rust) {
      return
    }
    def keyword(name: String, posOpt: Option[Position], what: String): Unit = {
      if (MicrokitLinterPlugin.rustKeywords.contains(name)) {
        reporter.error(posOpt, MicrokitCodegen.toolName,
          s"'$name' is a Rust keyword, so it can't name $what: the generated Rust uses it as an identifier. Rename it.")
      } else if (MicrokitLinterPlugin.verusKeywords.contains(name)) {
        reporter.error(posOpt, MicrokitCodegen.toolName,
          s"'$name' is a Verus keyword, so it can't name $what: the generated Verus code uses it as an identifier. Rename it.")
      }
    }
    def methods(ms: ISZ[ir.GclMethod], owner: String): Unit = {
      for (m <- ms) {
        keyword(m.id, m.posOpt, s"a GUMBO function of $owner")
        for (prm <- m.sig.params) {
          keyword(prm.id.value, prm.id.attr.posOpt, s"a parameter of the GUMBO function ${m.id}")
        }
      }
    }
    for (t <- threads if MicrokitUtil.isRusty(t); p <- t.getPorts()) {
      // the API's count accessors, get_<q>_num_invalid and get_<q>_num_dinv_failures (design section 4.6),
      // would be the getter of a port named <q>_num_invalid / <q>_num_dinv_failures (Codex's review)
      for (q <- t.getPorts(); suffix <- ISZ[String]("_num_invalid", "_num_dinv_failures") if p.identifier == s"${q.identifier}$suffix") {
        reporter.error(p.posOpt, MicrokitCodegen.toolName,
          s"A port of the Rust component ${t.identifier} can't be named '${p.identifier}': the generated API's get_${p.identifier}() is the count accessor of its port ${q.identifier}. Rename the port.")
      }
      keyword(p.identifier, p.posOpt, s"a port of the Rust component ${t.identifier}")
      MicrokitLinterPlugin.reservedRustPortNames.get(p.identifier) match {
        case Some(why) =>
          reporter.error(p.posOpt, MicrokitCodegen.toolName,
            s"A port of the Rust component ${t.identifier} can't be named '${p.identifier}': the generated component code uses that name for $why. Rename the port.")
        case _ =>
      }
    }
    for (t <- gumboThreads) {
      GumboRustUtil.getGumboSubclauseOpt(t.path, symbolTable) match {
        case Some(info) =>
          val gumboxNames = GumboXRustUtil.gumboxFunctionNames(info.annex, info.gclSymbolTable.integrationMap.keys)
          for (sv <- info.annex.state) {
            keyword(sv.name, sv.posOpt, s"a GUMBO state variable of ${t.identifier}")
            if (gumboxNames.contains(sv.name)) {
              reporter.error(sv.posOpt, MicrokitCodegen.toolName,
                s"The GUMBO state variable '${sv.name}' of ${t.identifier} has the name of a function of its GUMBOX module, which the contracts call with the state variables as arguments of their names. Rename it.")
            }
          }
          methods(info.annex.methods, t.identifier)
        case _ =>
      }
    }
    for (lib <- GumboRustPlugin.getGclLibraryAnnexes(symbolTable)) {
      methods(lib.annex.methods, st"the GUMBO library ${(lib.name, "::")}".render)
    }
    for (tn <- touchedTypes) {
      types.typeMap.get(tn) match {
        case Some(r: RecordType) =>
          for (f <- r.fields.keys) {
            keyword(f, fieldPos(r.container, f), s"a field of the data type $tn")
          }
        case _ =>
      }
    }
  }

  /** Where field `f` of a data component is declared, else the component */
  @pure def fieldPos(containerOpt: Option[ir.Component], f: String): Option[Position] = {
    containerOpt match {
      case Some(c) =>
        for (sc <- c.subComponents if sc.identifier.name.nonEmpty && sc.identifier.name(sc.identifier.name.lastIndex) == f) {
          return sc.identifier.pos
        }
        return c.identifier.pos
      case _ => return None()
    }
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
