// #Sireum
package org.sireum.hamr.codegen.ros2

import org.sireum._
import org.sireum.hamr.codegen.common.CommonUtil.Store
import org.sireum.hamr.codegen.common.plugin.Plugin
import org.sireum.hamr.codegen.common.properties.{OsateProperties, PropertyUtil}
import org.sireum.hamr.codegen.common.symbols.{AadlDataPort, AadlEventDataPort, AadlEventPort, AadlSubprogramAccess, AadlSubprogramGroupAccess, AadlThread, AnnexClauseInfo, BTSAnnexInfo, GclAnnexClauseInfo, SymbolTable}
import org.sireum.hamr.codegen.common.types.{AadlTypes, ArrayType}
import org.sireum.hamr.codegen.common.util.HamrCli
import org.sireum.hamr.codegen.common.util.HamrCli.CodegenNodesCodeLanguage
import org.sireum.hamr.ir
import org.sireum.hamr.ir.{Aadl, Direction}
import org.sireum.message.Reporter
import org.sireum.ops.ISZOps

object RosLinter {
  def lint(model: Aadl, options: HamrCli.CodegenOption,
           aadlTypes: AadlTypes, symbolTable: SymbolTable,
           plugins: ISZ[Plugin], store: Store, reporter: Reporter): B = {

    for (t <- aadlTypes.typeMap.values) {
      t match {
        case a: ArrayType =>
          if (a.dimensions.size > 1) {
            for (dim <- a.dimensions if dim == 0) {
              reporter.error(None(), Ros2Codegen.toolName, s"Invalid array definition '${a.name}'. Nested unbounded arrays are not supported in Ros2")
            }
          }
        case _ =>
      }
    }

    checkQueueSize(symbolTable, reporter)
    checkHybridThreads(options, symbolTable, reporter)
    if (options.ros2NodesLanguage == CodegenNodesCodeLanguage.Cpp) {
      checkTestApiNames(symbolTable, reporter)
      if (options.strictAadlMode) {
        checkStateVariableNames(symbolTable, aadlTypes, reporter)
      }
    }
    checkDispatchTriggers(symbolTable = symbolTable,
      honoured = options.strictAadlMode && options.ros2NodesLanguage == CodegenNodesCodeLanguage.Cpp, reporter = reporter)

    return !reporter.hasError
  }

  // Queue_Size reaches AIR intact and is then realized by no backend: the rclcpp and rclpy paths
  // hardcode a QoS depth of 1 and strict's enqueue is likewise depth 1, and the micro-ROS path
  // records a single pending arrival per port.  Only the AADL default of 1 is realized.
  //
  // This is an ERROR rather than a warning, and it lives in the linter rather than beside the
  // generators, for the same reason: the linter runs only when ROS 2 is the selected target.
  // Queue_Size is a legitimate AADL property that other backends honour, so rejecting a larger
  // depth outright would be wrong as a general judgement about the model -- but it is the right
  // judgement about generating *this* target from it, where the alternative is emitting a system
  // that silently drops what the model says it should buffer.
  //
  // Note that reporting this as an error anywhere further downstream would not actually stop
  // generation: Ros2Codegen's only hasError gate precedes the per-thread checks.  Here the gate
  // is this function's own return value.
  // Dispatch_Trigger on a ROS 2 node.  Strict C++ nodes honour it (Generator.dispatchTriggers: a trigger's arrival
  // starts a dispatch; another event port's arrival waits for one), so a value that names nothing a sporadic
  // thread can dispatch on is reported (as a warning: the generator ignores it), and a trigger set that names no in
  // event port at all is an ERROR: such a thread would never dispatch.  The values are matched by their last name, as
  // Generator.dispatchTriggers and arsit (Util.getDispatchTriggers) match them.  Lax and Python nodes dispatch on
  // every event port's arrival, Dispatch_Trigger or not (honoured = F): a warning says so.  micro-ROS threads are
  // not this check's.
  def checkDispatchTriggers(symbolTable: SymbolTable, honoured: B, reporter: Reporter): Unit = {
    for (thread <- symbolTable.getThreads() if !RosUtil.isPlatformProvidedComponent(thread) && !RosUtil.isMicroRos(thread) &&
      PropertyUtil.hasProperty(thread.component.properties, OsateProperties.THREAD_PROPERTIES__DISPATCH_TRIGGER)) {
      val inEvents: ISZ[String] =
        for (p <- thread.getPorts() if p.direction == Direction.In && !p.isInstanceOf[AadlDataPort] &&
          !RosUtil.isInfrastructureRealized(p)) yield p.identifier
      var named: ISZ[String] = ISZ()
      for (v <- PropertyUtil.getPropertyValues(thread.component.properties, OsateProperties.THREAD_PROPERTIES__DISPATCH_TRIGGER)) {
        v match {
          case rp: ir.ReferenceProp =>
            val n: String = rp.value.name(rp.value.name.size - 1)
            if (ISZOps(inEvents).contains(n)) {
              named = named :+ n
            } else {
              reporter.warn(thread.component.identifier.pos, Ros2Codegen.toolName,
                s"${thread.identifier}'s Dispatch_Trigger names ${n}, which is not an in event or event data port of the thread; it is ignored")
            }
          case _ =>
            reporter.warn(thread.component.identifier.pos, Ros2Codegen.toolName,
              s"${thread.identifier}'s Dispatch_Trigger has a value that is not a port reference; it is ignored")
        }
      }
      if (!honoured) {
        reporter.warn(thread.component.identifier.pos, Ros2Codegen.toolName,
          s"${thread.identifier} has a Dispatch_Trigger, which only strict C++ ROS 2 nodes honour; this node dispatches on every in event port")
      } else if (thread.isSporadic() && named.isEmpty) {
        reporter.error(thread.component.identifier.pos, Ros2Codegen.toolName,
          st"""${thread.identifier}'s Dispatch_Trigger names none of its in event or event data ports, so the sporadic
              |thread would never dispatch: an arrival on a port that is not a trigger only waits for a trigger's
              |dispatch.  Name at least one in event port, or remove the property.""".render)
      }
    }
  }

  // The C++ test API (Generator.genCppTestApiFile) names its members after the ports with a prefix (put_, call_,
  // dispatch_, frozen_, staged_, captured_, get_), so only one name can clash: an in port named concrete_inputs
  // gives put_concrete_inputs, the helper that puts every input (the design names it so in every language).
  // micro-ROS threads are not this check's.
  def checkTestApiNames(symbolTable: SymbolTable, reporter: Reporter): Unit = {
    for (thread <- symbolTable.getThreads() if !RosUtil.isPlatformProvidedComponent(thread) && !RosUtil.isMicroRos(thread);
         p <- thread.getPorts() if p.direction == Direction.In && p.identifier == "concrete_inputs") {
      reporter.error(p.posOpt, Ros2Codegen.toolName,
        s"${thread.identifier}.${p.identifier}: an in port named concrete_inputs clashes with the test API's put_concrete_inputs; rename the port")
    }
  }

  // C++ keywords and alternative tokens (a state variable becomes a C++ member of its name)
  val cppKeywords: ISZ[String] = ISZ(
    "alignas", "alignof", "and", "and_eq", "asm", "auto", "bitand", "bitor", "bool", "break", "case", "catch", "char",
    "char8_t", "char16_t", "char32_t", "class", "compl", "concept", "const", "consteval", "constexpr", "constinit",
    "const_cast", "continue", "co_await", "co_return", "co_yield", "decltype", "default", "delete", "do", "double",
    "dynamic_cast", "else", "enum", "explicit", "export", "extern", "false", "float", "for", "friend", "goto", "if",
    "inline", "int", "long", "mutable", "namespace", "new", "noexcept", "not", "not_eq", "nullptr", "operator", "or",
    "or_eq", "private", "protected", "public", "register", "reinterpret_cast", "requires", "return", "short", "signed",
    "sizeof", "static", "static_assert", "static_cast", "struct", "switch", "template", "this", "thread_local",
    "throw", "true", "try", "typedef", "typeid", "typename", "union", "unsigned", "using", "virtual", "void",
    "volatile", "wchar_t", "while", "xor", "xor_eq",
    // macros of the C library and of the compilers on Linux
    "errno", "assert", "linux", "unix", "NULL", "EOF")

  // The names the generated node classes define for themselves (besides the per-port names, which the prefixes
  // below cover, and the internals, which end with '_'), the rclcpp::Node members they use, and concrete_inputs (the
  // test API's put_concrete_inputs).  (The test API's own members, failures() and the like, are another class's.)
  val nodeMemberNames: ISZ[String] = ISZ(
    "MsgType", "InPort", "PortQueues", "initialize", "timeTriggered", "timeTriggeredCaller", "sendOutputs", "enqueue",
    "completeInitialization", "awaitInitializationSubscribers", "dispatch", "dispatchArt", "clearEvents",
    "testFailure", "testObserve", "invoke", "receiveInputs", "pendingTriggers", "queuesOf", "handleMsg",
    "inDataPortTupleVector", "outPortTupleVector", "dataSubscriptionHandler", "eventSubscriptionHandler",
    "applicationQueue", "infrastructureQueue", "heldSeq", "concrete_inputs",
    "now", "create_publisher", "create_subscription", "create_wall_timer", "create_timer", "create_callback_group",
    "create_client", "create_service", "declare_parameter", "set_parameter", "set_parameters", "count_publishers",
    "count_subscribers", "shared_from_this")

  // Prefixes of the generated per-port and per-state-variable members ("<prefix>_<name>")
  val nodeMemberPrefixes: ISZ[String] = ISZ(
    "get", "put", "has", "init", "accept", "handle", "invoke", "call", "dispatch", "captured", "frozen", "staged",
    "applicationIn", "applicationOut", "infrastructureIn", "infrastructureOut", "heldSeqIn", "example", "absentLog",
    "frozenEvent", "event", "hamr", "stage", "sendOut", "seqIn")

  // A strict C++ node's GUMBO state variables become members of its base class, with get_/put_ in its test API
  // (milestone 3 of doc/CppPythonTestingAndMonitoring-design.md, M3-d): a name the node or its test API already
  // uses, or one C++ does not allow, would not compile or would silently hide another member.
  def checkStateVariableNames(symbolTable: SymbolTable, aadlTypes: AadlTypes, reporter: Reporter): Unit = {
    for (thread <- symbolTable.getThreads() if !RosUtil.isPlatformProvidedComponent(thread) && !RosUtil.isMicroRos(thread)) {
      val nodeName = Generator.genNodeName(thread)
      val portNames: ISZ[String] = for (p <- thread.getPorts()) yield p.identifier
      for (sv <- RosUtil.getStateVars(thread, symbolTable, aadlTypes)) {
        val n = sv.name
        var prefixWhy: Option[String] = None()
        for (pre <- nodeMemberPrefixes if prefixWhy.isEmpty && ops.StringOps(n).startsWith(s"${pre}_")) {
          prefixWhy = Some(s"starts with ${pre}_, as the node's generated per-port members do")
        }
        val why: Option[String] =
          if (ISZOps(cppKeywords).contains(n)) Some("is a C++ keyword")
          else if (ops.StringOps(n).startsWith("_") || ops.StringOps(n).contains("__")) Some("is reserved in C++ (a leading underscore or a double underscore)")
          else if (ops.StringOps(n).endsWith("_")) Some("ends with '_', as the node's generated internals do")
          else if (ISZOps(portNames).contains(n)) Some(s"is also a port of ${thread.identifier}: their test API get_/put_ would clash")
          else if (ISZOps(nodeMemberNames).contains(n)) Some("is a member the generated node defines or uses")
          else if (ops.StringOps(n).startsWith(s"${nodeName}_")) Some(s"starts with the node's name, ${nodeName}_, as the node's generated members do")
          else prefixWhy
        why match {
          case Some(w) =>
            reporter.error(sv.posOpt, Ros2Codegen.toolName,
              s"${thread.identifier}: the GUMBO state variable $n $w; rename it (a strict C++ node declares its state variables as members)")
          case _ =>
        }
      }
    }
  }

  def checkQueueSize(symbolTable: SymbolTable, reporter: Reporter): Unit = {
    for (thread <- symbolTable.getThreads() if !RosUtil.isPlatformProvidedComponent(thread);
         p <- thread.getPorts() if p.direction == Direction.In && !RosUtil.isInfrastructureRealized(p)) {
      val declared: Z = p match {
        case e: AadlEventDataPort => e.queueSize
        case e: AadlEventPort => e.queueSize
        case _ => 1
      }
      if (declared > 1) {
        reporter.error(p.posOpt, Ros2Codegen.toolName,
          st"""${thread.identifier}.${p.identifier} declares Queue_Size ${declared}, but the ROS 2 backend
              |realizes only the AADL default of 1, on rclcpp, rclpy and micro-ROS nodes alike.  Generating
              |from this model would produce a port that holds the most recent arrival and drops the
              |rest -- a system quietly weaker than the model it came from.  Drop the declaration, or
              |give the receiving thread a Sporadic dispatch protocol so each arrival is handled as
              |it lands.""".render)
      }
    }
  }

  // Thread and in port properties that change how arrivals dispatch a thread or are queued, each with the
  // value a Hybrid thread may state: the AADL default, or None() if any use is rejected
  val hybridUnsupportedProperties: ISZ[(String, Option[String])] = ISZ(
    (OsateProperties.THREAD_PROPERTIES__DISPATCH_TRIGGER, None()),
    (OsateProperties.THREAD_PROPERTIES__URGENCY, None()),
    (OsateProperties.THREAD_PROPERTIES__DEQUEUE_PROTOCOL, Some("OneItem")),
    (OsateProperties.THREAD_PROPERTIES__DEQUEUED_ITEMS, None()),
    (OsateProperties.THREAD_PROPERTIES__DISPATCH_ABLE, Some("true")),
    (OsateProperties.TIMING_PROPERTIES__FIRST_DISPATCH_TIME, None()),
    (OsateProperties.TIMING_PROPERTIES__DISPATCH_OFFSET, None()),
    (OsateProperties.COMMUNICATION_PROPERTIES__INPUT_TIME, None()),
    (OsateProperties.COMMUNICATION_PROPERTIES__QUEUE_PROCESSING_PROTOCOL, Some("FIFO")),
    (OsateProperties.COMMUNICATION_PROPERTIES__OVERFLOW_HANDLING_PROTOCOL, Some("DropOldest")))

  // Hybrid threads are generated only as lax C++ nodes, and only for the part of AADL's dispatch
  // semantics those nodes realize (doc/HybridDispatch-design.md).  Anything else is an error, since the
  // alternative is a node that silently does something other than the model says.  Only what reaches AIR
  // can be checked: the SysML frontend drops the properties it does not handle
  // (InstantiateUtil.handledProperties), these included.  A platform-provided
  // thread may be Hybrid whatever the options: nothing is generated from the annotation.
  def checkHybridThreads(options: HamrCli.CodegenOption, symbolTable: SymbolTable, reporter: Reporter): Unit = {
    val hybrids: ISZ[AadlThread] =
      for (t <- symbolTable.getThreads() if t.isHybrid() && !RosUtil.isPlatformProvidedComponent(t)) yield t

    def reject(thread: AadlThread, what: String): Unit = {
      reporter.error(thread.component.identifier.pos, Ros2Codegen.toolName,
        s"${thread.identifier} has Dispatch_Protocol Hybrid, which is not supported $what (doc/HybridDispatch-design.md)")
    }

    for (thread <- hybrids) {
      if (RosUtil.isMicroRos(thread)) {
        reject(thread, "for micro-ROS nodes")
      } else if (options.ros2NodesLanguage == HamrCli.CodegenNodesCodeLanguage.Python) {
        reject(thread, "for Python nodes")
      } else if (options.strictAadlMode) {
        reject(thread, "in strict AADL mode")
      }

      for (entry <- hybridUnsupportedProperties) {
        val (name, allowed): (String, Option[String]) = entry
        if (isUnsupported(thread.properties, name, allowed)) {
          reject(thread, s"together with $name")
        }
        for (p <- thread.getPorts() if p.direction != Direction.Out && isUnsupported(p.feature.properties, name, allowed)) {
          reject(thread, s"together with $name (on port ${p.identifier})")
        }
      }

      for (f <- thread.features) {
        f match {
          case a: AadlSubprogramAccess if a.kind == ir.AccessType.Provides =>
            reject(thread, "together with a provided subprogram access, whose calls would dispatch it")
          case a: AadlSubprogramGroupAccess if a.kind == ir.AccessType.Provides =>
            reject(thread, "together with a provided subprogram group access, whose calls would dispatch it")
          case _ =>
        }
      }

      val infos: ISZ[AnnexClauseInfo] = symbolTable.annexClauseInfos.get(thread.path) match {
        case Some(i) => i
        case _ => ISZ()
      }
      for (info <- infos) {
        info match {
          case b: BTSAnnexInfo if hasDispatchCondition(b.annex) =>
            reject(thread, "together with a Behavior Annex dispatch condition")
          case g: GclAnnexClauseInfo if g.annex.monitor.nonEmpty =>
            reject(thread, "together with a GUMBO monitor clause")
          case _ =>
        }
      }
    }

    // a composition's schema counts dispatches per slot, which a Hybrid thread does not fix.  It may name
    // the thread, something in it, or something around it.
    for (e <- symbolTable.annexClauseInfos.entries; info <- e._2) {
      info match {
        case g: GclAnnexClauseInfo =>
          for (comp <- g.annex.compositions) {
            var components: Map[String, ISZ[String]] = Map.empty
            var referenced: ISZ[ISZ[String]] = ISZ()
            for (a <- comp.componentAliases) {
              components = components + a.name ~> (e._1 ++ a.componentPath.name)
              referenced = referenced :+ (e._1 ++ a.componentPath.name)
            }
            for (path <- (for (a <- comp.portAliases) yield a.portPath.name) ++
              (for (a <- comp.stateVarAliases) yield a.stateVarPath.name) if path.nonEmpty) {
              val root: ISZ[String] = components.getOrElse(path(0), e._1 :+ path(0))
              referenced = referenced :+ (root ++ ops.ISZOps(path).drop(1))
            }
            for (thread <- hybrids if ops.ISZOps(referenced).exists((r: ISZ[String]) => isPrefix(thread.path, r) || isPrefix(r, thread.path))) {
              reject(thread, s"in a GUMBO composition (${comp.id})")
            }
          }
        case _ =>
      }
    }
  }

  // Whether the property is stated with another value than the allowed one.  Case is ignored, as AADL does:
  // OSATE exports a literal as its property set spells it (Fifo, for example)
  @pure def isUnsupported(properties: ISZ[ir.Property], name: String, allowed: Option[String]): B = {
    val values = PropertyUtil.getPropertyValues(properties, name)
    if (values.isEmpty) {
      return F
    }
    (values, allowed) match {
      case (ISZ(ir.ValueProp(v)), Some(a)) => return ops.StringOps(v).toLower != ops.StringOps(a).toLower
      case _ => return T
    }
  }

  // "on dispatch" alone is AADL's default; with triggers it redefines what dispatches the thread, and
  // with frozen ports what a dispatch reads
  @pure def hasDispatchCondition(annex: ir.BTSBLESSAnnexClause): B = {
    for (t <- annex.transitions) {
      t.transitionCondition match {
        case Some(c: ir.BTSDispatchCondition) if c.dispatchTriggers.nonEmpty || c.frozenPorts.nonEmpty => return T
        case _ =>
      }
    }
    return F
  }

  @pure def isPrefix(prefix: ISZ[String], path: ISZ[String]): B = {
    return prefix.size <= path.size && ops.ISZOps(path).slice(0, prefix.size) == prefix
  }
}
