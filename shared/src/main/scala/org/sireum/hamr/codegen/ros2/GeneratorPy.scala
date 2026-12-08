// #Sireum

package org.sireum.hamr.codegen.ros2

import org.sireum._
import org.sireum.hamr.codegen.common.containers.{BlockMarker, Marker}
import org.sireum.hamr.codegen.common.symbols.{AadlDataPort, AadlEventDataPort, AadlPort, AadlThread}
import org.sireum.hamr.codegen.common.templates.CommentTemplate
import org.sireum.hamr.codegen.common.types.{AadlType, EnumType}
import org.sireum.hamr.ir.Direction
import org.sireum.message.Reporter
import org.sireum.ops.{ISZOps, StringOps}

// Generates a model's ROS 2 Python (rclpy) node package.  Originally written by Cat
// (sireum/hamr-codegen#5) against the July 2025 generator and ported onto the current one
// (doc/Ros2PythonNodes-design.md).  The launch, interfaces, readme and Makefile generation is
// shared with the C++ nodes and lives in Generator; package, node, port and executable names come
// from Generator too, so the two node languages cannot drift apart on them.
object GeneratorPy {

  val toolName: String = "Ros2Codegen"

  val py_src_node_name_suffix: String = "_src.py"
  val py_src_node_entry_point_name: String = "main"
  val py_node_runner_name_suffix: String = "_runner.py"

  val callback_group_type: String = "ReentrantCallbackGroup"
  val callback_group_name: String = "cb_group_"

  // The interfaces package's own message for event ports (see Generator.genPortDatatype)
  val emptyMsgTypeName: String = "Empty"

  def genPyPackageName(modelName: String): String = {
    return Generator.genPyPackageName(modelName)
  }

  def genPyNodeSourceName(compNameS: String): String = {
    // create target node name
    val nodeNameT: String = s"${compNameS}${py_src_node_name_suffix}"
    return nodeNameT
  }

  def genExecutableFileName(componentNameS: String): String = {
    return Generator.genExecutableFileName(componentNameS)
  }

  def isSporadic(component: AadlThread): B = {
    return Generator.isSporadic(component)
  }

  // portType is the Python name of a port's payload type (genPortDatatype)
  @strictpure def isEventPort(portType: String): B = portType == emptyMsgTypeName

  def genNodeName(component: AadlThread): String = {
    return Generator.genNodeName(component)
  }

  def genPortName(port: AadlPort): String = {
    return Generator.genPortName(port)
  }

  // A subscription or publisher created in __init__: `self.<attr> = self.<factory>(` with the
  // arguments on lines of their own, or -- when a long port name would make that first line too
  // long at __init__'s indentation -- `self.<attr> = (` with the call on the next lines, so that
  // only the attribute's own line can be long (and is then exempted, being one name).
  def pyEndpointCreation(attr: String, factory: String, args: ISZ[ST]): ST = {
    val head: String = st"self.$attr = self.$factory(".render
    if (8 + head.size <= pyMaxLineLength) {
      return (
        st"""$head
            |    ${(args, ",\n")})
            |""")
    }
    return (
      st"""self.$attr = (
          |    self.$factory(
          |        ${(args, ",\n")}))
          |""")
  }

  // The stem of a port's subscription or publisher attribute, self.<stem>_subscription_ or
  // self.<stem>_publisher_: the port's identifier, unique within its node.  (The C++ members carry
  // the node's path as well, Generator.genPortName; in Python that only lengthens lines past
  // ament_flake8's limit.)
  @strictpure def pyEndpointName(port: AadlPort): String = port.identifier

  def getPortNames(portNames: ISZ[ISZ[String]]): ISZ[String] = {
    return Generator.getPortNames(portNames)
  }

  // Python's hard keywords, which cannot be identifiers
  val pyKeywords: ISZ[String] = RosUtil.pythonKeywords

  // The message types' Python names for the model being generated (pyMsgType), which a local must not
  // shadow: a port named like its own message type would turn `X = X()` into an UnboundLocalError.
  // Set by genPyNodePkg, after pyGeneratedNames.
  var pyMessageNames: ISZ[String] = ISZ()

  // The Python local variable generated example code uses for a port's value: the port's name, with
  // underscores appended while it is a keyword (a port named class), self or msg (the methods'
  // parameters), or any module-level name the generated files bind.  Method names built from a port
  // name (get_class) are valid as they are.
  def pyLocalName(portIdentifier: String): String = {
    val taken: ISZ[String] = pyKeywords ++ pyReservedNames ++ pyGeneratedNames ++ pyMessageNames ++ ISZ("self", "msg")
    var name: String = portIdentifier
    while (ISZOps(taken).contains(name)) {
      name = s"${name}_"
    }
    return name
  }

  // The public API of rclpy's Node on Jazzy.  A generated node is a Node subclass, so a method generated
  // for a port must not take one of these names: a data port named logger would generate get_logger(),
  // replacing the Node's own logger accessor that the generated code itself calls.
  val pyNodeApiNames: ISZ[String] = ISZ("add_on_set_parameters_callback", "add_post_set_parameters_callback",
    "add_pre_set_parameters_callback", "add_waitable", "clients", "context", "count_clients", "count_publishers",
    "count_services", "count_subscribers", "create_client", "create_guard_condition", "create_publisher",
    "create_rate", "create_service", "create_subscription", "create_timer", "declare_parameter",
    "declare_parameters", "default_callback_group", "describe_parameter", "describe_parameters",
    "destroy_client", "destroy_guard_condition", "destroy_node", "destroy_publisher", "destroy_rate",
    "destroy_service", "destroy_subscription", "destroy_timer", "executor",
    "get_client_names_and_types_by_node", "get_clock", "get_fully_qualified_name",
    "get_fully_qualified_node_names", "get_logger", "get_name", "get_namespace", "get_node_names",
    "get_node_names_and_namespaces", "get_node_names_and_namespaces_with_enclaves", "get_parameter",
    "get_parameter_or", "get_parameter_type", "get_parameter_types", "get_parameters",
    "get_parameters_by_prefix", "get_publisher_names_and_types_by_node", "get_publishers_info_by_topic",
    "get_service_names_and_types", "get_service_names_and_types_by_node",
    "get_subscriber_names_and_types_by_node", "get_subscriptions_info_by_topic", "get_topic_names_and_types",
    "guards", "handle", "has_parameter", "list_parameters", "publishers", "remove_on_set_parameters_callback",
    "remove_post_set_parameters_callback", "remove_pre_set_parameters_callback", "remove_waitable",
    "resolve_service_name", "resolve_topic_name", "services", "set_descriptor", "set_parameters",
    "set_parameters_atomically", "subscriptions", "timers", "undeclare_parameter", "wait_for_node",
    "waitables")

  // The publisher or subscription attributes a port gets: one, or one per topic for a fan-out/fan-in
  def pyEndpointAttributes(portName: String, kind: String, topicCount: Z): ISZ[String] = {
    return if (topicCount == 1) ISZ(s"${portName}_${kind}_")
    else for (i <- 1 to topicCount) yield s"${portName}_${kind}_${i}"
  }

  // Every instance member -- method or attribute -- the generated base class, user subclass and
  // runner give a node, each with what defines it.  This mirrors the decisions genPyBaseNodePyFile
  // and genPyUserNodePyFile make (port kind and direction, dispatch protocol, mode, and the topics
  // Generator resolves), so keep the three in step.  In Python a later binding of a name silently
  // replaces an earlier one, so two members sharing a name, or a member overriding rclpy's Node API,
  // gives a node that misbehaves rather than one that fails to build; genPyNodePkg rejects such a
  // model instead.  A user override of a base method (handle_<port>) is one member, not two.
  def pyNodeMembers(component: AadlThread, connectionMap: Map[ISZ[String], ISZ[ISZ[String]]],
                    strictAADLMode: B, invertTopicBinding: B): ISZ[(String, String)] = {
    val periodic: B = !isSporadic(component)
    var members: ISZ[(String, String)] = ISZ(("cb_group_", "the callback group"),
      ("timeTriggered", "the compute entry point"), ("initialize", "the initialize entry point"),
      ("message_to_string", "the message printer"))
    if (periodic) {
      members = members :+ (("periodTimer_", "the dispatch timer"))
    }
    if (strictAADLMode) {
      members = members ++ ISZ(("state_lock_", "the state lock"), ("dispatch_ready_", "the dispatch condition"),
        ("pending_dispatches_", "the pending dispatches"), ("dispatch_worker_", "the dispatch worker"),
        ("dispatch_stopping_", "the dispatch stop flag"), ("start_dispatching", "start_dispatching"),
        ("stop_dispatching", "stop_dispatching"), ("request_dispatch_", "request_dispatch_"),
        ("dispatch_loop_", "the dispatch loop"), ("discard_outputs_", "discard_outputs_"),
        ("publish_lock_", "the publish lock"), ("publishes_done_", "the publishes-done condition"),
        ("publishing_closed_", "the publishing-closed flag"), ("publishes_in_progress_", "the publish count"),
        ("inDataPortTupleVector", "the input vector"),
        ("outPortTupleVector", "the output vector"), ("receiveInputs", "receiveInputs"),
        ("freezeInputs", "freezeInputs"), ("enqueue", "enqueue"),
        ("sendOutputs", "sendOutputs"))
      if (periodic) {
        members = members ++ ISZ(("inEventPortTupleVector", "the event input vector"),
          ("timeTriggeredCaller", "the dispatch caller"), ("request_time_triggered_", "the timer callback"))
      }
    } else if (pyLaxEventInputs(component).nonEmpty) {
      members = members ++ ISZ(("event_lock_", "the event input lock"), ("dispatch_lock_", "the dispatch lock"),
        ("timeTriggeredCaller", "the dispatch caller"))
    }
    for (p <- Generator.generatedPorts(component)) {
      val id: String = p.identifier
      val of: String = s"port ${id}"
      val isData: B = p.isInstanceOf[AadlDataPort]
      val isEvent: B = !isData && !p.isInstanceOf[AadlEventDataPort]
      val connected: B = connectionMap.get(p.path).nonEmpty
      val ownTopic: ISZ[String] = getPortNames(IS(p.path.toISZ))
      if (p.direction == Direction.In) {
        val derived: ISZ[String] =
          if (invertTopicBinding && connected) getPortNames(connectionMap.get(p.path).get) else ownTopic
        val topics: Z = Generator.subscriptionTopicNames(p, derived).size
        members = members ++ (for (a <- pyEndpointAttributes(pyEndpointName(p), "subscription", topics)) yield (a, of))
        if (strictAADLMode) {
          members = members ++ ISZ((s"accept_${id}", of), (s"infrastructureIn_${id}", of), (s"applicationIn_${id}", of))
          if (isData) {
            members = members :+ ((s"init_${id}", of))
          }
          if (periodic || isData) {
            members = members :+ ((s"get_${id}", of))
          } else {
            members = members ++ ISZ((s"${id}_dispatch", of), (s"handle_${id}", of), (s"handle_${id}_base", of))
          }
        } else {
          if (isData) {
            members = members :+ ((s"init_${id}", of))
          }
          if (isEvent && !periodic) {
            members = members :+ ((s"event_handle_${id}", of))
          }
          if (periodic && !isData) {
            members = members :+ ((s"${id}_dispatched_", of))
          }
          if (periodic || isData) {
            members = members ++ ISZ((s"handle_${id}", of), (s"get_${id}", of), (s"${id}_msg_holder", of))
          } else {
            members = members :+ ((s"handle_${id}", of))
          }
        }
      } else {
        val derived: ISZ[String] =
          if (!invertTopicBinding && connected) getPortNames(connectionMap.get(p.path).get) else ownTopic
        val topics: Z = Generator.publisherTopicNames(p, derived).size
        members = members ++ (for (a <- pyEndpointAttributes(pyEndpointName(p), "publisher", topics)) yield (a, of))
        members = members :+ ((s"put_${id}", of))
        if (strictAADLMode) {
          members = members ++ ISZ((s"sendOut_${id}", of), (s"infrastructureOut_${id}", of), (s"applicationOut_${id}", of))
        }
      }
    }
    return members
  }

  // A lax periodic node's event and event-data inputs: each is consumed by the dispatch that sees it
  // (genPyTimeTriggeredCallerLax).  Empty for a sporadic node, whose event inputs each dispatch.
  def pyLaxEventInputs(component: AadlThread): ISZ[AadlPort] = {
    if (isSporadic(component)) {
      return IS()
    }
    return for (p <- Generator.generatedPorts(component)
                if p.direction == Direction.In && !p.isInstanceOf[AadlDataPort]) yield p
  }

  // The arguments to the rclpy Node constructor: the node name, plus the namespace when the model
  // assigns one (Generator.genCppNodeCtorArgs is the C++ counterpart).
  def genPyNodeCtorArgs(component: AadlThread): ST = {
    val nodeName = genNodeName(component)
    RosUtil.getRosNamespace(component) match {
      case string"" => return st"'${nodeName}'"
      case ns => return st"'${nodeName}', namespace='${ns}'"
    }
  }

  // The base class's call of Node's constructor (at the indentation of __init__'s body), its
  // arguments on lines of their own when a long node name or namespace would make it too long
  def genPySuperInit(component: AadlThread): ST = {
    val oneLine: ST = st"super().__init__(${genPyNodeCtorArgs(component)})"
    if (8 + oneLine.render.size <= pyMaxLineLength) {
      return oneLine
    }
    val nodeName = genNodeName(component)
    RosUtil.getRosNamespace(component) match {
      case string"" =>
        return (
          st"""super().__init__(
              |    '${nodeName}')""")
      case ns =>
        return (
          st"""super().__init__(
              |    '${nodeName}',
              |    namespace='${ns}')""")
    }
  }

  //================================================
  //  M e s s a g e   T y p e s
  //================================================

  // How Python code refers to a message type: the name it is bound to, and the import that binds
  // it.  C++ qualifies every type by namespace and needs none of this.
  @datatype class PyMsgType(val name: String,
                            val importDecl: PyImport)

  // A Python import: `import <module>` without a name, `from <module> import <name>` with one, and
  // `... as <alias>` with an alias.
  @datatype class PyImport(val module: String, val name: Option[String], val alias: Option[String]) {
    // the identifier the import binds in the importing module
    @strictpure def bound: String =
      if (alias.nonEmpty) alias.get
      else if (name.nonEmpty) name.get
      else ops.StringOps(module).split((c: C) => c == '.')(0)
  }

  @strictpure def pyImport(module: String): PyImport = PyImport(module, None(), None())

  @strictpure def pyFromImport(module: String, name: String): PyImport = PyImport(module, Some(name), None())

  // The standard-library modules the generated code imports; every other module is third party in
  // ament_flake8's (flake8-import-order's Google) grouping
  val pyStdlibModules: ISZ[String] = ISZ("collections", "copy", "threading", "time", "traceback", "typing")

  @strictpure def isPyIdentChar(c: C): B =
    ('a' <= c && c <= 'z') || ('A' <= c && c <= 'Z') || ('0' <= c && c <= '9') || c == '_'

  // The identifiers Python code uses: every maximal run of letters, digits and underscores in its
  // code, which includes the expressions inside an f-string's braces but not comments or the text
  // of string literals (a topic '/copy' or a log 'Received rclpy' is no use of the module copy or
  // rclpy).
  def pyIdentifiers(code: String): HashSSet[String] = {
    val cis: ISZ[C] = conversions.String.toCis(code)
    var ret = HashSSet.empty[String]
    var quote: C = ' ' // the quote character of the string being scanned, ' ' outside strings
    var triple: B = F
    var fString: B = F
    var braces: Z = 0 // inside an f-string: how deep in replacement fields the scan is
    @strictpure def isPrefixChar(c: C): B =
      c == 'f' || c == 'F' || c == 'r' || c == 'R' || c == 'b' || c == 'B' || c == 'u' || c == 'U'
    def scanIdentifier(from: Z): Z = {
      var j = from
      while (j < cis.size && isPyIdentChar(cis(j))) {
        j = j + 1
      }
      ret = ret + conversions.String.fromCis(ops.ISZOps(cis).slice(from, j))
      return j
    }
    var i: Z = 0
    while (i < cis.size) {
      val c: C = cis(i)
      if (quote == ' ') {
        if (c == '#') {
          while (i < cis.size && cis(i) != '\n') {
            i = i + 1
          }
        } else if (c == '\'' || c == '"') {
          // the string prefix, if any, is the run of letters just before the quote
          var k = i
          var prefixF: B = F
          var onlyPrefix: B = T
          while (k > 0 && isPyIdentChar(cis(k - 1))) {
            k = k - 1
            onlyPrefix = onlyPrefix && isPrefixChar(cis(k))
            prefixF = prefixF || cis(k) == 'f' || cis(k) == 'F'
          }
          fString = onlyPrefix && prefixF && i - k <= 2
          triple = i + 2 < cis.size && cis(i + 1) == c && cis(i + 2) == c
          quote = c
          braces = 0
          i = i + (if (triple) 3 else 1)
        } else if (isPyIdentChar(c)) {
          i = scanIdentifier(i)
        } else {
          i = i + 1
        }
      } else if (fString && braces > 0) {
        // an expression in an f-string's replacement field: code
        if (c == '}') {
          braces = braces - 1
          i = i + 1
        } else if (c == '{') {
          braces = braces + 1
          i = i + 1
        } else if ((c == '\'' || c == '"') && c != quote) {
          // a string inside the expression: its text is not code
          i = i + 1
          while (i < cis.size && cis(i) != c) {
            i = i + 1
          }
          i = i + 1
        } else if (isPyIdentChar(c)) {
          i = scanIdentifier(i)
        } else {
          i = i + 1
        }
      } else if (c == '\\') {
        i = i + 2
      } else if (fString && c == '{') {
        // '{{' is a literal brace, '{' opens a replacement field
        if (i + 1 < cis.size && cis(i + 1) == '{') {
          i = i + 2
        } else {
          braces = 1
          i = i + 1
        }
      } else if (c == quote && (!triple || (i + 2 < cis.size && cis(i + 1) == c && cis(i + 2) == c))) {
        i = i + (if (triple) 3 else 1)
        quote = ' '
        triple = F
        fString = F
      } else {
        i = i + 1
      }
    }
    return ret
  }

  // The import block of a generated Python file as ament_flake8 accepts it: only the imports whose
  // bound name the code (the rest of the file) uses; the standard library's first, then the
  // others, the two groups separated by a blank line; each group sorted by module, and the names a
  // from-import takes sorted and on one statement, both case-insensitively (flake8-import-order's
  // Google style); a statement longer than the line limit wrapped in parentheses.
  def pyImportBlock(imports: ISZ[PyImport], code: String): ST = {
    val used: HashSSet[String] = pyIdentifiers(code)
    var modules = ISZ[String]()
    for (i <- imports if used.contains(i.bound) && !ops.ISZOps(modules).contains(i.module)) {
      modules = modules :+ i.module
    }
    @strictpure def lower(s: String): String = ops.StringOps(s).toLower
    // a name of a from-import wrapped one per line; an aliased name too long for its line breaks
    // after `as`
    @strictpure def entry(n: String): ST =
      if (4 + n.size + 1 <= pyMaxLineLength || !ops.StringOps(n).contains(" as ")) st"$n,"
      else if (4 + ops.StringOps(n).stringIndexOf(" as ") + 3 <= pyMaxLineLength)
        st"""${ops.StringOps(n).substring(0, ops.StringOps(n).stringIndexOf(" as "))} as
            |${ops.StringOps(n).substring(ops.StringOps(n).stringIndexOf(" as ") + 4, n.size)},"""
      else
        st"""${ops.StringOps(n).substring(0, ops.StringOps(n).stringIndexOf(" as "))}
            |as
            |${ops.StringOps(n).substring(ops.StringOps(n).stringIndexOf(" as ") + 4, n.size)},"""
    def statements(std: B): ISZ[ST] = {
      var ret = ISZ[ST]()
      val mods: ISZ[String] = ops.ISZOps(for (m <- modules if ops.ISZOps(pyStdlibModules).contains(m) == std) yield m)
        .sortWith((a: String, b: String) => lower(a) < lower(b))
      for (m <- mods) {
        val ofModule: ISZ[PyImport] = for (i <- imports if i.module == m && used.contains(i.bound)) yield i
        if (ofModule.filter((i: PyImport) => i.name.isEmpty).nonEmpty) {
          ret = ret :+ st"import $m"
        }
        var names = ISZ[String]()
        for (i <- ofModule if i.name.nonEmpty) {
          val n: String = if (i.alias.nonEmpty) s"${i.name.get} as ${i.alias.get}" else i.name.get
          if (!ops.ISZOps(names).contains(n)) {
            names = names :+ n
          }
        }
        if (names.nonEmpty) {
          val sorted: ISZ[String] = ops.ISZOps(names).sortWith((a: String, b: String) => lower(a) < lower(b))
          val oneLine: ST = st"from $m import ${(sorted, ", ")}"
          ret = ret :+ (
            if (oneLine.render.size <= pyMaxLineLength) oneLine
            else
              st"""from $m import (
                  |    ${(for (n <- sorted) yield entry(n), "\n")}
                  |)""")
        }
      }
      return ret
    }
    val std: ISZ[ST] = statements(T)
    val others: ISZ[ST] = statements(F)
    return (
      if (std.isEmpty) st"${(others, "\n")}"
      else if (others.isEmpty) st"${(std, "\n")}"
      else
        st"""${(std, "\n")}
            |
            |${(others, "\n")}""")
  }

  // ament_flake8's line limit
  val pyMaxLineLength: Z = 99

  // The words that may stand around a line's one long name without making the line splittable:
  // the statement keywords before it, and the operators and constants after it
  val pyUnitKeywords: ISZ[String] = ISZ("def", "class", "return", "if", "elif", "while", "for", "with", "assert",
    "match", "case", "not", "is", "None", "True", "False", "and", "or", "in", "await", "as")

  // A line too long that nothing could split, because it holds a single unit a long model, node or
  // port name makes too long: an import (its module path); or one dotted name
  // (`self.<port>_subscription_`) or string literal (a topic name, prefix included), optionally after
  // a keyword argument's `name=`, with nothing around it but brackets, punctuation, operators,
  // digits and Python keywords (`def <name>(`, `[self.<name>,`, `self.<name>) == 0:`,
  // `if self.<name>() is not None:`).  Such a line is exempted from the line limit.  Any other long
  // line is left as it is, for its template to split: the generated packages' flake8 test fails until
  // it does.
  def pyUnwrappable(content: String): B = {
    if (ops.StringOps(content).startsWith("from ") || ops.StringOps(content).startsWith("import ")) {
      return T
    }
    val cis: ISZ[C] = conversions.String.toCis(content)
    var units: Z = 0 // names other than keywords, and string literals
    var i: Z = 0
    while (i < cis.size) {
      val c: C = cis(i)
      if (c == '\'' || c == '"') {
        i = i + 1
        while (i < cis.size && cis(i) != c) {
          i = i + (if (cis(i) == '\\') 2 else 1)
        }
        i = i + 1
        units = units + 1
      } else if (isPyIdentChar(c) && !('0' <= c && c <= '9')) {
        // a dotted name (self.x.y counts once), a keyword, a keyword argument's name, or a string
        // literal's prefix
        val start: Z = i
        while (i < cis.size && (isPyIdentChar(cis(i)) || cis(i) == '.')) {
          i = i + 1
        }
        val word: String = conversions.String.fromCis(ops.ISZOps(cis).slice(start, i))
        val isPrefix: B = i < cis.size && (cis(i) == '\'' || cis(i) == '"') && i - start <= 2
        val isKeywordArg: B = i < cis.size && cis(i) == '=' && (i + 1 >= cis.size || cis(i + 1) != '=')
        if (!isPrefix && !isKeywordArg && !ops.ISZOps(pyUnitKeywords).contains(word)) {
          units = units + 1
        }
      } else {
        i = i + 1
      }
    }
    return units == 1
  }

  // For each character of a line of Python code: whether it is in a string literal, and how deep
  // in brackets it is (the brackets of string text not counted); and the depth after the line
  def pyLineStructure(cis: ISZ[C]): (ISZ[B], ISZ[Z], Z) = {
    var inString = ISZ[B]()
    var depth = ISZ[Z]()
    var quote: C = ' '
    var d: Z = 0
    var i: Z = 0
    while (i < cis.size) {
      val c: C = cis(i)
      if (quote != ' ') {
        inString = inString :+ T
        depth = depth :+ d
        if (c == '\\' && i + 1 < cis.size) {
          inString = inString :+ T
          depth = depth :+ d
          i = i + 1
        } else if (c == quote) {
          quote = ' '
        }
      } else if (c == '\'' || c == '"') {
        quote = c
        inString = inString :+ T
        depth = depth :+ d
      } else {
        if (c == ')' || c == ']' || c == '}') {
          d = d - 1
        }
        inString = inString :+ F
        depth = depth :+ d
        if (c == '(' || c == '[' || c == '{') {
          d = d + 1
        }
      }
      i = i + 1
    }
    return (inString, depth, d)
  }

  // A code line too long, split as a formatter would, at its own structure: `x = y` as `x = (` and
  // `y)`; `return x` as `return (` and `x)`; an if/elif/while/match condition as `<keyword> (`, its
  // operands (split at top-level operators) and `):` on lines of their own; otherwise after its first
  // top-level opening bracket, one argument per line.  Continuations are indented 4; a compound
  // statement's header (def, class, for, with, a condition) closes on a line of its own at the
  // statement's indentation, as pycodestyle wants it told apart from the block.  Each new line is
  // split again if still too long; a line nothing splits is returned as it is.  Only a line whose
  // brackets close within it is split, and string literals are never broken.
  def pyBreakLine(line: String, fuel: Z): ISZ[String] = {
    val cis: ISZ[C] = conversions.String.toCis(line)
    if (cis.size <= pyMaxLineLength || fuel <= 0) {
      return ISZ(line)
    }
    var indent: Z = 0
    while (indent < cis.size && cis(indent) == ' ') {
      indent = indent + 1
    }
    val pad: String = conversions.String.fromCis(ops.ISZOps(cis).slice(0, indent))
    val content: ISZ[C] = ops.ISZOps(cis).slice(indent, cis.size)
    if (content.size == 0 || content(0) == '#') {
      return ISZ(line)
    }
    val (inString, depth, after) = pyLineStructure(content)
    if (after != 0) {
      // the line opens or closes brackets it does not close or open: part of a statement that
      // spans lines, which only its template can split
      return ISZ(line)
    }
    for (k <- 0 until content.size) {
      if (!inString(k) && content(k) == '#') {
        // a comment at the end of the line: splitting would put the code after it
        return ISZ(line)
      }
    }
    @strictpure def text(from: Z, to: Z): String = conversions.String.fromCis(ops.ISZOps(content).slice(from, to))
    def again(lines: ISZ[String]): ISZ[String] = {
      var ret = ISZ[String]()
      for (l <- lines) {
        ret = ret ++ pyBreakLine(l, fuel - 1)
      }
      return ret
    }
    val startsWith: String => B = (k: String) => ops.StringOps(text(0, content.size)).startsWith(k)
    // return x
    if (startsWith("return ") && !(content(7) == '(')) {
      return again(ISZ(st"${pad}return (".render, st"$pad    ${text(7, content.size)})".render))
    }
    // if/elif/while <condition>: as `<keyword> (<operand>` and, one per line, `<operator> <operand>`,
    // the last closing the parenthesis -- at the condition's top-level comparison and boolean
    // operators (a break before a binary operator, W503, is in flake8's default ignore list)
    val conditionKeyword: String =
      if (startsWith("if ")) "if" else if (startsWith("elif ")) "elif" else if (startsWith("while ")) "while"
      else if (startsWith("match ")) "match" else ""
    if (conditionKeyword != "" && content(content.size - 1) == ':') {
      val operators: ISZ[String] = ISZ(" is not ", " not in ", " is ", " == ", " != ", " and ", " or ", " in ")
      val condStart: Z = conditionKeyword.size + 1
      val condEnd: Z = content.size - 1
      var cuts = ISZ[(Z, String)]() // where each operator starts, and the operator
      var k: Z = condStart
      while (k < condEnd) {
        var matched: String = ""
        if (!inString(k) && depth(k) == 0) {
          for (op <- operators if matched == "") {
            val ocis: ISZ[C] = conversions.String.toCis(op)
            if (k + ocis.size <= condEnd && ops.ISZOps(content).slice(k, k + ocis.size) == ocis) {
              matched = op
            }
          }
        }
        if (matched != "") {
          cuts = cuts :+ ((k, ops.StringOps(matched).trim))
          k = k + matched.size
        } else {
          k = k + 1
        }
      }
      // `<keyword> (` alone, the condition (or match subject) on lines of their own indented 4, and
      // `):` on a line of its own at the keyword's indentation (attached to a line indented like
      // the block, it would be pycodestyle's E125)
      val cont: String = st"$pad    ".render
      var lines = ISZ[String](st"$pad$conditionKeyword (".render)
      if (cuts.isEmpty) {
        // no operator to split at: the condition, split in turn
        lines = lines ++ pyBreakLine(st"$cont${text(condStart, condEnd)}".render, fuel - 1)
      } else {
        // the first operand and each `<operator> <operand>` on lines of their own; an operand line
        // still too long is split in turn (its brackets balance)
        lines = lines ++ pyBreakLine(st"$cont${text(condStart, cuts(0)._1)}".render, fuel - 1)
        for (c <- 0 until cuts.size) {
          val operandStart: Z = cuts(c)._1 + cuts(c)._2.size + 2
          val operandEnd: Z = if (c + 1 < cuts.size) cuts(c + 1)._1 else condEnd
          val together: String = st"$cont${cuts(c)._2} ${text(operandStart, operandEnd)}".render
          if (together.size <= pyMaxLineLength) {
            lines = lines :+ together
          } else {
            // the operator on a line of its own, then the operand, split in turn
            lines = lines :+ st"$cont${cuts(c)._2}".render
            lines = lines ++ pyBreakLine(st"$cont${text(operandStart, operandEnd)}".render, fuel - 1)
          }
        }
      }
      return lines :+ st"$pad):".render
    }
    // x = y, at the first top-level plain assignment
    var i: Z = 0
    while (i < content.size) {
      if (!inString(i) && depth(i) == 0 && content(i) == '=' && i > 0 && content(i - 1) == ' ' &&
        i + 2 < content.size && content(i + 1) == ' ' && content(i + 2) != '(') {
        return again(ISZ(st"$pad${text(0, i + 1)} (".render, st"$pad    ${text(i + 2, content.size)})".render))
      }
      i = i + 1
    }
    // f(a, b) and the like, after the first top-level opening bracket
    // the first top-level bracket with something inside (an empty pair, as in get_logger(), splits
    // nothing)
    var open: Z = -1
    i = 0
    while (i < content.size && open < 0) {
      if (!inString(i) && depth(i) == 0 && (content(i) == '(' || content(i) == '[') &&
        i + 1 < content.size && !(content(i + 1) == ')' || content(i + 1) == ']')) {
        open = i
      }
      i = i + 1
    }
    if (open < 0) {
      return ISZ(line)
    }
    var close: Z = open + 1
    while (close < content.size && !(!inString(close) && depth(close) == 0 && (content(close) == ')' || content(close) == ']'))) {
      close = close + 1
    }
    if (close >= content.size || close == open + 1) {
      return ISZ(line)
    }
    var args = ISZ[String]()
    var from: Z = open + 1
    for (k <- open + 1 until close) {
      if (!inString(k) && depth(k) == 1 && content(k) == ',') {
        args = args :+ ops.StringOps(text(from, k)).trim
        from = k + 1
      }
    }
    args = args :+ ops.StringOps(text(from, close)).trim
    val compound: B = startsWith("def ") || startsWith("class ") || startsWith("if ") || startsWith("elif ") ||
      startsWith("while ") || startsWith("for ") || startsWith("with ")
    // one argument per line, indented 4; a compound statement's header closes on a line of its own
    // at the statement's indentation (attached to an argument line indented like the block, its
    // closing would be pycodestyle's E125); no trailing comma is added, which in a subscript would
    // make a tuple
    var lines = ISZ[String](st"$pad${text(0, open + 1)}".render)
    for (k <- 0 until args.size) {
      lines = lines :+ (
        if (k < args.size - 1) st"$pad    ${args(k)},".render
        else if (compound) st"$pad    ${args(k)}".render
        else st"$pad    ${args(k)}${text(close, content.size)}".render)
    }
    if (compound) {
      lines = lines :+ st"$pad${text(close, content.size)}".render
    }
    return again(lines)
  }

  // A comment line too long, as several comment lines at its indentation; a word that does not fit
  // on a line of its own (a long name) keeps its line, exempted from the limit
  def pyWrapComment(line: String): ISZ[String] = {
    val cis: ISZ[C] = conversions.String.toCis(line)
    var indent: Z = 0
    while (indent < cis.size && cis(indent) == ' ') {
      indent = indent + 1
    }
    val prefix: String = st"${conversions.String.fromCis(ops.ISZOps(cis).slice(0, indent))}# ".render
    val text: String = ops.StringOps(ops.StringOps(conversions.String.fromCis(ops.ISZOps(cis).slice(indent, cis.size))).substring(1, cis.size - indent)).trim
    var ret = ISZ[String]()
    var current: String = ""
    for (word <- ops.StringOps(text).split((c: C) => c == ' ')) {
      val candidate: String = if (current == "") word else st"$current $word".render
      if (prefix.size + candidate.size <= pyMaxLineLength || current == "") {
        current = candidate
      } else {
        ret = ret :+ st"$prefix$current".render
        current = word
      }
    }
    if (current != "") {
      ret = ret :+ st"$prefix$current".render
    }
    return for (l <- ret) yield (if (l.size > pyMaxLineLength) st"$l  # noqa: E501".render else l)
  }

  // A generated Python file's text as written: no line ends in whitespace, no more blank lines in a
  // row than pycodestyle allows -- one before an indented line, two before a top-level one (E303)
  // --, a long comment wrapped and a long line no template could wrap exempted from the line limit
  // (E501), and the file ends in exactly one newline (W291/W293, W391).  The generated files have
  // no multi-line string literals and no backslash continuations, whose text this would change.
  def pyFinish(file: ST): ST = {
    // the lines, empty ones included (StringOps.split drops empty segments)
    val text: ISZ[C] = conversions.String.toCis(file.render)
    var lines = ISZ[String]()
    var from: Z = 0
    for (i <- 0 until text.size) {
      if (text(i) == '\n') {
        lines = lines :+ conversions.String.fromCis(ops.ISZOps(text).slice(from, i))
        from = i + 1
      }
    }
    lines = lines :+ conversions.String.fromCis(ops.ISZOps(text).slice(from, text.size))
    var trimmed = ISZ[String]()
    for (line <- lines) {
      val cis: ISZ[C] = conversions.String.toCis(line)
      var end = cis.size
      while (end > 0 && (cis(end - 1) == ' ' || cis(end - 1) == '\t' || cis(end - 1) == '\r')) {
        end = end - 1
      }
      trimmed = trimmed :+ conversions.String.fromCis(ops.ISZOps(cis).slice(0, end))
    }
    var last = trimmed.size
    while (last > 0 && trimmed(last - 1) == "") {
      last = last - 1
    }
    var kept = ISZ[String]()
    var blanks: Z = 0
    for (i <- 0 until last) {
      val line: String = trimmed(i)
      if (line == "") {
        blanks = blanks + 1
      } else {
        val allowed: Z = if (ops.StringOps(line).startsWith(" ")) 1 else 2
        for (_ <- 0 until (if (blanks < allowed) blanks else allowed)) {
          kept = kept :+ ""
        }
        blanks = 0
        val content: String = ops.StringOps(line).trim
        if (line.size <= pyMaxLineLength || ops.StringOps(line).contains("# noqa")) {
          kept = kept :+ line
        } else if (ops.StringOps(content).startsWith("#")) {
          kept = kept ++ pyWrapComment(line)
        } else {
          // split as a formatter would; what is still too long is exempted if it is one unit, and
          // otherwise left for its template to wrap (the packages' flake8 test fails until it does)
          for (l <- pyBreakLine(line, 6)) {
            if (l.size > pyMaxLineLength && pyUnwrappable(ops.StringOps(l).trim)) {
              // one unit: its closing brackets (and a block's colon) go on a line of their own when
              // that lets the unit fit (pycodestyle's E123, a closer at the hanging indentation, is
              // in flake8's default ignore list); otherwise the line is exempted
              val cis: ISZ[C] = conversions.String.toCis(l)
              var cut: Z = cis.size
              while (cut > 0 && (cis(cut - 1) == ')' || cis(cut - 1) == ']' || cis(cut - 1) == '}' || cis(cut - 1) == ':')) {
                cut = cut - 1
              }
              var indent: Z = 0
              while (indent < cis.size && cis(indent) == ' ') {
                indent = indent + 1
              }
              // a bracket the remaining part opens but leaves open (the `[0` of `self.x[0])`) moves
              // along with what closes it, so no bracket pair is split across the two lines; that is
              // only valid when the line continues a bracket opened on an earlier line (one of its
              // trailing closers closes that bracket), where a newline does not end the statement
              var closers: Z = 0
              for (k <- cut until cis.size) {
                if (cis(k) != ':') {
                  closers = closers + 1
                }
              }
              var opened = ISZ[Z]()
              var quote: C = ' '
              var k: Z = indent
              while (k < cut) {
                val c: C = cis(k)
                if (quote != ' ') {
                  if (c == '\\') {
                    k = k + 1
                  } else if (c == quote) {
                    quote = ' '
                  }
                } else if (c == '\'' || c == '"') {
                  quote = c
                } else if (c == '(' || c == '[' || c == '{') {
                  opened = opened :+ k
                } else if ((c == ')' || c == ']' || c == '}') && opened.nonEmpty) {
                  opened = ops.ISZOps(opened).dropRight(1)
                }
                k = k + 1
              }
              val movable: B =
                if (opened.nonEmpty) quote == ' ' && closers > opened.size
                // (only a part that starts with a closing bracket moves: a newline before a bare
                // `:` would end the statement)
                else cut < cis.size && (cis(cut) == ')' || cis(cut) == ']' || cis(cut) == '}')
              if (opened.nonEmpty) {
                cut = opened(0)
              }
              if (movable && cut < cis.size && cut <= pyMaxLineLength && cut > indent) {
                kept = kept :+ conversions.String.fromCis(ops.ISZOps(cis).slice(0, cut))
                kept = kept :+ conversions.String.fromCis(ops.ISZOps(cis).slice(0, indent) ++ ops.ISZOps(cis).slice(cut, cis.size))
              } else {
                kept = kept :+ st"$l  # noqa: E501".render
              }
            } else {
              kept = kept :+ l
            }
          }
        }
      }
    }
    // in a wrapped from-import, an exempted last name that fits without its optional trailing comma
    // loses the comma, and the exemption (only there: elsewhere a trailing comma can make a tuple)
    val noqa: String = "  # noqa: E501"
    var finished = ISZ[String]()
    var inImport: B = F
    for (k <- 0 until kept.size) {
      val l: String = kept(k)
      val content: String = ops.StringOps(l).trim
      if (ops.StringOps(content).startsWith("from ") && (ops.StringOps(content).endsWith("(") || ops.StringOps(content).endsWith(s"($noqa"))) {
        inImport = T
      }
      val bare: String =
        if (ops.StringOps(l).endsWith(st",$noqa".render)) ops.StringOps(l).substring(0, l.size - noqa.size - 1) else ""
      val closesNext: B = k + 1 < kept.size && ops.StringOps(kept(k + 1)).trim == ")"
      finished = finished :+ (if (inImport && bare != "" && closesNext && bare.size <= pyMaxLineLength) bare else l)
      if (content == ")") {
        inImport = F
      }
    }
    return st"""${(finished, "\n")}
               |"""
  }

  // The module-level names the generated Python imports, which a message type must not shadow: a
  // native rosgraph_msgs/Clock imported as Clock would replace rclpy's Clock in the timer, and a
  // generated record named Node would replace the nodes' base class.
  val pyReservedNames: ISZ[String] = ISZ("rclpy", "Node", "deque", "Union", "threading", "copy", "time",
    "traceback", callback_group_type, "Clock", "ClockType", "MultiThreadedExecutor", "ExternalShutdownException",
    "InvalidHandle", "message_to_yaml")

  // The module-level names the generated Python defines for the model being generated: each node's
  // class and base class, the runners' main, and the enum converter's enumToString.  A message type
  // must not shadow these either -- a node class named like a message type would replace it in its
  // own user file.  Set by genPyNodePkg before any file is generated, as Generator.topicBindings is.
  var pyGeneratedNames: ISZ[String] = ISZ()

  def pyDefinedNames(threadComponents: ISZ[AadlThread]): ISZ[String] = {
    var names: ISZ[String] = ISZ(py_src_node_entry_point_name, "enumToString")
    for (t <- threadComponents) {
      names = names :+ genNodeName(t) :+ s"${genNodeName(t)}_base"
    }
    return names
  }

  // A generated type is imported under its own name from the interfaces package, and a
  // platform-provided type from its native package under its own name -- unless that name is one
  // the generated code binds itself (pyReservedNames, pyGeneratedNames), or, for a
  // platform-provided type, also the name of another type in the model (a generated type, the
  // interfaces package's Empty, or a type of the same name from another native package).  Then it
  // is bound to <package>_<name>, extended with underscores until that alias is itself free of
  // every such name and of every message type's own name.  The decision is taken over the whole
  // model rather than per file, so a type has the same Python name in every file that uses it.
  def pyMsgType(dtype: Ros2Datatype, interfacesPackageName: String,
                datatypeMap: Map[AadlType, Ros2Datatype]): PyMsgType = {
    val bound: ISZ[String] = pyReservedNames ++ pyGeneratedNames
    val taken: B = ISZOps(bound).contains(dtype.name)
    val packageName: String = dtype.nativePackageOpt match {
      case Some(nativePackage) => nativePackage
      case _ => interfacesPackageName
    }
    val needsAlias: B = dtype.nativePackageOpt match {
      case Some(_) =>
        var clash: B = taken || dtype.name == emptyMsgTypeName
        for (other <- datatypeMap.values) {
          if (other.name == dtype.name && other.nativePackageOpt != dtype.nativePackageOpt) {
            clash = T
          }
        }
        clash
      case _ => taken
    }
    if (!needsAlias) {
      return PyMsgType(dtype.name, pyFromImport(s"${packageName}.msg", dtype.name))
    }
    var alias: String = s"${packageName}_${dtype.name}"
    var aliasTaken: B = T
    while (aliasTaken) {
      aliasTaken = ISZOps(bound).contains(alias) || alias == emptyMsgTypeName
      for (other <- datatypeMap.values) {
        if (other.name == alias) {
          aliasTaken = T
        }
      }
      if (aliasTaken) {
        alias = s"${alias}_"
      }
    }
    return PyMsgType(alias, PyImport(s"${packageName}.msg", Some(dtype.name), Some(alias)))
  }

  @strictpure def emptyMsgType(interfacesPackageName: String): PyMsgType =
    PyMsgType(emptyMsgTypeName, pyFromImport(s"${interfacesPackageName}.msg", emptyMsgTypeName))

  // The Python counterpart of Generator.genPortDatatype: the type a port's messages are carried
  // in.  Event ports carry the interfaces package's Empty.
  def genPortMsgType(port: AadlPort, interfacesPackageName: String, datatypeMap: Map[AadlType, Ros2Datatype],
                     reporter: Reporter): PyMsgType = {
    def resolve(aadlType: AadlType): PyMsgType = {
      datatypeMap.get(aadlType) match {
        case Some(dtype) => return pyMsgType(dtype, interfacesPackageName, datatypeMap)
        case _ =>
          reporter.error(None(), toolName, s"Port ${port.identifier}: datatype unknown, setting datatype to Empty")
          return emptyMsgType(interfacesPackageName)
      }
    }

    port match {
      case dp: AadlDataPort => return resolve(dp.aadlType)
      case edp: AadlEventDataPort => return resolve(edp.aadlType)
      case _ => return emptyMsgType(interfacesPackageName)
    }
  }

  // The Python name of a port's payload type
  def genPortDatatype(port: AadlPort, interfacesPackageName: String, datatypeMap: Map[AadlType, Ros2Datatype],
                      reporter: Reporter): String = {
    return genPortMsgType(port, interfacesPackageName, datatypeMap, reporter).name
  }

  // The imports binding the payload types of the given ports, each once, in port order
  def genPortTypeImports(ports: ISZ[AadlPort], interfacesPackageName: String,
                         datatypeMap: Map[AadlType, Ros2Datatype], reporter: Reporter): ISZ[PyImport] = {
    var imports: ISZ[PyImport] = ISZ()
    for (p <- ports) {
      val importDecl: PyImport = genPortMsgType(p, interfacesPackageName, datatypeMap, reporter).importDecl
      if (!ISZOps(imports).contains(importDecl)) {
        imports = imports :+ importDecl
      }
    }
    return imports
  }

  //================================================
  //  T i m e r s
  //================================================

  // ns as a Python float literal in seconds, written exactly in decimal (1001000000 -> "1.001")
  def nsToSecondsLiteral(ns: Z): String = {
    val whole: Z = ns / 1000000000
    val frac: Z = ns % 1000000000
    if (frac == 0) {
      return s"${whole}.0"
    }
    var fracS: String = s"${frac}"
    while (fracS.size < 9) {
      fracS = s"0${fracS}"
    }
    while (conversions.String.toCis(fracS)(fracS.size - 1) == '0') {
      fracS = ops.StringOps(fracS).substring(0, fracS.size - 1)
    }
    return s"${whole}.${fracS}"
  }

  // A periodic node's dispatch timer.  rclcpp's create_wall_timer takes the period as an integer
  // number of nanoseconds on a steady clock; rclpy's create_timer takes float seconds on the node's
  // clock, which follows ROS time.  So the clock is made steady explicitly, and the exact period is
  // set as an integer: create_timer converts its float back with int(s * 1e9), which can lose a
  // nanosecond (1.001 s becomes 1000999999 ns).  The timer is created stopped and started by
  // reset() only once the integer period is in place, because setting timer_period_ns changes the
  // period but not a deadline already scheduled, so a running timer's first period would still be
  // the float-derived one.
  //
  // The seconds passed to create_timer therefore only bootstrap the stopped timer.  They are the
  // period written exactly, for readability, except at or above 2^53 ns (about 104 days): there the
  // float conversion can round past the largest signed 64-bit period create_timer accepts, so a
  // placeholder second is passed instead.
  def genPyTimer(component: AadlThread, callbackName: String, reporter: Reporter): ST = {
    val periodNs: Z = RosUtil.periodNs(component, reporter)
    // the first argument, with its comma, so that the placeholder can carry an end-of-line comment
    val bootstrapArg: String =
      if (periodNs < z"9007199254740992") s"${nsToSecondsLiteral(periodNs)},"
      else "1.0,  # placeholder; the period is set exactly below"
    return (
      st"""self.periodTimer_ = self.create_timer(
          |    ${bootstrapArg}
          |    self.${callbackName},
          |    callback_group=self.${callback_group_name},
          |    clock=Clock(clock_type=ClockType.STEADY_TIME),
          |    autostart=False)
          |self.periodTimer_.timer_period_ns = ${periodNs}
          |self.periodTimer_.reset()""")
  }

  //================================================
  //  L o g g i n g
  //================================================

  // The Python counterpart of Generator.genRosoutHandlerNote: a handler for an in rosout port must
  // not log through the ROS logger, since this node's own log records arrive on /rosout.  It ends in
  // `pass` so that it is a valid body on its own.
  @strictpure def genPyRosoutHandlerNote: ST =
    st"""# Deliberately does not log.  This node subscribes to /rosout, and a ROS node
        |# publishes its own log records there -- so logging here would feed this handler
        |# its own output and run away.  Write records to a file, a socket, or stdout;
        |# anything routed through the ROS logger comes back.
        |pass"""

  // The example "Received <port>" log line emitted into generated user code; msgExpr is the
  // Python expression holding the message
  @strictpure def genPyReceivedLog(port: AadlPort, msgExpr: String): ST =
    if (RosUtil.isRosoutPort(port)) genPyRosoutHandlerNote
    else
      st"""self.get_logger().info(
          |    f'Received ${port.identifier}: '
          |    f'{self.message_to_string(${msgExpr})}')"""

  //================================================
  //  Setup file for node source package (Python)
  //    Example: https://github.com/santoslab/ros-examples/blob/main/tempControl_ws/src/tc_py_pkg/setup.py
  //================================================

  // Regenerated on every run, like the C++ package's CMakeLists.txt (Generator.genCppCMakeListsFile),
  // and like it with a preserved block for the user's own additions: extra data files (configuration,
  // launch assets), console scripts and install requirements, as lists the generated setup() call
  // appends to its own.
  def genPySetupFile(modelName: String, threadComponents: ISZ[AadlThread]): (ISZ[String], ST, B, ISZ[Marker]) = {
    val top_level_package_nameT: String = genPyPackageName(modelName)
    val fileName: String = "setup.py"

    // The console scripts, <node>_exe -> <package>.base_code.<node>_runner:main, are built from the
    // node names rather than written out, so no line outgrows ament_flake8's limit however long
    // the package and node names are
    val nodeNames: ISZ[ST] = for (comp <- threadComponents) yield st"'${genNodeName(comp)}'"

    val marker = BlockMarker(
      id = "Additions within these tags will be preserved when re-running Codegen",
      beginPrefix = "#",
      optBeginSuffix = None(),
      endPrefix = "#",
      optEndSuffix = None())

    val setupFileBody =
      st"""# ${fileName}   in  src/${top_level_package_nameT}
          |
          |${CommentTemplate.invertedMarkerComment_hash}
          |
          |from setuptools import find_packages, setup
          |
          |package_name = '${top_level_package_nameT}'
          |
          |node_names = [
          |    ${(nodeNames, ",\n")},
          |]
          |
          |${marker.beginMarker}
          |# Entries the package adds to the generated ones below, e.g.
          |#     extra_data_files = [('share/' + package_name + '/config', ['config/params.yaml'])]
          |#     extra_console_scripts = ['my_tool = ' + package_name + '.user_code.my_tool:main']
          |# (keep the three names defined)
          |extra_data_files = []
          |extra_install_requires = []
          |extra_console_scripts = []
          |${marker.endMarker}
          |
          |setup(
          |    name=package_name,
          |    version='0.0.0',
          |    packages=find_packages(exclude=['test']),
          |    data_files=[
          |        ('share/ament_index/resource_index/packages',
          |            ['resource/' + package_name]),
          |        ('share/' + package_name, ['package.xml']),
          |    ] + extra_data_files,
          |    install_requires=['setuptools'] + extra_install_requires,
          |    zip_safe=True,
          |    maintainer='sireum',
          |    maintainer_email='sireum@todo.todo',
          |    description='TODO: Package description',
          |    license='TODO: License declaration',
          |    tests_require=['pytest'],
          |    entry_points={
          |        'console_scripts': [
          |            f'{n}${Generator.node_executable_filename_suffix} = {package_name}.base_code.{n}_runner:${py_src_node_entry_point_name}'
          |            for n in node_names
          |        ] + extra_console_scripts,
          |    },
          |)
        """

    val filePath: ISZ[String] = IS("src", top_level_package_nameT, fileName)

    return (filePath, pyFinish(setupFileBody), T, IS(marker))
  }

  def genPackageFilePkgDependencies(packages: ISZ[String]): ISZ[ST] = {
    var requirements: ISZ[ST] = IS()

    for (pkg <- packages) {
      requirements = requirements :+ st"<depend>${pkg}</depend>"
    }

    return requirements
  }

  //  Setup file for node source package
  //    Example: https://github.com/santoslab/ros-examples/blob/main/tempControl_ws/src/tc_py_pkg/setup.cfg
  def genCfgSetupFile(modelName: String): (ISZ[String], ST, B, ISZ[Marker]) = {
    val top_level_package_nameT: String = genPyPackageName(modelName)
    val fileName: String = "setup.cfg"

    val setupFileBody =
      st"""# ${fileName}   in  src/${top_level_package_nameT}
          |${CommentTemplate.doNotEditComment_hash}
          |[develop]
          |script_dir=$$base/lib/${top_level_package_nameT}
          |[install]
          |install_scripts=$$base/lib/${top_level_package_nameT}
       """

    val filePath: ISZ[String] = IS("src", top_level_package_nameT, fileName)

    return (filePath, setupFileBody, true, IS())
  }

  // The node package's manifest.  Like the C++ one (Generator.genCppPackageFile) it depends on the
  // interfaces package -- whose name does not follow the node language, see
  // Generator.genInterfacesPackageName -- and on the native packages supplying platform-provided
  // payload types, and it keeps a preserved block for the user's own dependencies.
  def genXmlPackageFile(modelName: String, nativePackages: ISZ[String]): (ISZ[String], ST, B, ISZ[Marker]) = {
    val top_level_package_nameT: String = genPyPackageName(modelName)
    val fileName: String = "package.xml"

    val marker = BlockMarker(
      id = "Additions within these tags will be preserved when re-running Codegen",
      beginPrefix = "<!--",
      optBeginSuffix = Some("-->"),
      endPrefix = "<!--",
      optEndSuffix = Some("-->")
    )

    val packages: ISZ[String] = ISZ[String](Generator.genInterfacesPackageName(modelName)) ++ nativePackages
    val pkgDependencies: ISZ[ST] = genPackageFilePkgDependencies(packages)

    val setupFileBody =
      st"""<?xml version="1.0"?>
          |<?xml-model href="http://download.ros.org/schema/package_format3.xsd" schematypens="http://www.w3.org/2001/XMLSchema"?>
          |
          |${CommentTemplate.invertedMarkerComment_xml}
          |
          |<package format="3">
          |  <name>${top_level_package_nameT}</name>
          |  <version>0.0.0</version>
          |  <description>TODO: Package description</description>
          |  <maintainer email="sireum@todo.todo">sireum</maintainer>
          |  <license>TODO: License declaration</license>
          |
          |  <depend>rclpy</depend>
          |  <depend>rosidl_runtime_py</depend>
          |  ${(pkgDependencies, "\n")}
          |
          |  ${marker.beginMarker}
          |
          |  ${marker.endMarker}
          |
          |  <test_depend>ament_copyright</test_depend>
          |  <test_depend>ament_flake8</test_depend>
          |  <test_depend>ament_pep257</test_depend>
          |  <test_depend>python3-pytest</test_depend>
          |
          |  <export>
          |    <build_type>ament_python</build_type>
          |  </export>
          |</package>
        """

    val filePath: ISZ[String] = IS("src", top_level_package_nameT, fileName)

    return (filePath, setupFileBody, T, IS(marker))
  }

  def genPyInitFile(packageName: String): (ISZ[String], ST, B, ISZ[Marker]) = {
    val fileName = "__init__.py"

    val fileBody =
      st"""${CommentTemplate.doNotEditComment_hash}
          |"""

    val filePath: ISZ[String] = IS("src", packageName, packageName, fileName)

    return (filePath, fileBody, T, IS())
  }

  def genPySubInitFile(modelName: String, subModelName: String): (ISZ[String], ST, B, ISZ[Marker]) = {
    val top_level_package_nameT: String = genPyPackageName(modelName)
    val fileName: String = "__init__.py"

    val setupFileBody =
      st"""${CommentTemplate.doNotEditComment_hash}
          |"""

    val filePath: ISZ[String] = IS("src", top_level_package_nameT, top_level_package_nameT, subModelName, fileName)

    return (filePath, setupFileBody, T, IS())
  }

  // The package's marker in the ament resource index: only its existence matters to ament, so the
  // "do not edit" line the resource writer requires does no harm there.
  def genPyResourceFile(modelName: String): (ISZ[String], ST, B, ISZ[Marker]) = {
    val top_level_package_nameT: String = genPyPackageName(modelName)

    val setupFileBody =
      st"""${CommentTemplate.doNotEditComment_hash}
          |"""

    val filePath: ISZ[String] = IS("src", top_level_package_nameT, "resource", top_level_package_nameT)

    return (filePath, setupFileBody, T, IS())
  }

  def genPyCopyrightFile(modelName: String): (ISZ[String], ST, B, ISZ[Marker]) = {
    val top_level_package_nameT: String = genPyPackageName(modelName)
    val fileName: String = "test_copyright.py"

    val setupFileBody =
      st"""# Copyright 2015 Open Source Robotics Foundation, Inc.
          |#
          |# Licensed under the Apache License, Version 2.0 (the "License");
          |# you may not use this file except in compliance with the License.
          |# You may obtain a copy of the License at
          |#
          |#     http://www.apache.org/licenses/LICENSE-2.0
          |#
          |# Unless required by applicable law or agreed to in writing, software
          |# distributed under the License is distributed on an "AS IS" BASIS,
          |# WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
          |# See the License for the specific language governing permissions and
          |# limitations under the License.
          |
          |${CommentTemplate.doNotEditComment_hash}
          |
          |from ament_copyright.main import main
          |import pytest
          |
          |
          |# Remove the `skip` decorator once the source file(s) have a copyright header
          |@pytest.mark.skip(reason='No copyright header has been placed in the generated source file.')
          |@pytest.mark.copyright
          |@pytest.mark.linter
          |def test_copyright():
          |    rc = main(argv=['.', 'test'])
          |    assert rc == 0, 'Found errors'
        """

    val filePath: ISZ[String] = IS("src", top_level_package_nameT, "test", fileName)

    return (filePath, setupFileBody, T, IS())
  }

  def genPyFlakeFile(modelName: String): (ISZ[String], ST, B, ISZ[Marker]) = {
    val top_level_package_nameT: String = genPyPackageName(modelName)
    val fileName: String = "test_flake8.py"

    val setupFileBody =
      st"""# Copyright 2017 Open Source Robotics Foundation, Inc.
          |#
          |# Licensed under the Apache License, Version 2.0 (the "License");
          |# you may not use this file except in compliance with the License.
          |# You may obtain a copy of the License at
          |#
          |#     http://www.apache.org/licenses/LICENSE-2.0
          |#
          |# Unless required by applicable law or agreed to in writing, software
          |# distributed under the License is distributed on an "AS IS" BASIS,
          |# WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
          |# See the License for the specific language governing permissions and
          |# limitations under the License.
          |
          |${CommentTemplate.doNotEditComment_hash}
          |
          |from ament_flake8.main import main_with_errors
          |import pytest
          |
          |
          |@pytest.mark.flake8
          |@pytest.mark.linter
          |def test_flake8():
          |    rc, errors = main_with_errors(argv=[])
          |    assert rc == 0, \
          |        'Found %d code style errors / warnings:\n' % len(errors) + \
          |        '\n'.join(errors)
        """

    val filePath: ISZ[String] = IS("src", top_level_package_nameT, "test", fileName)

    return (filePath, setupFileBody, T, IS())
  }

  def genPyPrepFile(modelName: String): (ISZ[String], ST, B, ISZ[Marker]) = {
    val top_level_package_nameT: String = genPyPackageName(modelName)
    val fileName: String = "test_prep257.py"

    val setupFileBody =
      st"""# Copyright 2015 Open Source Robotics Foundation, Inc.
          |#
          |# Licensed under the Apache License, Version 2.0 (the "License");
          |# you may not use this file except in compliance with the License.
          |# You may obtain a copy of the License at
          |#
          |#     http://www.apache.org/licenses/LICENSE-2.0
          |#
          |# Unless required by applicable law or agreed to in writing, software
          |# distributed under the License is distributed on an "AS IS" BASIS,
          |# WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
          |# See the License for the specific language governing permissions and
          |# limitations under the License.
          |
          |${CommentTemplate.doNotEditComment_hash}
          |
          |from ament_pep257.main import main
          |import pytest
          |
          |
          |@pytest.mark.linter
          |@pytest.mark.pep257
          |def test_pep257():
          |    rc = main(argv=['.', 'test'])
          |    assert rc == 0, 'Found code style errors / warnings'
        """

    val filePath: ISZ[String] = IS("src", top_level_package_nameT, "test", fileName)

    return (filePath, setupFileBody, T, IS())
  }

  //================================================
  //  Node files (Py)
  //    Example: https://github.com/santoslab/ros-examples/tree/main/tempControl_ws/src/tc_py_pkg/tc_py_pkg
  //================================================

  def genPyDataPortInitializerStrict(inDataPort: AadlPort, nodeName: String, portType: String): ST = {
    val portName = inDataPort.identifier

    val initializer: ST =
      st"""def init_${portName}(self, val):
          |    # Reachable from the initialize entry point, before the executor spins, so there is no
          |    # contention -- the lock is taken anyway to keep one rule: anything user code can call
          |    # takes state_lock_.  A copy is stored, as put_<port> stores one; it is made before the
          |    # lock is taken, which guards queue operations only.
          |    stored = copy.deepcopy(val)
          |    with self.state_lock_:
          |        self.enqueue(self.infrastructureIn_${portName}, stored)
        """
    return initializer
  }

  // Example:
  // self.subscription = self.create_subscription(
  //            String,
  //            'fanCmd',
  //            self.handle_fanCmd,
  //            10)
  // derivedTopicNames are the path-derived defaults; the topics actually subscribed to come from
  // Generator.subscriptionTopicNames, which applies the resolved bindings and pins rosout
  def genPyTopicSubscriptionStrict(inPort: AadlPort, portType: String, derivedTopicNames: ISZ[String]): ST = {
    val portName = pyEndpointName(inPort)
    val handlerName = inPort.identifier
    val outPortNames: ISZ[String] = Generator.subscriptionTopicNames(inPort, derivedTopicNames)

    val handler: ST = st"self.accept_${handlerName}"

    if (outPortNames.size == 1) {
      val topicName = outPortNames.apply(0)

      val portCode: ST =
        pyEndpointCreation(s"${portName}_subscription_", "create_subscription", ISZ[ST](st"${portType}", st"'${topicName}'", st"${handler}", st"1", st"callback_group=self.${callback_group_name}"))
      return portCode
    }

    // If the port is a fan in port
    var inputInstances: ISZ[ST] = IS()
    var counter = 1

    for (outPortName <- outPortNames) {
      inputInstances = inputInstances :+
        pyEndpointCreation(s"${portName}_subscription_${counter}", "create_subscription", ISZ[ST](st"${portType}", st"'${outPortName}'", st"${handler}", st"1", st"callback_group=self.${callback_group_name}"))
      counter = counter + 1
    }

    val fanPortCode: ST =
      st"${(inputInstances, "\n")}"

    return fanPortCode
  }

  // The dispatch of a sporadic node's event or event-data input, run on the dispatch worker
  // (genPyDispatchMachinery).  As in the C++, the handler runs outside state_lock_.
  def genPyDispatchStrict(inPort: AadlPort, portType: String): ST = {
    val handlerName = inPort.identifier

    val dispatch: ST =
      st"""def ${handlerName}_dispatch(self):
        |    with self.state_lock_:
        |        taken = self.receiveInputs(
        |            self.infrastructureIn_${handlerName},
        |            self.applicationIn_${handlerName})
        |        if len(self.applicationIn_${handlerName}) == 0:
        |            return
        |        arrival = self.applicationIn_${handlerName}.popleft()
        |    # The copies are made outside state_lock_ (freezeInputs).  The arrival is consumed by this
        |    # dispatch; the handler gets a copy, as every value user code receives is one, so it cannot
        |    # change the object the middleware delivered.
        |    self.freezeInputs(taken)
        |    dispatched = copy.deepcopy(arrival)
        |    # Deliberately outside state_lock_: the handler is user code and calls
        |    # put_<port>/get_<port>, which take that lock themselves.
        |    self.handle_${handlerName}_base(dispatched)
        |    self.sendOutputs()
      """

    return dispatch
  }

  // A subscription callback.  It only records the arrival under state_lock_ and, for a sporadic
  // node's event or event-data input, asks the dispatch worker for a dispatch; it never runs user code.
  def genPyMessageAcceptor(inPort: AadlPort, dispatchesOnArrival: B): ST = {
    val handlerName = inPort.identifier

    val handler: ST =
      if (!dispatchesOnArrival) st"self.enqueue(self.infrastructureIn_${handlerName}, msg)"
      else
        st"""self.enqueue(self.infrastructureIn_${handlerName}, msg)
            |self.request_dispatch_(self.${handlerName}_dispatch)"""

    val method: ST =
      st"""def accept_${handlerName}(self, msg):
          |    with self.state_lock_:
          |        ${handler}
        """
    return method
  }

  def genPyInfrastructureInQueue(inPort: AadlPort): ST = {
    val portName = inPort.identifier

    val inMsgQueue: ST =
      st"self.infrastructureIn_${portName} = deque()"
    return inMsgQueue
  }

  def genPyApplicationInQueue(inPort: AadlPort): ST = {
    val portName = inPort.identifier

    val inMsgQueue: ST =
      st"self.applicationIn_${portName} = deque()"
    return inMsgQueue
  }

  // isEventInput: a periodic node's event or event-data input, which holds only what arrived since
  // the last dispatch
  def genPyGetApplicationInValue(inPort: AadlPort, isEventInput: B): ST = {
    val portName = inPort.identifier
    val absent: String =
      if (isEventInput) "None when nothing arrived since the last dispatch"
      else "None before the first value"

    val subscriptionMessageHeader: ST =
      st"""def get_${portName}(self):
         |    # Called from the compute entry point, which runs without state_lock_ held.  Returns
         |    # a copy, so the caller cannot change the dispatch's input -- or
         |    # ${absent}.
         |    # The copy is made after the lock is released: a stored value is only ever replaced,
         |    # never changed in place.
         |    with self.state_lock_:
         |        if len(self.applicationIn_${portName}) == 0:
         |            return None
         |        stored = self.applicationIn_${portName}[0]
         |    return copy.deepcopy(stored)
       """
    return subscriptionMessageHeader
  }

  def genPySubscriptionHandlerVirtualStrict(inPort: AadlPort, portType: String): ST = {
    val handlerName = inPort.identifier

    var handlerCode: ST = st""
    if (isEventPort(portType)) {
      handlerCode =
        st"""def handle_${handlerName}(self):
           |    raise NotImplementedError('Subclasses must implement this method')
         """
    } else {
      handlerCode =
        st"""def handle_${handlerName}(self, msg):
            |    raise NotImplementedError('Subclasses must implement this method')
          """
    }

    return handlerCode
  }

  def genPySubscriptionHandlerBaseSporadic(inPort: AadlPort, portType: String): ST = {
    val handlerName = inPort.identifier

    var handlerCode: ST = st""
    if (isEventPort(portType)) {
      handlerCode =
        st"""def handle_${handlerName}_base(self, msg):
          |    self.handle_${handlerName}()
        """
    }
    else {
      handlerCode =
        st"""def handle_${handlerName}_base(self, msg):
          |    if type(msg) is ${portType}:
          |        self.handle_${handlerName}(msg)
          |    else:
          |        self.get_logger().error(
          |            'Receiving wrong type of variable on port ${handlerName}.\n'
          |            "This shouldn't be possible.  If you are seeing this message, please notify "
          |            "this tool's current maintainer.")
        """
    }
    return handlerCode
  }

  // Example:
  // self.${portName}_publisher = self.create_publisher(
  //     Int32,
  //     "${inPortName}",
  //     10,
  //     callback_group=self.${callback_group_name})
  // derivedTopicNames as for genPyTopicSubscriptionStrict, resolved by Generator.publisherTopicNames
  def genPyTopicPublisher(outPort: AadlPort, portType: String, derivedTopicNames: ISZ[String]): ST = {
    val portName = pyEndpointName(outPort)
    val inPortNames: ISZ[String] = Generator.publisherTopicNames(outPort, derivedTopicNames)

    if (inPortNames.size == 1) {
      val inPortName = inPortNames.apply(0)

      val portCode: ST =
        pyEndpointCreation(s"${portName}_publisher_", "create_publisher", ISZ[ST](st"${portType}", st"'${inPortName}'", st"1"))
      return portCode
    }

    // If the port is a fan out port
    var outputInstances: ISZ[ST] = IS()
    var counter = 1

    for (inPortName <- inPortNames) {
      outputInstances = outputInstances :+
        pyEndpointCreation(s"${portName}_publisher_${counter}", "create_publisher", ISZ[ST](st"${portType}", st"'${inPortName}'", st"1"))
      counter = counter + 1
    }

    val fanPortCode: ST =
      st"${(outputInstances, "\n")}"

    return fanPortCode
  }

  // derivedTopicNames are the defaults passed to genPyTopicPublisher; publishing goes to exactly the
  // publishers it created, one per resolved topic (Generator.publisherTopicNames), which can be
  // fewer than the port's connections when several are bound to one topic.
  def genPyTopicPublishMethodStrict(outPort: AadlPort, portType: String, derivedTopicNames: ISZ[String]): ST = {
    val portName = pyEndpointName(outPort)
    val handlerName = outPort.identifier
    val inputPortCount: Z = Generator.publisherTopicNames(outPort, derivedTopicNames).size

    var publishers: ISZ[ST] = IS()
    if (inputPortCount == 1) {
      publishers = publishers :+
        st"self.${portName}_publisher_.publish(msg)"
    }
    else {
      for (i <- 1 to inputPortCount) {
        publishers = publishers :+
          st"self.${portName}_publisher_${i}.publish(msg)"
      }
    }

    val publisherCode: ST =
      st"""def sendOut_${handlerName}(self, msg):
         |    if type(msg) is ${portType}:
         |        ${(publishers, "\n")}
         |    else:
         |        self.get_logger().error(
         |            'Sending out wrong type of variable on port ${handlerName}.\n'
         |            "This shouldn't be possible.  If you are seeing this message, please notify "
         |            "this tool's current maintainer.")
       """
    return publisherCode
  }

  def genPyPutMsgMethodStrict(outPort: AadlPort, portType: String): ST = {
    val handlerName = outPort.identifier

    var putMsgCode: ST = st""

    if (isEventPort(portType)) {
      putMsgCode =
        st"""def put_${handlerName}(self):
          |    # Called from the compute entry point, which runs without state_lock_ held.
          |    with self.state_lock_:
          |        self.enqueue(self.applicationOut_${handlerName}, ${portType}())
        """
    }
    else {
      putMsgCode =
        st"""def put_${handlerName}(self, msg):
          |    # Called from the compute entry point, which runs without state_lock_ held.  A copy is
          |    # stored, so changing msg afterwards does not change what is sent; it is made before the
          |    # lock is taken, which guards queue operations only.
          |    stored = copy.deepcopy(msg)
          |    with self.state_lock_:
          |        self.enqueue(self.applicationOut_${handlerName}, stored)
        """
    }
    return putMsgCode
  }

  // The base __init__'s default for an incoming data port (indented 8 there), with the arguments on
  // a line of their own when the call would pass pyMaxLineLength.  It calls the base class's own
  // init_<port> (baseClassName.init_<port>(self, ...)) rather than self.init_<port>: an override in
  // the user subclass must not run from super().__init__(), before the subclass's __init__ has set
  // anything up.
  def genPyDataPortDefault(baseClassName: String, inDataPort: AadlPort, portType: String): ST = {
    val call = s"${baseClassName}.init_${inDataPort.identifier}(self, ${portType}())"
    if (8 + call.size <= pyMaxLineLength) {
      return st"$call"
    }
    return st"""${baseClassName}.init_${inDataPort.identifier}(
               |    self, ${portType}()
               |)"""
  }

  def genPyDataPortInitializer(inDataPort: AadlPort): ST = {
    val portName = inDataPort.identifier

    val initializer: ST =
      st"""def init_${portName}(self, val):
          |    self.${portName}_msg_holder = val"""
    return initializer
  }

  // Example:
  // self.subscription = self.create_subscription(
  //            String,
  //            'fanCmd',
  //            self.handle_fanCmd,
  //            10)
  // derivedTopicNames as for genPyTopicSubscriptionStrict
  // sporadic: the receiving node's dispatch protocol.  A sporadic node's event port is bound to
  // event_handle_<port>, which calls the user's no-argument handle_<port>; a periodic node's event
  // port is stored like any other input (genPySubscriptionHandlerPeriodicEvent).
  def genPyTopicSubscription(inPort: AadlPort, portType: String, derivedTopicNames: ISZ[String], sporadic: B): ST = {
    val portName = pyEndpointName(inPort)
    val handlerName = inPort.identifier
    val outPortNames: ISZ[String] = Generator.subscriptionTopicNames(inPort, derivedTopicNames)

    var handler: ST = st""

    if(isEventPort(portType) && sporadic) {
      handler = st"self.event_handle_${handlerName}"
    }
    else {
      handler = st"self.handle_${handlerName}"
    }

    if (outPortNames.size == 1) {
      val topicName = outPortNames.apply(0)
      val portCode: ST =
        pyEndpointCreation(s"${portName}_subscription_", "create_subscription", ISZ[ST](st"${portType}", st"'${topicName}'", st"${handler}", st"1", st"callback_group=self.${callback_group_name}"))
      return portCode
    }

    // If the port is a fan in port
    var inputInstances: ISZ[ST] = IS()
    var counter = 1

    for (outPortName <- outPortNames) {
      inputInstances = inputInstances :+
        pyEndpointCreation(s"${portName}_subscription_${counter}", "create_subscription", ISZ[ST](st"${portType}", st"'${outPortName}'", st"${handler}", st"1", st"callback_group=self.${callback_group_name}"))
      counter = counter + 1
    }

    val fanPortCode: ST =
      st"${(inputInstances, "\n")}"

    return fanPortCode
  }

  def genPyEventPortHandler(inPort: AadlPort, portType: String): ST = {
    val handlerName = inPort.identifier

    val handler: ST =
      st"""def event_handle_${handlerName}(self, msg):
        |    self.handle_${handlerName}()
      """

    return handler
  }

  def genPyMessageToString(): ST = {
    val message: ST =
      st"""def message_to_string(self, msg):
        |    yaml_str = message_to_yaml(msg)
        |    return yaml_str
      """

    return message
  }

  def genPySubscriptionHandlerSporadicWithExamples(inPort: AadlPort, portType: String,
                                                   inDataPorts: ISZ[AadlPort]): ST = {
    val handlerName = inPort.identifier

    var exampleUsage: ST = st""
    // a rosout handler must not log (genPyRosoutHandlerNote), so it gets no logging examples either
    if (inDataPorts.size > 0 && !RosUtil.isRosoutPort(inPort)) {
      exampleUsage = st"# Example receiving messages on data ports"
      for (inDataPort <- inDataPorts) {
        exampleUsage =
          st"""${exampleUsage}
              |${pyLocalName(inDataPort.identifier)} = self.get_${inDataPort.identifier}()
              |self.get_logger().info(
              |    f'Received ${inDataPort.identifier}: '
              |    f'{self.message_to_string(${pyLocalName(inDataPort.identifier)})}')
            """
      }
    }


    var subscriptionHandlerHeader: ST = st""
    if (isEventPort(portType)) {
      subscriptionHandlerHeader = st"""def handle_${handlerName}(self):
                                      |    # Handle ${handlerName} event
                                      |    self.get_logger().info('Received ${handlerName}')
                                    """
    }
    else {
      subscriptionHandlerHeader = st"""def handle_${handlerName}(self, msg):
                                      |    # Handle ${handlerName} msg
                                      |    ${genPyReceivedLog(inPort, "msg")}
                                    """
    }

    if (inDataPorts.size > 0 && !RosUtil.isRosoutPort(inPort)) {
      subscriptionHandlerHeader =
        st"""${subscriptionHandlerHeader}
            |
            |    ${exampleUsage}"""
    }

    return subscriptionHandlerHeader
  }

  def genPySubscriptionHandlerPeriodic(inPort: AadlPort, portType: String): ST = {
    val handlerName = inPort.identifier

    val subscriptionHandlerHeader: ST =
      st"""def handle_${handlerName}(self, msg):
         |    self.${handlerName}_msg_holder = msg
       """
    return subscriptionHandlerHeader
  }

  // A lax periodic node's event or event-data input: the arrival is held until the next dispatch
  // takes it (genPyTimeTriggeredCallerLax).  event_lock_ makes the hand-over atomic, so an arrival
  // during the hand-over is neither lost nor seen twice.
  def genPySubscriptionHandlerPeriodicEvent(inPort: AadlPort): ST = {
    val handlerName = inPort.identifier

    val handler: ST =
      st"""def handle_${handlerName}(self, msg):
         |    with self.event_lock_:
         |        self.${handlerName}_msg_holder = msg
       """
    return handler
  }

  def genPyGetDispatchedEvent(inPort: AadlPort): ST = {
    val portName = inPort.identifier

    val getter: ST =
      st"""def get_${portName}(self):
         |    # What arrived since the last dispatch, or None
         |    return self.${portName}_dispatched_
       """
    return getter
  }

  // The lax periodic timer callback when the node has event or event-data inputs: each is consumed by
  // the dispatch that sees it, so get_<port> returns what arrived since the last dispatch, or None.
  def genPyTimeTriggeredCallerLax(eventInputs: ISZ[AadlPort]): ST = {
    val takes: ISZ[ST] =
      for (p <- eventInputs) yield
        st"""self.${p.identifier}_dispatched_ = self.${p.identifier}_msg_holder
            |self.${p.identifier}_msg_holder = None"""

    val caller: ST =
      st"""def timeTriggeredCaller(self):
         |    # The callback group is reentrant, so a tick can come while the previous dispatch still
         |    # runs. It is skipped: the dispatched events must stay as they are until that dispatch
         |    # returns, and what arrives meanwhile is held for the next tick, so nothing is lost or seen
         |    # twice.
         |    if not self.dispatch_lock_.acquire(blocking=False):
         |        return
         |    try:
         |        # An event or event-data input is consumed by the dispatch that sees it: get_<port>
         |        # returns what arrived since the last dispatch, or None.
         |        with self.event_lock_:
         |            ${(takes, "\n")}
         |        self.timeTriggered()
         |    finally:
         |        self.dispatch_lock_.release()
       """
    return caller
  }

  def genPyGetSubscriptionMessage(inPort: AadlPort, nodeName: String): ST = {
    val portName = inPort.identifier

    val subscriptionMessage: ST =
      st"""def get_${portName}(self):
         |    return self.${portName}_msg_holder
       """
    return subscriptionMessage
  }

  def genPySubscriptionMessageVar(inPort: AadlPort): ST = {
    val portName = inPort.identifier

    val subscriptionMessageVar: ST =
      st"self.${portName}_msg_holder = None"
    return subscriptionMessageVar
  }

  def genPySubscriptionHandlerVirtual(inPort: AadlPort, portType: String): ST = {
    val handlerName = inPort.identifier

    var handlerCode: ST = st""
    if (isEventPort(portType)) {
      handlerCode =
        st"""def handle_${handlerName}(self):
            |    raise NotImplementedError('Subclasses must implement this method')
          """
    } else {
      handlerCode =
        st"""def handle_${handlerName}(self, msg):
            |    raise NotImplementedError('Subclasses must implement this method')
          """
    }

    return handlerCode
  }

  def genPyInfrastructureOutQueue(inPort: AadlPort): ST = {
    val portName = inPort.identifier

    val outMsgQueue: ST =
      st"self.infrastructureOut_${portName} = deque()"
    return outMsgQueue
  }

  def genPyApplicationOutQueue(inPort: AadlPort): ST = {
    val portName = inPort.identifier

    val outMsgQueue: ST =
      st"self.applicationOut_${portName} = deque()"
    return outMsgQueue
  }

  // derivedTopicNames are the defaults passed to genPyTopicPublisher; publishing goes to exactly the
  // publishers it created, one per resolved topic (Generator.publisherTopicNames), which can be
  // fewer than the port's connections when several are bound to one topic.
  def genPyTopicPublishMethod(outPort: AadlPort, portType: String, derivedTopicNames: ISZ[String]): ST = {
    val portName = pyEndpointName(outPort)
    val handlerName = outPort.identifier
    val inputPortCount: Z = Generator.publisherTopicNames(outPort, derivedTopicNames).size

    var publishers: ISZ[ST] = IS()
    if (inputPortCount == 1) {
      publishers = publishers :+
        st"self.${portName}_publisher_.publish(msg)"
    }
    else {
      for (i <- 1 to inputPortCount) {
        publishers = publishers :+
          st"self.${portName}_publisher_${i}.publish(msg)"
      }
    }

    var publisherCode: ST = st""

    if (isEventPort(portType)) {
      publisherCode =
        st"""def put_${handlerName}(self):
          |    msg = ${portType}()
          |    ${(publishers, "\n")}
        """
    }
    else {
      publisherCode =
        st"""def put_${handlerName}(self, msg):
          |    ${(publishers, "\n")}
        """
    }
    return publisherCode
  }

  def genPyCallbackGroupVar(): ST = {
    val callbackGroup: ST =
      st"self.${callback_group_name} = ${callback_group_type}()"
    return callbackGroup
  }

  def genPyTimeTriggeredBaseMethod(): ST = {
    val timeTriggered: ST =
      st"""def timeTriggered(self):
          |    raise NotImplementedError('Subclasses must implement this method')
        """
    return timeTriggered
  }

  def genPyTimeTriggeredStrict(component: AadlThread, reporter: Reporter): ST = {
    return genPyTimer(component, "request_time_triggered_", reporter)
  }

  // A lax periodic node with event or event-data inputs hands them over first (genPyTimeTriggeredCallerLax)
  def genPyTimeTriggeredTimer(component: AadlThread, reporter: Reporter): ST = {
    val callback: String = if (pyLaxEventInputs(component).nonEmpty) "timeTriggeredCaller" else "timeTriggered"
    return genPyTimer(component, callback, reporter)
  }

  def genPyInDataPortTupleVector(portNames: ISZ[String]): ST = {
    var tuples: ISZ[String] = IS()

    for (name <- portNames) {
      tuples = tuples :+ s"[self.infrastructureIn_${name},\n self.applicationIn_${name}]"
    }

    val vector: ST =
      st"""self.inDataPortTupleVector = [
        |    ${(tuples, ",\n")}
        |]
      """
    return vector
  }

  def genPyInEventPortTupleVector(portNames: ISZ[String]): ST = {
    var tuples: ISZ[String] = IS()

    for (name <- portNames) {
      tuples = tuples :+ s"[self.infrastructureIn_${name},\n self.applicationIn_${name}]"
    }

     val vector: ST =
       st"""self.inEventPortTupleVector = [
         |    ${(tuples, ",\n")}
         |]
       """
     return vector
  }

  def genPyOutPortTupleVector(portNames: ISZ[String]): ST = {
    var tuples: ISZ[String] = IS()

    for (name <- portNames) {
      tuples = tuples :+ s"[self.applicationOut_${name},\n self.infrastructureOut_${name},\n self.sendOut_${name}]"
    }

    val vector: ST =
      st"""self.outPortTupleVector = [
        |    ${(tuples, ",\n")}
        |]
      """
    return vector
  }

  // The strict node's synchronization state, set up first in __init__
  def genPyStrictStateFields(): ST = {
    val fields: ST =
      st"""# Every queue below is guarded by state_lock_.  It is held for queue operations only,
        |# never while user code runs (the handlers and timeTriggered call put_<port>/get_<port>,
        |# which take it themselves) nor while a value is deep-copied, so no thread waits long
        |# for it.
        |self.state_lock_ = threading.Lock()
        |# Dispatches run one at a time on a single worker thread per node (start_dispatching).
        |# Subscription and timer callbacks only record what arrived and wake it, so no callback
        |# waits for user code and no thread is started per arrival.
        |self.dispatch_ready_ = threading.Condition(self.state_lock_)
        |self.pending_dispatches_ = deque()
        |self.dispatch_worker_ = None
        |self.dispatch_stopping_ = False
        |# sendOutputs publishes outside every lock; publish_lock_ guards only the closed flag and
        |# the count of publishes in progress. stop_dispatching closes publishing and waits,
        |# bounded, for that count to reach zero, so no publish starts once the runner may destroy
        |# the node. Never taken together with state_lock_.
        |self.publish_lock_ = threading.Lock()
        |self.publishes_done_ = threading.Condition(self.publish_lock_)
        |self.publishing_closed_ = False
        |self.publishes_in_progress_ = 0
      """
    return fields
  }

  def genPyDispatchMachinery(nodeName: String): ST = {
    val machinery: ST =
      st"""# =================================================
        |#  D i s p a t c h
        |# =================================================
        |def start_dispatching(self):
        |    # Starts the dispatch worker; the runner calls this before spinning. A node is dispatched
        |    # by one worker for its lifetime, so this does nothing once dispatching has started or
        |    # stopped.
        |    with self.state_lock_:
        |        if self.dispatch_worker_ is not None or self.dispatch_stopping_:
        |            return
        |        self.dispatch_worker_ = threading.Thread(
        |            target=self.dispatch_loop_,
        |            name='${nodeName}_dispatch',
        |            daemon=True)
        |        self.dispatch_worker_.start()
        |
        |def stop_dispatching(self):
        |    # Lets the dispatch in progress finish and drops those still pending, then closes
        |    # publishing. Shutdown is bounded: the dispatch and any publish in progress get 5 seconds
        |    # together. An entry point still running then is left on the daemon worker, and what it
        |    # puts later is never published. A publish still in progress may then meet a destroyed
        |    # node: one inside a publisher holds its handle, and rclpy defers destroying a handle in
        |    # use; one that has not reached its publisher yet gets InvalidHandle, which sendOutputs
        |    # drops (nothing is sent). The bound covers Python code only: rclpy keeps the GIL while the
        |    # middleware publishes, so a publish blocked there stops every thread of the process, this
        |    # one included, for as long as the middleware lets it block.
        |    deadline = time.monotonic() + 5.0
        |    with self.state_lock_:
        |        worker = self.dispatch_worker_
        |        self.dispatch_stopping_ = True
        |        self.pending_dispatches_.clear()
        |        self.dispatch_ready_.notify_all()
        |    if worker is not None and worker is not threading.current_thread():
        |        worker.join(timeout=max(0.0, deadline - time.monotonic()))
        |        if worker.is_alive():
        |            self.get_logger().warning(
        |                'An entry point was still running when dispatching stopped')
        |    with self.publish_lock_:
        |        self.publishing_closed_ = True
        |        if not self.publishes_done_.wait_for(lambda: self.publishes_in_progress_ == 0,
        |                                             timeout=max(0.0, deadline - time.monotonic())):
        |            self.get_logger().warning(
        |                'A publish was still in progress when dispatching stopped')
        |
        |def request_dispatch_(self, entry):
        |    # Called with state_lock_ held. An entry already pending is not queued again: that dispatch
        |    # has not started, so it will see the newest input anyway (the queues hold one value).
        |    if not self.dispatch_stopping_ and entry not in self.pending_dispatches_:
        |        self.pending_dispatches_.append(entry)
        |        self.dispatch_ready_.notify()
        |
        |def dispatch_loop_(self):
        |    while True:
        |        with self.state_lock_:
        |            while len(self.pending_dispatches_) == 0 and not self.dispatch_stopping_:
        |                self.dispatch_ready_.wait()
        |            if self.dispatch_stopping_:
        |                return
        |            entry = self.pending_dispatches_.popleft()
        |        try:
        |            entry()
        |        except Exception:
        |            # A failing entry point is reported and the node goes on to the next dispatch. What
        |            # it put before failing is not sent.
        |            self.discard_outputs_()
        |            self.get_logger().error(
        |                f'An entry point raised an exception:\n{traceback.format_exc()}')
        |
        |def discard_outputs_(self):
        |    with self.state_lock_:
        |        for port in self.outPortTupleVector:
        |            port[0].clear()
      """
    return machinery
  }

  def genPyTimeTriggeredCaller(): ST = {
    val timeTriggered: ST =
      st"""def request_time_triggered_(self):
        |    # The timer callback. A tick while the previous one is still pending is merged into it: the
        |    # dispatch has not started, so it will see the newest inputs anyway.
        |    with self.state_lock_:
        |        self.request_dispatch_(self.timeTriggeredCaller)
        |
        |def timeTriggeredCaller(self):
        |    with self.state_lock_:
        |        taken = self.receiveInputs()
        |    self.freezeInputs(taken)
        |    # Deliberately outside state_lock_: timeTriggered is user code and calls
        |    # put_<port>/get_<port>, which take that lock themselves.
        |    try:
        |        self.timeTriggered()
        |    finally:
        |        # An event or event-data input is consumed by the dispatch that saw it: the next
        |        # dispatch's get_<port> returns None unless something new arrived.
        |        with self.state_lock_:
        |            for port in self.inEventPortTupleVector:
        |                port[1].clear()
        |    self.sendOutputs()
      """
    return timeTriggered
  }

  def genPyReceiveInputsSporadic(): ST = {
    val method: ST =
      st"""def receiveInputs(self, infrastructureQueue, applicationQueue):
        |    # Called with state_lock_ held. The dispatching input moves to the application side.
        |    # Returns what freezeInputs copies there once the lock is released: each data input's
        |    # newest value, which stays for later dispatches.
        |    if len(infrastructureQueue) != 0:
        |        self.enqueue(applicationQueue, infrastructureQueue.popleft())
        |    return [(port[1], port[0][0]) for port in self.inDataPortTupleVector if len(port[0]) != 0]
        |
        |${genPyFreezeInputs()}
      """
    return method
  }

  def genPyReceiveInputsPeriodic(): ST = {
    val method: ST =
      st"""def receiveInputs(self):
        |    # Called with state_lock_ held.  Returns what freezeInputs copies to the application side
        |    # once the lock is released: each data input's newest value, which stays for later
        |    # dispatches, and each event input's arrival, which is consumed.  Copies, so the frozen
        |    # inputs do not share the objects the middleware delivered.
        |    taken = [(port[1], port[0][0]) for port in self.inDataPortTupleVector if len(port[0]) != 0]
        |    for port in self.inEventPortTupleVector:
        |        if len(port[0]) != 0:
        |            taken.append((port[1], port[0].popleft()))
        |    return taken
        |
        |${genPyFreezeInputs()}
      """
    return method
  }

  // Shared by both receiveInputs variants
  def genPyFreezeInputs(): ST = {
    val method: ST =
      st"""def freezeInputs(self, taken):
        |    # Called on the dispatch worker without state_lock_ held: deep copies take unbounded time,
        |    # so they are made outside the lock, which then guards queue operations only, and nothing
        |    # that takes it (an acceptor, the timer, stop_dispatching) waits for a copy. A stored value
        |    # is only ever replaced, never changed in place, so copying what receiveInputs took is
        |    # safe.
        |    frozen = [(queue, copy.deepcopy(value)) for (queue, value) in taken]
        |    with self.state_lock_:
        |        for (queue, value) in frozen:
        |            self.enqueue(queue, value)"""
    return method
  }

  def genPyEnqueue(): ST = {
    val method: ST =
      st"""def enqueue(self, queue, val):
          |    # Called with state_lock_ held.  Queues hold one value, the newest (RosLinter rejects a
          |    # larger Queue_Size).
          |    queue.clear()
          |    queue.append(val)
        """
    return method
  }

  def genPySendOutputs(): ST = {
    val method: ST =
      st"""def sendOutputs(self):
          |    # The queue work happens under state_lock_; the publishing does not. accept_<port> runs
          |    # from a subscription callback, so the middleware already holds locks of its own when it
          |    # takes state_lock_; publishing while holding state_lock_ would establish the reverse
          |    # order. Collect first, release, then publish. Publishing can block, so no lock is held
          |    # across a publish either: each one is only counted (stop_dispatching).
          |    pending = []
          |    with self.state_lock_:
          |        for port in self.outPortTupleVector:
          |            if len(port[0]) != 0:
          |                self.enqueue(port[1], port[0].popleft())
          |        for port in self.outPortTupleVector:
          |            if len(port[1]) != 0:
          |                pending.append((port[2], port[1].popleft()))
          |    for (send, msg) in pending:
          |        with self.publish_lock_:
          |            if self.publishing_closed_:
          |                return
          |            self.publishes_in_progress_ += 1
          |        try:
          |            send(msg)
          |        except InvalidHandle:
          |            # A publisher was destroyed under this publish: stop_dispatching stopped waiting
          |            # for it and the runner destroyed the node. What it would have sent is dropped, as
          |            # is everything put after dispatching stopped. Before that, the error is a real
          |            # one.
          |            with self.publish_lock_:
          |                closed = self.publishing_closed_
          |            if not closed:
          |                raise
          |            return
          |        finally:
          |            with self.publish_lock_:
          |                self.publishes_in_progress_ -= 1
          |                if self.publishes_in_progress_ == 0:
          |                    self.publishes_done_.notify_all()
        """
    return method
  }

  // packageName is the node package (genPyPackageName); interfacesPackageName the package the
  // generated message types are imported from (Generator.genInterfacesPackageName)
  def genPyBaseNodePyFile(packageName: String, interfacesPackageName: String, component: AadlThread,
                          connectionMap: Map[ISZ[String], ISZ[ISZ[String]]],
                          datatypeMap: Map[AadlType, Ros2Datatype], strictAADLMode: B,
                          invertTopicBinding: B, reporter: Reporter): (ISZ[String], ST, B, ISZ[Marker]) = {
    val nodeName = s"${genNodeName(component)}_base"
    val fileName = genPyNodeSourceName(nodeName)

    var subscribers: ISZ[ST] = IS()
    var publishers: ISZ[ST] = IS()
    var subscriberMethods: ISZ[ST] = IS()
    var publisherMethods: ISZ[ST] = IS()
    var subscriptionMessageGetters: ISZ[ST] = IS()
    var eventPortHandlers: ISZ[ST] = IS()
    var dataPortInitializers: ISZ[ST] = IS()

    var outPortNames: ISZ[String] = IS()
    var inPortNames: ISZ[String] = IS()
    // a strict periodic node's event and event-data inputs (receiveInputs, timeTriggeredCaller)
    var inEventPortNames: ISZ[String] = IS()
    // a lax periodic node's event and event-data inputs (genPyTimeTriggeredCallerLax)
    val laxEventInputs: ISZ[AadlPort] = if (strictAADLMode) IS() else pyLaxEventInputs(component)
    var strictPutMsgMethods: ISZ[ST] = IS()
    var strictSubscriptionMessageAcceptorMethods: ISZ[ST] = IS()
    var subscriptionHandlerMethods: ISZ[ST] = IS()

    var inMsgVars: ISZ[ST] = IS()
    var outMsgVars: ISZ[ST] = IS()
    // The default value of each incoming data port, set at the end of the base __init__ (see below)
    var dataPortDefaults: ISZ[ST] = IS()

    // Infrastructure-realized ports (an out rosout) get no data-plane code, as in C++
    val ports: ISZ[AadlPort] = Generator.generatedPorts(component)

    var hasInPorts = F
    for (p <- ports) {
      val portDatatype: String = genPortDatatype(p, interfacesPackageName, datatypeMap, reporter)
      if (strictAADLMode) {
        if (p.direction == Direction.In) {
          if (p.isInstanceOf[AadlDataPort]) {
            dataPortInitializers = dataPortInitializers :+ genPyDataPortInitializerStrict(p, nodeName, portDatatype)
            dataPortDefaults = dataPortDefaults :+ genPyDataPortDefault(nodeName, p, portDatatype)
          }

          if (invertTopicBinding) {
            if (connectionMap.get(p.path).nonEmpty) {
              val outputPorts = connectionMap.get(p.path).get
              val outputPortNames = getPortNames(outputPorts)
              subscribers = subscribers :+ genPyTopicSubscriptionStrict(p, portDatatype, outputPortNames)
            }
            else {
              subscribers = subscribers :+ genPyTopicSubscriptionStrict(p, portDatatype, getPortNames(IS(p.path.toISZ)))
            }
          }
          else {
            subscribers = subscribers :+ genPyTopicSubscriptionStrict(p, portDatatype, getPortNames(IS(p.path.toISZ)))
          }

          // a sporadic node's event and event-data inputs each dispatch; every other input is read
          val dispatchesOnArrival: B = isSporadic(component) && !p.isInstanceOf[AadlDataPort]
          if (dispatchesOnArrival) {
            strictSubscriptionMessageAcceptorMethods = strictSubscriptionMessageAcceptorMethods :+ genPyDispatchStrict(p, portDatatype)
          }

          strictSubscriptionMessageAcceptorMethods = strictSubscriptionMessageAcceptorMethods :+ genPyMessageAcceptor(p, dispatchesOnArrival)

          inMsgVars = inMsgVars :+ genPyInfrastructureInQueue(p)
          inMsgVars = inMsgVars :+ genPyApplicationInQueue(p)

          if (!dispatchesOnArrival) {
            val isEventInput: B = !p.isInstanceOf[AadlDataPort]
            if (isEventInput) {
              inEventPortNames = inEventPortNames :+ p.identifier
            } else {
              inPortNames = inPortNames :+ p.identifier
            }
            subscriptionMessageGetters = subscriptionMessageGetters :+ genPyGetApplicationInValue(p, isEventInput)
          }
          else {
            subscriptionHandlerMethods = subscriptionHandlerMethods :+
              genPySubscriptionHandlerVirtualStrict(p, portDatatype)
            subscriptionHandlerMethods = subscriptionHandlerMethods :+
              genPySubscriptionHandlerBaseSporadic(p, portDatatype)
          }
          hasInPorts = T
        }
        else {
          outMsgVars = outMsgVars :+ genPyInfrastructureOutQueue(p)
          outMsgVars = outMsgVars :+ genPyApplicationOutQueue(p)
          outPortNames = outPortNames :+ p.identifier
          if (invertTopicBinding) {
            publishers = publishers :+ genPyTopicPublisher(p, portDatatype, getPortNames(IS(p.path.toISZ)))
            publisherMethods = publisherMethods :+
              genPyTopicPublishMethodStrict(p, portDatatype, getPortNames(IS(p.path.toISZ)))
          }
          else {
            if (connectionMap.get(p.path).nonEmpty) {
              val inputPorts = connectionMap.get(p.path).get
              val inputPortNames = getPortNames(inputPorts)
              publishers = publishers :+ genPyTopicPublisher(p, portDatatype, inputPortNames)
              publisherMethods = publisherMethods :+
                genPyTopicPublishMethodStrict(p, portDatatype, inputPortNames)
            }
            else {
              // Out ports with no connections should still publish to a topic
              publishers = publishers :+ genPyTopicPublisher(p, portDatatype, getPortNames(IS(p.path.toISZ)))
              publisherMethods = publisherMethods :+
                genPyTopicPublishMethodStrict(p, portDatatype, getPortNames(IS(p.path.toISZ)))
            }
          }
          strictPutMsgMethods = strictPutMsgMethods :+ genPyPutMsgMethodStrict(p, portDatatype)
        }
      }
      else {
        if (p.direction == Direction.In) {
          if (p.isInstanceOf[AadlDataPort]) {
            dataPortInitializers = dataPortInitializers :+ genPyDataPortInitializer(p)
            dataPortDefaults = dataPortDefaults :+ genPyDataPortDefault(nodeName, p, portDatatype)
          }

          if (invertTopicBinding) {
            if (connectionMap.get(p.path).nonEmpty) {
              val outputPorts = connectionMap.get(p.path).get
              val outputPortNames = getPortNames(outputPorts)
              subscribers = subscribers :+ genPyTopicSubscription(p, portDatatype, outputPortNames, isSporadic(component))
            }
            else {
              // In ports with no connections should still subscribe to a topic
              subscribers = subscribers :+
                genPyTopicSubscription(p, portDatatype, getPortNames(IS(p.path.toISZ)), isSporadic(component))
            }
          }
          else {
            subscribers = subscribers :+
              genPyTopicSubscription(p, portDatatype, getPortNames(IS(p.path.toISZ)), isSporadic(component))
          }
          // Specifically for a sporadic node's event ports, not eventdata ports (no data to be handled);
          // a periodic node stores an event like any other input
          if (isEventPort(portDatatype) && isSporadic(component)) {
            eventPortHandlers = eventPortHandlers :+ genPyEventPortHandler(p, portDatatype)
          }
          if (!isSporadic(component) && !p.isInstanceOf[AadlDataPort]) {
            subscriberMethods = subscriberMethods :+ genPySubscriptionHandlerPeriodicEvent(p)
            subscriptionMessageGetters = subscriptionMessageGetters :+ genPyGetDispatchedEvent(p)
            inMsgVars = inMsgVars :+ genPySubscriptionMessageVar(p) :+ st"self.${p.identifier}_dispatched_ = None"
          } else if (!isSporadic(component) || p.isInstanceOf[AadlDataPort]) {
            subscriberMethods = subscriberMethods :+
              genPySubscriptionHandlerPeriodic(p, portDatatype)
            subscriptionMessageGetters = subscriptionMessageGetters :+ genPyGetSubscriptionMessage(p, nodeName)
            inMsgVars = inMsgVars :+ genPySubscriptionMessageVar(p)
          } else {
            subscriptionHandlerMethods = subscriptionHandlerMethods :+
              genPySubscriptionHandlerVirtual(p, portDatatype)
          }
          hasInPorts = T
        }
        else {
          if (invertTopicBinding) {
            publishers = publishers :+ genPyTopicPublisher(p, portDatatype, getPortNames(IS(p.path.toISZ)))
            publisherMethods = publisherMethods :+
              genPyTopicPublishMethod(p, portDatatype, getPortNames(IS(p.path.toISZ)))
          }
          else {
            if (connectionMap.get(p.path).nonEmpty) {
              val inputPorts = connectionMap.get(p.path).get
              val inputPortNames = getPortNames(inputPorts)
              publishers = publishers :+ genPyTopicPublisher(p, portDatatype, inputPortNames)
              publisherMethods = publisherMethods :+
                genPyTopicPublishMethod(p, portDatatype, inputPortNames)
            }
            else {
              // Out ports with no connections should still publish to a topic
              publishers = publishers :+ genPyTopicPublisher(p, portDatatype, getPortNames(IS(p.path.toISZ)))
              publisherMethods = publisherMethods :+
                genPyTopicPublishMethod(p, portDatatype, getPortNames(IS(p.path.toISZ)))
            }
          }
        }
      }
    }

    // what the base may import; pyImportBlock keeps those its code uses
    val imports: ISZ[PyImport] = ISZ(
      pyImport("rclpy"), pyFromImport("rclpy.node", "Node"), pyFromImport("collections", "deque"),
      pyFromImport("rclpy.clock", "Clock"), pyFromImport("rclpy.clock", "ClockType"),
      pyFromImport("typing", "Union"), pyImport("copy"), pyImport("threading"), pyImport("time"),
      pyImport("traceback"), pyFromImport("rclpy.exceptions", "InvalidHandle"),
      pyFromImport("rclpy.callback_groups", callback_group_type)) ++
      genPortTypeImports(ports, interfacesPackageName, datatypeMap, reporter)

    // The base never imports its user module: the handlers it dispatches to are methods the user
    // subclass overrides, reached through self, and importing the subclass's module from the base
    // would make the two modules import each other.

    var fileBody =
      st"""class ${nodeName}(Node):
        |    def __init__(self):
        |        ${genPySuperInit(component)}
        |
        |        ${genPyCallbackGroupVar()}
      """

    if (strictAADLMode) {
      fileBody =
        st"""${fileBody}
            |        ${genPyStrictStateFields()}"""
    } else if (laxEventInputs.nonEmpty) {
      fileBody =
        st"""${fileBody}
            |        # Guards the hand-over of event inputs to a dispatch (timeTriggeredCaller)
            |        self.event_lock_ = threading.Lock()
            |        # Held for the whole of a dispatch, so that dispatches do not overlap (timeTriggeredCaller)
            |        self.dispatch_lock_ = threading.Lock()
          """
    }

    fileBody =
      st"""${fileBody}
         |        # Setting up connections
         |        ${(subscribers ++ publishers, "\n")}"""

    if(!isSporadic(component)) {
      if (strictAADLMode) {
        fileBody =
          st"""${fileBody}
             |        # timeTriggeredCaller callback timer
             |        ${genPyTimeTriggeredStrict(component, reporter)}
           """
      }
      else {
        fileBody =
          st"""${fileBody}
             |        # timeTriggered callback timer
             |        ${genPyTimeTriggeredTimer(component, reporter)}
           """
      }
    }
      if (inMsgVars.size > 0) {
        fileBody =
          st"""${fileBody}
              |        ${(inMsgVars, "\n")}
            """
      }

      if (outMsgVars.size > 0) {
        fileBody =
          st"""${fileBody}
              |        ${(outMsgVars, "\n")}
            """
      }

    if(strictAADLMode) {
      fileBody =
        st"""${fileBody}
            |        # Used by receiveInputs
            |        ${genPyInDataPortTupleVector(inPortNames)}"""

      if (!isSporadic(component)) {
        fileBody =
          st"""${fileBody}
              |        # Used by receiveInputs
              |        ${genPyInEventPortTupleVector(inEventPortNames)}"""
      }

      fileBody =
        st"""${fileBody}
           |        # Used by sendOutputs
           |        ${genPyOutPortTupleVector(outPortNames)}"""
    }

    // Every incoming data port gets a default (value-initialized) message here, last in __init__ (after
    // the holders and queues above exist), so a get_<port> in a compute entry point never returns
    // None or reads an empty queue, including for a data port added to the model after the user code
    // file was first written (that file is never overwritten, so it lacks an init_<port> call for such
    // a port).  In strict mode the default is a fallback in the incoming queue: unless a user
    // init_<port> call or an arriving message replaces it first, the first dispatch moves it to the
    // application queue.  A get_<port> in initialize() still finds that queue empty, but reading
    // inputs in the initialize entry point is outside HAMR's semantics.  The user's initialize(),
    // which runs after this __init__, may still override a default through init_<port>.
    if (dataPortDefaults.size > 0) {
      fileBody =
        st"""${fileBody}
            |        # Default values for incoming data ports; initialize() may override them
            |        ${(dataPortDefaults, "\n")}
          """
    }

    if (dataPortInitializers.size > 0) {
      fileBody =
        st"""${fileBody}
            |    ${(dataPortInitializers, "\n\n")}
          """
    }

    fileBody =
      st"""${fileBody}
          |    ${genPyTimeTriggeredBaseMethod()}"""

    // eventPortHandlers too: a lax sporadic node binds each event port's subscription to
    // event_handle_<port>, so those handlers must be emitted even when the node has nothing else for
    // this section -- no data inputs and no outputs, e.g. one that only receives events or event data
    if (subscriberMethods.size > 0 || publisherMethods.size > 0 || (strictAADLMode && subscribers.size > 0) ||
        eventPortHandlers.size > 0) {
      fileBody =
        st"""${fileBody}
            |    # =================================================
            |    #  C o m m u n i c a t i o n
            |    # =================================================
          """

      if (strictSubscriptionMessageAcceptorMethods.size > 0) {
        fileBody =
          st"""${fileBody}
              |    ${(strictSubscriptionMessageAcceptorMethods, "\n")}"""
      }

      if (subscriberMethods.size > 0) {
        fileBody =
          st"""${fileBody}
              |    ${(subscriberMethods, "\n")}"""
      }

      if (subscriptionMessageGetters.size > 0) {
        fileBody =
          st"""${fileBody}
              |    ${(subscriptionMessageGetters, "\n")}"""
      }

      if (eventPortHandlers.size > 0) {
        fileBody =
          st"""${fileBody}
              |    ${(eventPortHandlers, "\n")}"""
      }

      if (publisherMethods.size > 0) {
        fileBody =
          st"""${fileBody}
              |    ${(publisherMethods, "\n")}
              |    ${(strictPutMsgMethods, "\n")}"""
      }
    }

    if (subscriptionHandlerMethods.size > 0) {
      fileBody =
        st"""${fileBody}
           |    # =================================================
           |    #  C o m p u t e    E n t r y    P o i n t
           |    # =================================================
           |    ${(subscriptionHandlerMethods, "\n")}
         """
    }

    if (strictAADLMode) {
      fileBody =
        st"""${fileBody}
            |    ${genPyDispatchMachinery(genNodeName(component))}"""

      if (!isSporadic(component)) {
        fileBody =
          st"""${fileBody}
             |    ${genPyTimeTriggeredCaller()}"""
      }

      val receiveInputs: ST = if (isSporadic(component)) genPyReceiveInputsSporadic()
                              else genPyReceiveInputsPeriodic()

      fileBody =
        st"""${fileBody}
            |    ${receiveInputs}
            |    ${genPyEnqueue()}
            |    ${genPySendOutputs()}"""
    } else if (laxEventInputs.nonEmpty) {
      fileBody =
        st"""${fileBody}
            |    ${genPyTimeTriggeredCallerLax(laxEventInputs)}"""
    }

    val file: ST =
      st"""#!/usr/bin/env python3
          |${pyImportBlock(imports, fileBody.render)}
          |
          |${CommentTemplate.doNotEditComment_hash}
          |
          |
          |${fileBody}"""

    val filePath: ISZ[String] = IS("src", packageName, packageName, "base_code", fileName)

    return (filePath, pyFinish(file), T, IS())
  }

  def genPySubscriptionHandlerSporadicStrict(inPort: AadlPort, portType: String): ST = {
    val handlerName = inPort.identifier

    var subscriptionHandlerHeader: ST = st""
    if (isEventPort(portType)) {
      subscriptionHandlerHeader =
        st"""def handle_${handlerName}(self):
            |    # Handle ${handlerName} event
            |    self.get_logger().info('Received ${handlerName}')
          """
    }
    else {
      subscriptionHandlerHeader =
        st"""def handle_${handlerName}(self, msg):
            |    # Handle ${handlerName} msg
            |    ${genPyReceivedLog(inPort, "msg")}
          """
    }
    return subscriptionHandlerHeader
  }

  def genPySubscriptionHandlerSporadic(inPort: AadlPort, portType: String): ST = {
    val handlerName = inPort.identifier

    var subscriptionHandlerHeader: ST = st""
    if (isEventPort(portType)) {
      subscriptionHandlerHeader =
        st"""def handle_${handlerName}(self):
            |    # Handle ${handlerName} event
            |    self.get_logger().info('Received ${handlerName}')
          """
    }
    else {
      subscriptionHandlerHeader =
        st"""def handle_${handlerName}(self, msg):
            |    # Handle ${handlerName} msg
            |    ${genPyReceivedLog(inPort, "msg")}
          """
    }
    return subscriptionHandlerHeader
  }

  def genPySubscriptionHandlerSporadicStrictWithExamples(inPort: AadlPort, portType: String,
                                                         inDataPorts: ISZ[AadlPort]): ST = {
    val handlerName = inPort.identifier

    var exampleUsage: ST = st""
    // a rosout handler must not log (genPyRosoutHandlerNote), so it gets no logging examples either
    if (inDataPorts.size > 0 && !RosUtil.isRosoutPort(inPort)) {
      exampleUsage = st"# Example receiving messages on data ports"
      for (inDataPort <- inDataPorts) {
        exampleUsage =
          st"""${exampleUsage}
              |${pyLocalName(inDataPort.identifier)} = self.get_${inDataPort.identifier}()
              |self.get_logger().info(
              |    f'Received ${inDataPort.identifier}: '
              |    f'{self.message_to_string(${pyLocalName(inDataPort.identifier)})}')
            """
      }
    }

    var subscriptionHandlerHeader: ST = st""
    if (isEventPort(portType)) {
      subscriptionHandlerHeader = st"""def handle_${handlerName}(self):
                                      |    # Handle ${handlerName} event
                                      |    self.get_logger().info('Received ${handlerName}')
                                    """
    }
    else {
      subscriptionHandlerHeader = st"""def handle_${handlerName}(self, msg):
                                      |    # Handle ${handlerName} msg
                                      |    ${genPyReceivedLog(inPort, "msg")}
                                    """
    }

    if (inDataPorts.size > 0 && !RosUtil.isRosoutPort(inPort)) {
      subscriptionHandlerHeader =
        st"""${subscriptionHandlerHeader}
            |
            |    ${exampleUsage}"""
    }

    return subscriptionHandlerHeader
  }

  def genPyExamplePublisher(outPort: AadlPort, interfacesPackageName: String,
                            datatypeMap: Map[AadlType, Ros2Datatype],
                            reporter: Reporter): ST = {
    val handlerName = outPort.identifier
    val dataPortType: String = genPortDatatype(outPort, interfacesPackageName, datatypeMap, reporter)

    var publisherCode: ST = st""

    if (isEventPort(dataPortType)) {
      publisherCode =
        st"self.put_${handlerName}()"
    } else {
      publisherCode =
        st"""${pyLocalName(handlerName)} = ${dataPortType}()
            |self.put_${handlerName}(${pyLocalName(handlerName)})
          """
    }

    return publisherCode
  }

  // inEventPorts: the periodic node's event and event-data inputs, each with whether it is an event
  // port (no payload)
  def genPyTimeTriggeredMethod(inDataPorts: ISZ[AadlPort], inEventPorts: ISZ[(AadlPort, B)],
                               examplePublishers: ISZ[ST], strictAADLMode: B): ST = {
    var exampleUsage: ST = st""
    if (inDataPorts.size > 0) {
      exampleUsage = st"# Example receiving messages on data ports"
      for (inDataPort <- inDataPorts) {

        if (strictAADLMode) {
          exampleUsage =
            st"""${exampleUsage}
                |${pyLocalName(inDataPort.identifier)} = self.get_${inDataPort.identifier}()
                |self.get_logger().info(
                |    f'Received ${inDataPort.identifier}: '
                |    f'{self.message_to_string(${pyLocalName(inDataPort.identifier)})}')
              """
        }
        else {
          exampleUsage =
            st"""${exampleUsage}
                |${pyLocalName(inDataPort.identifier)} = self.get_${inDataPort.identifier}()
                |self.get_logger().info(
                |    f'Received ${inDataPort.identifier}: '
                |    f'{self.message_to_string(${pyLocalName(inDataPort.identifier)})}')
              """
        }
      }
    }

    var timeTriggered: ST =
      st"""def timeTriggered(self):
          |    # Handle communication
        """

    if (inDataPorts.size > 0) {
      timeTriggered =
        st"""${timeTriggered}
            |    ${exampleUsage}
          """
    }

    if (inEventPorts.nonEmpty) {
      val eventExamples: ISZ[ST] =
        for (pe <- inEventPorts) yield
          if (pe._2)
            st"""if self.get_${pe._1.identifier}() is not None:
                |    self.get_logger().info('Received ${pe._1.identifier}')"""
          else
            st"""${pyLocalName(pe._1.identifier)} = self.get_${pe._1.identifier}()
                |if ${pyLocalName(pe._1.identifier)} is not None:
                |    ${genPyReceivedLog(pe._1, pyLocalName(pe._1.identifier))}"""
      timeTriggered =
        st"""${timeTriggered}
            |    # Example receiving events: get_<port> returns what arrived since the last dispatch, or
            |    # None
            |    ${(eventExamples, "\n")}
          """
    }

    if (examplePublishers.nonEmpty) {
      timeTriggered =
        st"""${timeTriggered}
            |    # Example publishing messages
            |    ${(examplePublishers, "\n")}"""
    }

    // a comment alone is not a Python function body
    if (inDataPorts.isEmpty && inEventPorts.isEmpty && examplePublishers.isEmpty) {
      timeTriggered =
        st"""${timeTriggered}
            |    pass"""
    }

    return timeTriggered
  }

  def genPyUserDataPortInitializers(inDataPorts: ISZ[AadlPort], interfacesPackageName: String,
                                     datatypeMap: Map[AadlType, Ros2Datatype], reporter: Reporter): ISZ[ST] = {
    var initializers: ISZ[ST] = IS()

    for (p <- inDataPorts) {
      val portDatatype = genPortDatatype(p, interfacesPackageName, datatypeMap, reporter)
      val portName = p.identifier

      initializers = initializers :+
        st"""${pyLocalName(portName)} = ${portDatatype}()
            |self.init_${portName}(${pyLocalName(portName)})
          """
    }

    return initializers
  }

  // packageName and interfacesPackageName as for genPyBaseNodePyFile.  The whole file belongs to the
  // user once generated (overwrite = F), so it carries no preserved-block markers.
  def genPyUserNodePyFile(packageName: String, interfacesPackageName: String, component: AadlThread,
                          datatypeMap: Map[AadlType, Ros2Datatype],
                          hasConverterFiles: B, strictAADLMode: B, reporter: Reporter): (ISZ[String], ST, B, ISZ[Marker]) = {
    val nodeName = genNodeName(component)
    val fileName = genPyNodeSourceName(nodeName)
    var examplePublishers: ISZ[ST] = IS()
    var inDataPorts: ISZ[AadlPort] = IS()
    var inEventPorts: ISZ[(AadlPort, B)] = IS()

    val ports: ISZ[AadlPort] = Generator.generatedPorts(component)

    for (p <- ports) {
      if (p.direction == Direction.Out) {
        examplePublishers = examplePublishers :+ genPyExamplePublisher(p, interfacesPackageName, datatypeMap, reporter)
      }
      else if (p.direction == Direction.In && p.isInstanceOf[AadlDataPort]) {
        inDataPorts = inDataPorts :+ p
      }
      else if (p.direction == Direction.In && !isSporadic(component)) {
        inEventPorts = inEventPorts :+ ((p, isEventPort(genPortDatatype(p, interfacesPackageName, datatypeMap, reporter))))
      }
    }

    var subscriptionHandlers: ISZ[ST] = IS()
    if (isSporadic(component)) {
      var firstSubscriptionHandler: B = true

      for (p <- ports) {
        val portDatatype: String = genPortDatatype(p, interfacesPackageName, datatypeMap, reporter)
        if (p.direction == Direction.In && !p.isInstanceOf[AadlDataPort]) {
          if (strictAADLMode) {
            if (firstSubscriptionHandler) {
              subscriptionHandlers = subscriptionHandlers :+
                genPySubscriptionHandlerSporadicStrictWithExamples(p, portDatatype, inDataPorts)
                firstSubscriptionHandler = false
            } else {
              subscriptionHandlers = subscriptionHandlers :+
                genPySubscriptionHandlerSporadicStrict(p, portDatatype)
            }
          }
          else {
            if (firstSubscriptionHandler) {
              subscriptionHandlers = subscriptionHandlers :+
                genPySubscriptionHandlerSporadicWithExamples(p, portDatatype, inDataPorts)
              firstSubscriptionHandler = false
            } else {
              subscriptionHandlers = subscriptionHandlers :+
                genPySubscriptionHandlerSporadic(p, portDatatype)
            }
          }
        }
      }
    }
    else {
      subscriptionHandlers = subscriptionHandlers :+ genPyTimeTriggeredMethod(inDataPorts, inEventPorts, examplePublishers, strictAADLMode)
    }

    val inDataPortInitializers: ISZ[ST] = genPyUserDataPortInitializers(inDataPorts, interfacesPackageName, datatypeMap, reporter)

    // what the user stub may import; pyImportBlock keeps those its code uses
    val imports: ISZ[PyImport] = ISZ(
      pyImport("rclpy"), pyFromImport("rclpy.node", "Node"),
      pyFromImport("rosidl_runtime_py.convert", "message_to_yaml"),
      pyFromImport(s"${packageName}.base_code.${nodeName}_base_src", s"${nodeName}_base")) ++
      genPortTypeImports(ports, interfacesPackageName, datatypeMap, reporter) ++
      (if (hasConverterFiles) ISZ(pyFromImport(s"${packageName}.base_code.enum_converter", "enumToString"))
       else ISZ[PyImport]())

    val initializeBody: ST =
      if (inDataPortInitializers.size != 0)
        st"""# Optional: override the default-constructed values of the node's incoming data ports.
            |# The generated base __init__ already gives every incoming data port a default value.
            |${(inDataPortInitializers, "\n")}"""
      else st"# Initialize the node's incoming data port values here"

    // the class line, its base on a line of its own (indented 4, `):` closing on the next line)
    // when a long node name makes it too long
    val classLine: ST =
      if (s"class ${nodeName}(${nodeName}_base):".size <= pyMaxLineLength) st"class ${nodeName}(${nodeName}_base):"
      else
        st"""class ${nodeName}(
            |    ${nodeName}_base
            |):"""
    val classBody =
      st"""${classLine}
          |
          |    def __init__(self):
          |        super().__init__()
          |        # invoke initialize entry point
          |        self.initialize()
          |
          |        self.get_logger().info(f'{self.get_name()} infrastructure set up')
          |
          |    # =================================================
          |    #  I n i t i a l i z e    E n t r y    P o i n t
          |    # =================================================
          |
          |    def initialize(self):
          |        self.get_logger().info('Initialize Entry Point invoked')
          |
          |        # Initialize the node
          |
          |        ${initializeBody}
          |
          |    # =================================================
          |    #  C o m p u t e    E n t r y    P o i n t
          |    # =================================================
          |
          |    ${genPyMessageToString()}
          |
          |    ${(subscriptionHandlers, "\n\n")}"""

    val fileBody: ST =
      pyFinish(
        st"""#!/usr/bin/env python3
            |${pyImportBlock(imports, classBody.render)}
            |
            |${CommentTemplate.safeToEditComment_hash}
            |
            |
            |${classBody}""")

    val filePath: ISZ[String] = IS("src", packageName, packageName, "user_code", fileName)

    return (filePath, fileBody, F, IS())
  }

  def genPyNodeRunnerName(compNameS: String): String = {
    // create runner file name
    val nodeNameT: String = s"${compNameS}${py_node_runner_name_suffix}"
    return nodeNameT
  }

  // A strict node's dispatch worker starts before the executor spins and is stopped after it
  // returns, before the node is destroyed, so no dispatch publishes through a destroyed node.
  def genPyNodeRunnerFile(packageName: String, component: AadlThread, strictAADLMode: B): (ISZ[String], ST, B, ISZ[Marker]) = {
    val nodeName = genNodeName(component)
    val fileName = genPyNodeRunnerName(nodeName)

    val setUp: ISZ[ST] =
      ISZ(st"rclpy.init(args=args)", st"node = ${nodeName}()", st"executor = MultiThreadedExecutor()",
        st"executor.add_node(node)") ++ (if (strictAADLMode) ISZ(st"node.start_dispatching()") else ISZ[ST]())
    val tearDown: ISZ[ST] =
      ISZ(st"executor.shutdown()") ++ (if (strictAADLMode) ISZ(st"node.stop_dispatching()") else ISZ[ST]()) ++
        ISZ(st"node.destroy_node()", st"rclpy.try_shutdown()")

    val code =
      st"""def main(args=None):
          |    ${(setUp, "\n")}
          |    try:
          |        executor.spin()
          |    except (KeyboardInterrupt, ExternalShutdownException):
          |        pass
          |    finally:
          |        ${(tearDown, "\n")}
          |
          |
          |if __name__ == '__main__':
          |    main()"""
    val imports: ISZ[PyImport] = ISZ(
      pyImport("rclpy"),
      pyFromImport("rclpy.executors", "ExternalShutdownException"), pyFromImport("rclpy.executors", "MultiThreadedExecutor"),
      pyFromImport(s"${packageName}.user_code.${nodeName}_src", nodeName))

    val fileBody: ST =
      pyFinish(
        st"""#!/usr/bin/env python3
            |${pyImportBlock(imports, code.render)}
            |
            |${CommentTemplate.doNotEditComment_hash}
            |
            |
            |${code}""")

    val filePath: ISZ[String] = IS("src", packageName, packageName, "base_code", fileName)

    return (filePath, fileBody, T, IS())
  }

  def genPyNodeFiles(modelName: String, threadComponents: ISZ[AadlThread], connectionMap: Map[ISZ[String], ISZ[ISZ[String]]],
                     datatypeMap: Map[AadlType, Ros2Datatype], hasConverterFiles: B, strictAADLMode: B,
                     invertTopicBinding: B, reporter: Reporter): ISZ[(ISZ[String], ST, B, ISZ[Marker])] = {
    val top_level_package_nameT: String = genPyPackageName(modelName)
    val interfacesPackageName: String = Generator.genInterfacesPackageName(modelName)
    var py_files: ISZ[(ISZ[String], ST, B, ISZ[Marker])] = IS()
    for (comp <- threadComponents) {
      py_files =
        py_files :+ genPyBaseNodePyFile(top_level_package_nameT, interfacesPackageName, comp, connectionMap, datatypeMap,
                                        strictAADLMode, invertTopicBinding, reporter)
      py_files =
        py_files :+ genPyUserNodePyFile(top_level_package_nameT, interfacesPackageName, comp, datatypeMap, hasConverterFiles,
                                        strictAADLMode, reporter)
      py_files =
        py_files :+ genPyNodeRunnerFile(top_level_package_nameT, comp, strictAADLMode)
    }
    return py_files
  }

  // The Python counterpart of the C++ enumToString overloads (Generator.genCppEnumConverters): one
  // function for every enum, dispatching on the message's class as the C++ overloads dispatch on its
  // type.  An enum message (Generator.genInterfacesPkg) holds its value in a field named for the enum
  // and declares a constant per value, <FIELD>_<VALUE>; the label is "<Enum> <value>" as in C++.
  //
  // enumTypes: (enum field name, enum type, its Python message type from pyMsgType).  The converter
  // refers to each enum message by its Python name, so its imports -- which reach user code through
  // `from ...enum_converter import *` -- agree with every other file's.
  def genPyEnumConverter(enumTypes: ISZ[(String, AadlType, PyMsgType)]): ST = {
    var branches: ISZ[ST] = IS()

    for (enum <- enumTypes) {
      val enumName: String = ops.StringOps(enum._2.classifier.apply(enum._2.classifier.size - 1)).replaceAllLiterally("_", "")
      val pyName: String = enum._3.name
      val field: String = enum._1
      val enumValues: ISZ[String] = enum._2.asInstanceOf[EnumType].values

      val cases: ISZ[ST] =
        for (value <- enumValues) yield
          st"""case ${pyName}.${StringOps(field).toUpper}_${StringOps(value).toUpper}:
              |    return '${enumName} ${value}'"""

      branches = branches :+
        st"""if isinstance(value, ${pyName}):
            |    match value.${field}:
            |        ${(cases, "\n")}
            |        case _:
            |            return 'Unknown value for ${enumName}'"""
    }

    return (
      st"""def enumToString(value):
          |    ${(branches, "\n")}
          |    raise TypeError(f'enumToString: {type(value).__name__} is not an enum message')""")
  }

  def genPyEnumConverterFile(packageName: String, enumTypes: ISZ[(String, AadlType, PyMsgType)]): (ISZ[String], ST, B, ISZ[Marker]) = {
    val imports: ISZ[PyImport] = for (enum <- enumTypes) yield enum._3.importDecl
    val code: ST = genPyEnumConverter(enumTypes)

    val fileBody: ST =
      pyFinish(
        st"""#!/usr/bin/env python3
            |${pyImportBlock(imports, code.render)}
            |
            |${CommentTemplate.doNotEditComment_hash}
            |
            |
            |${code}""")

    val filePath: ISZ[String] = IS("src", packageName, packageName, "base_code", "enum_converter.py")

    return (filePath, fileBody, T, IS())
  }

  def genPyEnumConverterFiles(modelName: String, datatypeMap: Map[AadlType, Ros2Datatype]): ISZ[(ISZ[String], ST, B, ISZ[Marker])] = {
    var enumTypes: ISZ[(String, AadlType, PyMsgType)] = IS()
    val interfacesPackageName: String = Generator.genInterfacesPackageName(modelName)

    // platform-provided types are not generated, so there is nothing to convert for them
    for (key <- datatypeMap.keys if !datatypeMap.get(key).get.isPlatformProvided) {
      key match {
        case _: EnumType =>
          val dtype: Ros2Datatype = datatypeMap.get(key).get
          val datatype: String = dtype.content.apply(0)
          val datatypeName: String = StringOps(datatype).substring(StringOps(datatype).indexOf(' ') + 1, datatype.size)
          enumTypes = enumTypes :+ ((datatypeName, key, pyMsgType(dtype, interfacesPackageName, datatypeMap)))
        case x =>
      }
    }

    if (enumTypes.size == 0) {
      return IS()
    }

    var files: ISZ[(ISZ[String], ST, B, ISZ[Marker])] = IS()
    val packageName: String = genPyPackageName(modelName)

    files = files :+ genPyEnumConverterFile(packageName, enumTypes)

    return files
  }

  //================================================
  //  P a c k a g e   G e n e r a t o r s
  //================================================
  // The Python counterpart of Generator.genCppNodePkg: the node package for the generated ROS 2
  // threads (micro-ROS and platform-provided threads are not passed here)
  def genPyNodePkg(modelName: String, threadComponents: ISZ[AadlThread], connectionMap: Map[ISZ[String], ISZ[ISZ[String]]],
                   datatypeMap: Map[AadlType, Ros2Datatype], strictAADLMode: B, invertTopicBinding: B,
                   reporter: Reporter): ISZ[(ISZ[String], ST, B, ISZ[Marker])] = {
    var files: ISZ[(ISZ[String], ST, B, ISZ[Marker])] = IS()

    // A node class is named after its component (Generator.genNodeName), so it can coincide with a
    // name the generated Python binds itself -- a thread whose class is message_to_yaml would replace
    // the YAML helper in its own user file, one named main the runner's entry point.  The class name
    // is part of the generated API, so it is not renamed behind the user's back: the model is
    // rejected instead.
    val pyRuntimeNames: ISZ[String] = pyReservedNames :+ py_src_node_entry_point_name :+ "enumToString"
    var nameClash: B = F
    for (t <- threadComponents;
         className <- ISZ(genNodeName(t), s"${genNodeName(t)}_base") if ISZOps(pyRuntimeNames).contains(className)) {
      reporter.error(t.component.identifier.pos, toolName,
        s"Thread ${t.pathAsString(".")} would generate the Python class ${className}, a name the generated Python already uses; rename the thread or a component enclosing it")
      nameClash = T
    }
    // Likewise a node whose generated members would collide (pyNodeMembers): get_logger is the port
    // logger's getter as much as the Node's, so neither name can simply be changed.
    for (t <- threadComponents) {
      var seen: Map[String, String] = Map.empty
      for (m <- pyNodeMembers(t, connectionMap, strictAADLMode, invertTopicBinding)) {
        val (name, origin) = m
        if (ISZOps(pyNodeApiNames).contains(name)) {
          reporter.error(t.component.identifier.pos, toolName,
            s"Thread ${t.pathAsString(".")}: ${origin} would generate the Python member ${name}, which would override rclpy's Node.${name}; rename the port")
          nameClash = T
        }
        seen.get(name) match {
          case Some(other) if other != origin =>
            reporter.error(t.component.identifier.pos, toolName,
              s"Thread ${t.pathAsString(".")}: ${other} and ${origin} would both generate the Python member ${name}; rename one of them")
            nameClash = T
          case Some(_) =>
          case _ => seen = seen + name ~> origin
        }
      }
    }
    // Message and field names that a Python message class cannot carry are rejected for every node
    // language by RosUtil.validateGeneratedMessages, before any package is generated.
    if (nameClash) {
      return files
    }

    // before any file is generated, since every message type's Python name depends on it
    pyGeneratedNames = pyDefinedNames(threadComponents)
    val interfacesPackageName: String = Generator.genInterfacesPackageName(modelName)
    pyMessageNames = (for (dt <- datatypeMap.values) yield pyMsgType(dt, interfacesPackageName, datatypeMap).name) :+
      emptyMsgTypeName

    val converterFiles: ISZ[(ISZ[String], ST, B, ISZ[Marker])] = genPyEnumConverterFiles(modelName, datatypeMap)
    val hasConverterFiles: B = (converterFiles.size > 0)
    val top_level_package_nameT: String = genPyPackageName(modelName)

    files = files ++ converterFiles
    files = files ++ genPyNodeFiles(modelName, threadComponents, connectionMap, datatypeMap, hasConverterFiles, strictAADLMode,
                                    invertTopicBinding, reporter)

    files = files :+ genPyInitFile(top_level_package_nameT)
    files = files :+ genPySubInitFile(modelName, "base_code")
    files = files :+ genPySubInitFile(modelName, "user_code")
    files = files :+ genPyResourceFile(modelName)
    files = files :+ genPySetupFile(modelName, threadComponents)
    // the packages supplying the platform-provided payload types the nodes use
    files = files :+ genXmlPackageFile(modelName, Generator.getNativePackages(threadComponents, datatypeMap))
    files = files :+ genCfgSetupFile(modelName)
    files = files :+ genPyCopyrightFile(modelName)
    files = files :+ genPyFlakeFile(modelName)
    files = files :+ genPyPrepFile(modelName)

    return files
  }
}
