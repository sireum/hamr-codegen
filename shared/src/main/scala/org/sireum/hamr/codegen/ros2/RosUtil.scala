// #Sireum
package org.sireum.hamr.codegen.ros2

import org.sireum._
import org.sireum.hamr.ir
import org.sireum.hamr.codegen.common.properties._
import org.sireum.hamr.codegen.common.symbols.{AadlEventDataPort, AadlFeatureData, AadlPort, AadlThread, GclAnnexClauseInfo, SymbolTable}
import org.sireum.hamr.codegen.common.types.{AadlType, AadlTypes, ArrayType, RecordType, TypeUtil}
import org.sireum.hamr.codegen.common.util.TimeUtil
import org.sireum.message.{Position, Reporter}

// A ROS 2 message type as seen by the generated code.
//
//   name:              the message name (e.g. "TempSensor", "Joy")
//   content:           the .msg file's lines; empty for platform-provided types,
//                      for which codegen emits no .msg file
//   nativePackageOpt:  Some(<ros package>) when the type is platform-provided
//                      (e.g. Some("sensor_msgs")), None() when codegen generates
//                      it into the model's <model>_interfaces package
@datatype class Ros2Datatype(val name: String,
                             val content: ISZ[String],
                             val nativePackageOpt: Option[String]) {

  @strictpure def isPlatformProvided: B = nativePackageOpt.nonEmpty

  // The C++ type the generated code uses as the port/topic payload type, e.g.
  // "sensor_msgs::msg::Joy" for a platform-provided type, or
  // "uros_demo_cpp_pkg_interfaces::msg::TempSensor" for a generated one
  @strictpure def cppType(interfacesPackageName: String): String =
    nativePackageOpt match {
      case Some(nativePackage) => s"${nativePackage}::msg::${name}"
      case _ => s"${interfacesPackageName}::msg::${name}"
    }
}

object RosUtil {

  /** A message field's name from a model field's name (and an enum message's field from its type's name): the last
    * `::` segment, `.` to `_`, each upper-case letter to `_` and its lower case (camelCase to snake_case), no
    * leading `_`, no `__` (Ros2Codegen's messages; the C GUMBOX adapters read the same fields). */
  @pure def rosFieldName(name: String): String = {
    var str = ops.StringOps(name).substring(ops.StringOps(name).lastIndexOf(':') + 1, name.size)
    str = ops.StringOps(str).replaceAllLiterally(".", "_")

    var char: C = 'A'
    while (char <= 'Z') {
      var index = ops.StringOps(str).indexOf(char)
      while (index != -1) {
        str = s"${ops.StringOps(str).substring(0, index)}_${char + '\u0020'}${ops.StringOps(str).substring(index + 1, str.size)}"
        index = ops.StringOps(str).indexOf(char)
      }
      char = char + '\u0001'
    }

    if (ops.StringOps(str).startsWith("_")) {
      str = ops.StringOps(str).substring(1, str.size)
    }

    str = ops.StringOps(str).replaceAllLiterally("__", "_")

    return str
  }


  // Python's hard keywords (3.12).  Soft keywords (match, case, type, _) can be identifiers.
  val pythonKeywords: ISZ[String] = ISZ("False", "None", "True", "and", "as", "assert", "async", "await",
    "break", "class", "continue", "def", "del", "elif", "else", "except", "finally", "for", "from",
    "global", "if", "import", "in", "is", "lambda", "nonlocal", "not", "or", "pass", "raise", "return",
    "try", "while", "with", "yield")

  // C and C++17 keywords and alternative tokens that a rosidl name could spell.  Jazzy compiles its
  // generated C as C11 and its C++ as C++17 (C17 adds no keywords to C11), so C++20-only keywords
  // (concept, requires, co_await, ...) are valid names there and are not listed.  rosidl's C and C++ generators emit message and field
  // names unmangled, so one of these as a name breaks the interfaces package's C/C++ build -- which every
  // model's interfaces package runs, whatever the node language.  Names starting with an underscore or an
  // upper-case letter (_Bool, ...) are left out: rosidl's own naming rules already exclude them as fields.
  //
  // Not covered: names that standard C headers define as macros (NULL, EOF, BUFSIZ as message names;
  // errno, stdin as fields) also break the native build.  That set is large and open-ended, and the
  // problem predates the Python nodes, so it is left to a general fix (doc/Ros2PythonNodes-design.md).
  val cAndCppKeywords: ISZ[String] = ISZ("alignas", "alignof", "and", "and_eq", "asm", "auto", "bitand",
    "bitor", "bool", "break", "case", "catch", "char", "char16_t", "char32_t", "class", "compl",
    "const", "constexpr", "const_cast", "continue", "decltype", "default", "delete", "do", "double",
    "dynamic_cast", "else", "enum", "explicit", "export", "extern", "false", "float", "for", "friend", "goto",
    "if", "inline", "int", "long", "mutable", "namespace", "new", "noexcept", "not", "not_eq", "nullptr",
    "operator", "or", "or_eq", "private", "protected", "public", "register", "reinterpret_cast", "restrict",
    "return", "short", "signed", "sizeof", "static", "static_assert", "static_cast", "struct", "switch",
    "template", "this", "thread_local", "throw", "true", "try", "typedef", "typeid", "typename", "union",
    "unsigned", "using", "virtual", "void", "volatile", "wchar_t", "while", "xor", "xor_eq")

  // Field names that collide with what rosidl's Python message class defines itself (Jazzy's
  // _msg.py.em): every field gets a slot _<field> and a property <field>, so a field named
  // fields_and_field_types clashes with the class attribute _fields_and_field_types, and one named
  // get_fields_and_field_types replaces the class method.
  val rosidlReservedFieldNames: ISZ[String] = ISZ("fields_and_field_types", "get_fields_and_field_types")

  // The field-less message every interfaces package holds for event ports (Generator.genInterfacesPkg)
  val syntheticEmptyMessageName: String = "Empty"

  @strictpure def isLower(c: C): B = 'a' <= c && c <= 'z'
  @strictpure def isUpper(c: C): B = 'A' <= c && c <= 'Z'
  @strictpure def isDigit(c: C): B = '0' <= c && c <= '9'

  // rosidl's VALID_FIELD_NAME_PATTERN: ^(?!.*__)(?!.*_$)[a-z][a-z0-9_]*$
  def isValidRosFieldName(name: String): B = {
    val cs = conversions.String.toCis(name)
    if (cs.isEmpty || !isLower(cs(0)) || cs(cs.size - 1) == '_') {
      return F
    }
    for (i <- 1 until cs.size) {
      val c = cs(i)
      if (!(isLower(c) || isDigit(c) || c == '_') || (c == '_' && cs(i - 1) == '_')) {
        return F
      }
    }
    return T
  }

  // rosidl's VALID_MESSAGE_NAME_PATTERN: ^[A-Z][A-Za-z0-9]*$
  def isValidRosMessageName(name: String): B = {
    val cs = conversions.String.toCis(name)
    if (cs.isEmpty || !isUpper(cs(0))) {
      return F
    }
    for (c <- cs if !(isUpper(c) || isLower(c) || isDigit(c))) {
      return F
    }
    return T
  }

  // rosidl's VALID_CONSTANT_NAME_PATTERN: ^[A-Z]([A-Z0-9_]?[A-Z0-9]+)*$ -- upper case, digits and
  // single underscores, not ending in one
  def isValidRosConstantName(name: String): B = {
    val cs = conversions.String.toCis(name)
    if (cs.isEmpty || !isUpper(cs(0)) || cs(cs.size - 1) == '_') {
      return F
    }
    for (i <- 1 until cs.size) {
      val c = cs(i)
      if (!(isUpper(c) || isDigit(c) || c == '_') || (c == '_' && cs(i - 1) == '_')) {
        return F
      }
    }
    return T
  }

  // Every message type the model's interfaces package generates must fit rosidl's naming patterns,
  // must not be a keyword in Python, C or C++, and must not collide with what rosidl generates itself
  // or with another message.  Checked here, for every node language, because the interfaces package is
  // built for all of them; a violation is otherwise a failure in colcon build or at import time.  This
  // is not a complete guarantee: names that C headers define as macros are not caught (see
  // cAndCppKeywords).  Platform-provided types are not generated.
  def validateGeneratedMessages(datatypeMap: Map[AadlType, Ros2Datatype], reporter: Reporter): Unit = {
    val keywords: ISZ[String] = pythonKeywords ++ cAndCppKeywords

    // Two messages whose names are equal ignoring case cannot both exist: codegen writes each to
    // msg/<name>.msg, and on a case-insensitive file system (the default on macOS and Windows) the second
    // silently replaces the first.  The rule also covers rosidl's own clashes: it names the generated
    // files after the name in snake case (AB and Ab both become _ab.py), and for these names -- rosidl's
    // pattern allows no underscores -- equal snake-case names imply names equal ignoring case (not the
    // converse: FooBar and Foobar give foo_bar and foobar).  The interfaces package always also holds the
    // field-less Empty message used for event ports, so a model message with that name in any case,
    // Empty itself included, is rejected.  The same name from several model types (aliases) is one
    // message, not a clash; each clashing name is reported once.
    var names: ISZ[String] = ISZ()
    for (dtype <- datatypeMap.values if !dtype.isPlatformProvided && !ops.ISZOps(names).contains(dtype.name)) {
      names = names :+ dtype.name
    }
    var byLowerName: Map[String, String] = Map.empty
    for (name <- names) {
      val lower: String = ops.StringOps(name).toLower
      if (lower == ops.StringOps(syntheticEmptyMessageName).toLower) {
        reporter.error(None(), toolName,
          s"The ROS 2 message ${name} would clash with the ${syntheticEmptyMessageName} message HAMR generates for event ports; rename the type")
      } else {
        byLowerName.get(lower) match {
          case Some(other) =>
            reporter.error(None(), toolName,
              s"The ROS 2 messages ${other} and ${name} differ only in case, so their files would clash; rename one of the types")
          case _ => byLowerName = byLowerName + lower ~> name
        }
      }
    }
    for (key <- datatypeMap.keys if !datatypeMap.get(key).get.isPlatformProvided) {
      val dtype: Ros2Datatype = datatypeMap.get(key).get
      if (!isValidRosMessageName(dtype.name) || ops.ISZOps(keywords).contains(dtype.name)) {
        reporter.error(None(), toolName,
          s"Type ${key.name} would generate the ROS 2 message ${dtype.name}, which is not a valid message name for every ROS 2 client library (a keyword, or not of the form [A-Z][A-Za-z0-9]*); rename the type")
      }
      // A definition holds one "<type> <field>" or "<type> <CONSTANT>=<value>" per line; an element of
      // content can hold several lines (a multidimensional array's whole definition).
      for (element <- dtype.content;
           rawLine <- ops.StringOps(element).split(c => c == '\n')) {
        val line: String = ops.StringOps(rawLine).trim
        val space: Z = ops.StringOps(line).indexOf(' ')
        if (line.size > 0 && !ops.StringOps(line).startsWith("#") && space > 0) {
          val decl: String = ops.StringOps(ops.StringOps(line).substring(space + 1, line.size)).trim
          val eq: Z = ops.StringOps(decl).indexOf('=')
          val isConstant: B = eq >= 0
          val member: String = if (isConstant) ops.StringOps(ops.StringOps(decl).substring(0, eq)).trim else decl
          val valid: B = if (isConstant) isValidRosConstantName(member) else isValidRosFieldName(member)
          if (!valid || ops.ISZOps(keywords).contains(member) || ops.ISZOps(rosidlReservedFieldNames).contains(member)) {
            reporter.error(None(), toolName,
              s"Type ${key.name} would generate the ROS 2 message ${dtype.name} with the ${if (isConstant) "constant" else "field"} ${member}, which rosidl or a ROS 2 client library cannot use (a keyword, a name rosidl generates itself, or not of rosidl's form); rename it")
          }
        }
      }
    }
  }

  /** The Period of periodic thread t in ns, for the ROS 2 timers (doc/ExactTime-design.md, D7).
    * Every timer site converts through here, so a period that has to be rounded is reported once. */
  def periodNs(t: AadlThread, reporter: Reporter): Z = {
    t.periodPs match {
      case Some(ps) =>
        return TimeUtil.fromPicoseconds(ps, TimeUtil.psPerNs, TimeUtil.maxS64,
          s"Period of ${t.pathAsString(".")} (${OsateProperties.TIMING_PROPERTIES__PERIOD})",
          "ROS 2 timers", t.component.identifier.pos, reporter)
      case _ => halt(s"Infeasible: linter should have ensured periodic thread ${t.pathAsString(".")} has a period")
    }
  }

  val toolName: String = "Ros2Codegen"

  @pure def isMicroRos(aadlThread: AadlThread): B = {
    PropertyUtil.getDiscreetPropertyValue(aadlThread.properties, Hamr_Ros_Properties.HAMR_ROS__Ros_Node_Kind) match {
      case Some(ir.ValueProp("microRos")) => return T
      case _ => return F
    }
  }

  @pure def isPlatformProvided(aadlType: AadlType): B = {
    return HamrProperties.getProvenance(aadlType.properties, HamrProperties.HAMR__TYPE_PROVENANCE) ==
      HamrProperties.Provenances.Platform_Provided
  }

  // A platform-provided component is realized by an executable that already exists on the target
  // (a stock node such as turtlesim).  Codegen emits no code for it -- only a launch entry and an
  // exec_depend -- but it stays in the model, so connections, type checking and contract
  // composition still see the true topology.
  @pure def isPlatformProvidedComponent(thread: AadlThread): B = {
    return HamrProperties.getProvenance(thread.properties, HamrProperties.HAMR__COMPONENT_PROVENANCE) ==
      HamrProperties.Provenances.Platform_Provided
  }

  // Resolves the ROS package and executable of a platform-provided component.
  //
  // The structural convention is the type convention one level up: SysML package = ROS package,
  // part def = executable name, so turtlesim::turtlesim_node denotes
  // `ros2 run turtlesim turtlesim_node`.  Native_Name overrides it, taking the two-segment
  // "<package>/<executable>" form here (types use the three-segment "<pkg>/msg/<Type>" form).
  //
  // Both are trust-me strings to verification -- the same stance as mirror fields, applied to a
  // component's identity.
  def getNativeExecutable(thread: AadlThread, reporter: Reporter): Option[(String, String)] = {
    val posOpt = thread.component.identifier.pos
    PropertyUtil.getDiscreetPropertyValue(thread.properties, HamrProperties.HAMR__NATIVE_NAME) match {
      case Some(ir.ValueProp(nativeName)) =>
        val segments = ops.StringOps(nativeName).split(c => c == '/')
        if (segments.size != 2) {
          reporter.error(posOpt, toolName,
            s"${HamrProperties.HAMR__NATIVE_NAME} of the platform-provided component ${thread.identifier} must have the form '<package>/<executable>' but found '$nativeName'")
          return None()
        }
        return Some((segments(0), segments(1)))
      case Some(x) =>
        reporter.error(posOpt, toolName, s"Expecting a string value for ${HamrProperties.HAMR__NATIVE_NAME} but found: $x")
        return None()
      case _ =>
        thread.component.classifier match {
          case Some(classifier) =>
            val segments = ops.StringOps(classifier.name).split(c => c == ':')
            if (segments.size != 2) {
              reporter.error(posOpt, toolName,
                st"""The executable of the platform-provided component ${thread.identifier} cannot be derived from its
                    |classifier '${classifier.name}'.  The structural convention is <ros package>::<executable>, i.e. the
                    |component must be declared directly in a package named after its ROS package.  Use
                    |${HamrProperties.HAMR__NATIVE_NAME} to supply the name explicitly.""".render)
              return None()
            }
            return Some((segments(0), segments(1)))
          case _ =>
            reporter.error(posOpt, toolName,
              s"The platform-provided component ${thread.identifier} has no classifier to derive its executable from; use ${HamrProperties.HAMR__NATIVE_NAME}")
            return None()
        }
    }
  }

  // Codegen emits nothing for a platform-provided component, so "contracts only" holds by
  // construction; what remains is hygiene -- properties that only direct generation are
  // meaningless on it.  Dispatch_Protocol/Period stay legal: they inform scheduling analysis
  // rather than generation.
  def validatePlatformProvidedComponents(threads: ISZ[AadlThread], reporter: Reporter): Unit = {
    for (thread <- threads if isPlatformProvidedComponent(thread)) {
      for (p <- ISZ(HamrProperties.HAMR__IMPLEMENTATION_LANGUAGE, Hamr_Ros_Properties.HAMR_ROS__Ros_Node_Kind)) {
        if (PropertyUtil.getDiscreetPropertyValue(thread.properties, p).nonEmpty) {
          reporter.warn(thread.component.identifier.pos, toolName,
            s"${p} is a generation-only property, but no code is generated for the platform-provided component ${thread.identifier}")
        }
      }
    }
  }

  // The ROS namespace a node is deployed under, or "" when unset (rcl's "no namespace").
  //
  // This is per-node deployment configuration rather than a platform-provided-component feature,
  // so it applies to any thread and is normally set at the usage site; the frontend has already
  // resolved usage-over-definition by the time the property reaches AIR.  The value is passed
  // through to rcl verbatim -- relative names compose with it during rcl's own name expansion,
  // which is why codegen performs no string concatenation of its own.
  @pure def getRosNamespace(thread: AadlThread): String = {
    PropertyUtil.getDiscreetPropertyValue(thread.properties, Hamr_Ros_Properties.HAMR_ROS__Ros_Namespace) match {
      case Some(ir.ValueProp(ns)) => return ns
      case _ => return ""
    }
  }

  def validateRosNamespaces(threads: ISZ[AadlThread], reporter: Reporter): Unit = {
    for (thread <- threads) {
      PropertyUtil.getDiscreetPropertyValue(thread.properties, Hamr_Ros_Properties.HAMR_ROS__Ros_Namespace) match {
        case Some(ir.ValueProp(_)) =>
        case Some(x) =>
          reporter.error(thread.component.identifier.pos, toolName,
            s"Expecting a string value for ${Hamr_Ros_Properties.HAMR_ROS__Ros_Namespace} on ${thread.identifier} but found: $x")
        case _ =>
      }
    }
  }

  // The port's Ros_Topic_Name, or None().  The frontend has already collapsed a usage-site port
  // refinement over the port definition, so at most one value reaches AIR.
  @pure def topicNameProperty(port: AadlPort): Option[String] = {
    PropertyUtil.getDiscreetPropertyValue(port.feature.properties, Hamr_Ros_Properties.HAMR_ROS__Ros_Topic_Name) match {
      case Some(ir.ValueProp(name)) => return Some(name)
      case _ => return None()
    }
  }

  // The topic name a platform-provided node's own executable gives this port (Native_Name on the
  // port), or None() when the model does not state it.  Validated by validatePortNativeNames.
  @pure def getNativeTopicName(port: AadlPort): Option[String] = {
    PropertyUtil.getDiscreetPropertyValue(port.feature.properties, HamrProperties.HAMR__NATIVE_NAME) match {
      case Some(ir.ValueProp(name)) => return Some(name)
      case _ => return None()
    }
  }

  // The topic a port is bound to in the ROS graph when the model names one: Ros_Topic_Name, or
  // else the port's Native_Name -- on a platform-provided node's port, the name its executable
  // uses, left unremapped.  None() when the port takes the path-derived default.
  //
  // The fallback applies to any port; a Native_Name on a generated node's port is rejected by
  // validatePortNativeNames, and generation stops before any file is written.
  @pure def getExplicitTopicName(port: AadlPort): Option[String] = {
    topicNameProperty(port) match {
      case Some(name) => return Some(name)
      case _ => return getNativeTopicName(port)
    }
  }

  // A platform-provided node's port as (native name, graph name).  The native name is what the
  // stock executable calls the topic; the graph name is the topic the port is bound to.
  // Ros_Topic_Name alone is assumed to be the native name too (the reading every model used
  // before Native_Name was allowed on ports), and Native_Name alone is left unremapped.  None()
  // for a port with neither.
  @pure def portTopicNames(port: AadlPort): Option[(String, String)] = {
    (getNativeTopicName(port), topicNameProperty(port)) match {
      case (Some(nativeName), Some(graph)) => return Some((nativeName, graph))
      case (Some(nativeName), _) => return Some((nativeName, nativeName))
      case (_, Some(graph)) => return Some((graph, graph))
      case _ => return None()
    }
  }

  // Prefix that limits a remap rule to topics.  rcl gives an unprefixed rule both the topic and
  // the service flag, so `can_tx:=...` would also move a service named can_tx, which the model
  // knows nothing about.  It goes on the match side only.
  val TOPIC_REMAP_PREFIX: String = "rostopic://"

  // rmw's limit on the length of a fully-qualified topic name (RMW_TOPIC_MAX_NAME_LENGTH)
  val MAX_TOPIC_NAME_LENGTH: Z = 247

  // The (from, to) remap rules a platform-provided node's launch entry carries: one per native
  // topic whose graph name resolves to a different topic under the node's namespace.  Ports whose
  // native names resolve to the same topic share one rule, spelled as the first such port in model
  // order spells it (validatePortNativeNames rejects ports that disagree on the target).  A port
  // with only Ros_Topic_Name never yields a rule, since its two names are equal.  The rules are
  // returned unprefixed; the launch emitters add TOPIC_REMAP_PREFIX to the match side.
  def platformProvidedRemaps(thread: AadlThread): ISZ[(String, String)] = {
    val ns = getRosNamespace(thread)
    var rules: ISZ[(String, String)] = ISZ()
    var covered: Set[String] = Set.empty // resolved native names that already have a rule
    for (port <- thread.getPorts()) {
      portTopicNames(port) match {
        case Some((nativeName, graph)) =>
          val nativeTopic = absolutizeTopicName(nativeName, ns)
          if (nativeTopic != absolutizeTopicName(graph, ns) && !covered.contains(nativeTopic)) {
            rules = rules :+ ((nativeName, graph))
            covered = covered + nativeTopic
          }
        case _ =>
      }
    }
    return rules
  }

  // Why the given topic name cannot appear in a generated remap rule, or None() when it can.
  //
  // The lexical rules are those rcl (rcl_validate_topic_name, before expansion) and rmw
  // (rmw_validate_full_topic_name, after it) apply to a topic name.  Two classes that ROS does
  // accept are refused: private names (~) and substitutions ({node}), which expand against the
  // node name, which the comparisons here do not model.  A token beginning with "__" is refused
  // too: as the match side of a rule, __node, __name and __ns are rcl's node-rename and
  // namespace commands rather than topic names.  Keeping to these rules is also what makes it
  // safe to emit the name unescaped into an XML attribute, a Python string literal, and the
  // from:=to form.
  def remapTopicNameProblem(name: String, namespace: String): Option[String] = {
    val nameOps = ops.StringOps(name)
    if (name == "") {
      return Some("it is empty")
    }
    if (nameOps.contains("~")) {
      return Some("private names (~) are not supported in a remap rule")
    }
    if (nameOps.contains("{") || nameOps.contains("}")) {
      return Some("substitutions ({...}) are not supported in a remap rule")
    }
    val cs = conversions.String.toCis(name)
    var i: Z = 0
    var tokenStart: Z = 0
    while (i <= cs.size) {
      if (i == cs.size || cs(i) == '/') {
        if (i == tokenStart) {
          if (i == cs.size) {
            return Some("it ends with '/'")
          } else if (i != 0) {
            return Some("it contains '//'")
          }
          // else the leading '/' of an absolute name
        } else {
          val token = nameOps.substring(tokenStart, i)
          if ('0' <= cs(tokenStart) && cs(tokenStart) <= '9') {
            return Some(s"its token '$token' begins with a digit")
          }
          if (ops.StringOps(token).startsWith("__")) {
            return Some(s"its token '$token' begins with '__', which rcl reserves for its own remap commands (__node, __name, __ns)")
          }
        }
        tokenStart = i + 1
      } else {
        val c = cs(i)
        if (!(('a' <= c && c <= 'z') || ('A' <= c && c <= 'Z') || ('0' <= c && c <= '9') || c == '_')) {
          return Some(s"it contains '$c'; a topic name has only letters, digits, '_' and '/'")
        }
      }
      i = i + 1
    }
    val resolved = absolutizeTopicName(name, namespace)
    if (resolved.size > MAX_TOPIC_NAME_LENGTH) {
      return Some(s"it resolves to '$resolved', ${resolved.size} characters, more than the ${MAX_TOPIC_NAME_LENGTH} ROS allows")
    }
    return None()
  }

  // Checks Native_Name on ports, which names the topic a platform-provided node's own executable
  // uses, and the remap rules it gives rise to.  Every error is reported before returning.
  def validatePortNativeNames(threads: ISZ[AadlThread], reporter: Reporter): Unit = {
    for (thread <- threads) {
      val platformProvided = isPlatformProvidedComponent(thread)
      val ns = getRosNamespace(thread)
      for (port <- thread.getPorts()) {
        PropertyUtil.getDiscreetPropertyValue(port.feature.properties, HamrProperties.HAMR__NATIVE_NAME) match {
          case Some(ir.ValueProp(nativeName)) =>
            if (!platformProvided) {
              reporter.error(port.posOpt, toolName,
                st"""${HamrProperties.HAMR__NATIVE_NAME} on port ${thread.identifier}.${port.identifier} names a stock executable's
                    |topic, but ${thread.identifier} is generated.  Use ${Hamr_Ros_Properties.HAMR_ROS__Ros_Topic_Name} to name a generated node's topic.""".render)
            } else if (isRosoutPort(port)) {
              reporter.error(port.posOpt, toolName,
                s"${HamrProperties.HAMR__NATIVE_NAME} on the reserved port ${thread.identifier}.${ROSOUT_PORT_ID}: the platform pins its topic to ${ROSOUT_TOPIC}")
            } else {
              remapTopicNameProblem(nativeName, ns) match {
                case Some(why) =>
                  reporter.error(port.posOpt, toolName,
                    s"The ${HamrProperties.HAMR__NATIVE_NAME} '$nativeName' of port ${thread.identifier}.${port.identifier} cannot be used: $why")
                case _ =>
              }
              // the target side goes into the launch file too, when a rule is emitted for it
              topicNameProperty(port) match {
                case Some(graph) if absolutizeTopicName(nativeName, ns) != absolutizeTopicName(graph, ns) =>
                  remapTopicNameProblem(graph, ns) match {
                    case Some(why) =>
                      reporter.error(port.posOpt, toolName,
                        s"The ${Hamr_Ros_Properties.HAMR_ROS__Ros_Topic_Name} '$graph' of port ${thread.identifier}.${port.identifier} cannot be the target of a remap rule: $why")
                    case _ =>
                  }
                case _ =>
              }
            }
          case Some(x) =>
            reporter.error(port.posOpt, toolName,
              s"Expecting a string value for ${HamrProperties.HAMR__NATIVE_NAME} on port ${thread.identifier}.${port.identifier} but found: $x")
          case _ =>
        }
      }
      if (platformProvided) {
        validateNativeTopicAliases(thread, ns, reporter)
      }
    }
  }

  // One native topic cannot be remapped to two topics.  Ports of a platform-provided node are
  // grouped by the topic their native names resolve to (portTopicNames, so a port with only
  // Ros_Topic_Name takes part under that name), and within a group the graph names must resolve
  // to the same topic.
  def validateNativeTopicAliases(thread: AadlThread, ns: String, reporter: Reporter): Unit = {
    var first: Map[String, (AadlPort, String)] = Map.empty // resolved native topic -> (port, resolved graph)
    for (port <- thread.getPorts() if !isRosoutPort(port)) {
      portTopicNames(port) match {
        case Some((nativeName, graph)) =>
          val nativeTopic = absolutizeTopicName(nativeName, ns)
          val graphTopic = absolutizeTopicName(graph, ns)
          first.get(nativeTopic) match {
            case Some((other, otherGraphTopic)) =>
              if (otherGraphTopic != graphTopic) {
                // a port with only Ros_Topic_Name is in the conflict under the legacy reading, which
                // the modeler may not have meant; say so
                val legacy: ISZ[AadlPort] = for (p <- ISZ(other, port) if getNativeTopicName(p).isEmpty) yield p
                val hint: ISZ[ST] =
                  if (legacy.isEmpty) ISZ()
                  else ISZ(
                    st"${(for (p <- legacy) yield st"${thread.identifier}.${p.identifier}", " and ")} ${if (legacy.size == 1) "has" else "have"} only ${Hamr_Ros_Properties.HAMR_ROS__Ros_Topic_Name}, which is read as the",
                    st"executable's own topic name; add ${HamrProperties.HAMR__NATIVE_NAME} if the executable calls it something else.")
                val lines: ISZ[ST] = ISZ[ST](
                  st"Ports ${thread.identifier}.${other.identifier} and ${thread.identifier}.${port.identifier} of the platform-provided component both name the",
                  st"executable's topic '$nativeTopic' but bind it to different topics ('$otherGraphTopic' and '$graphTopic');",
                  st"one topic of the executable cannot be remapped to two.") ++ hint
                reporter.error(port.posOpt, toolName, st"${(lines, "\n")}".render)
              }
            case _ =>
              first = first + (nativeTopic ~> ((port, graphTopic)))
          }
        case _ =>
      }
    }
  }

  @strictpure def isAbsoluteTopicName(name: String): B =
    ops.StringOps(name).startsWith("/")

  // Resolves a topic name to its fully-qualified form under the given namespace, mirroring rcl's
  // name expansion.  Absolute names are used verbatim; a relative name composes with the
  // namespace, and with no namespace simply gains the leading slash.
  //
  // Codegen only needs this for the *peer* end of an edge: the declaring end passes its literal
  // string through and lets rcl expand it against that node's own namespace, but binding the peer
  // to the same relative string would resolve it under the peer's namespace instead and silently
  // sever the edge.
  @pure def absolutizeTopicName(name: String, namespace: String): String = {
    if (isAbsoluteTopicName(name)) {
      return name
    }
    val ns = ops.StringOps(namespace)
    val trimmed: String =
      if (ns.startsWith("/")) ns.substring(1, namespace.size)
      else namespace
    if (trimmed == "") {
      return s"/${name}"
    }
    return s"/${trimmed}/${name}"
  }

  // `rosout` is a reserved port name: every ROS node has a built-in /rosout log publisher, so a
  // model port so named necessarily denotes that built-in rather than declaring something new.
  // Its declaration must therefore match the built-in's fixed identity (see validateRosoutPorts).
  // A port with any other name carrying rcl_interfaces::Log is entirely ordinary.
  val ROSOUT_PORT_ID: String = "rosout"

  // The platform pins the rosout topic; default (port-path) name derivation does not apply to it
  val ROSOUT_TOPIC: String = "/rosout"

  val ROSOUT_CLASSIFIER: ISZ[String] = ISZ("rcl_interfaces", "Log")

  @strictpure def isRosoutPort(port: AadlPort): B = port.identifier == ROSOUT_PORT_ID

  // An out `rosout` port is realized by the rcl logging infrastructure as a side effect of
  // enabling logging -- never by application code -- so codegen emits no publisher and no put_
  // API for it.  On micro-ROS its presence is additionally what turns rcl logging on.
  @strictpure def isInfrastructureRealized(port: AadlPort): B =
    isRosoutPort(port) && port.direction == ir.Direction.Out

  @strictpure def producesRosout(thread: AadlThread): B =
    ops.ISZOps(thread.getPorts()).exists(p => isInfrastructureRealized(p))

  // A port named `rosout` refers to the platform's built-in log topic, so its declaration must
  // agree with that built-in: an event data port carrying rcl_interfaces::Log.  Port_Provenance
  // is optional on it -- documentation rather than trigger -- but must be Infrastructure when
  // given.  Any disagreement is a validation error rather than something codegen works around.
  def validateRosoutPorts(threads: ISZ[AadlThread], reporter: Reporter): Unit = {
    for (thread <- threads;
         port <- thread.getPorts() if isRosoutPort(port)) {
      port match {
        case p: AadlEventDataPort =>
          if (p.aadlType.classifier != ROSOUT_CLASSIFIER) {
            reporter.error(port.posOpt, toolName,
              st"""The reserved port name '${ROSOUT_PORT_ID}' denotes the platform's built-in log topic, so it must
                  |carry ${(ROSOUT_CLASSIFIER, "::")} but ${thread.identifier}'s carries ${p.aadlType.name}.
                  |Rename the port if an ordinary topic was intended.""".render)
          }
        case _ =>
          reporter.error(port.posOpt, toolName,
            st"""The reserved port name '${ROSOUT_PORT_ID}' denotes the platform's built-in log topic, so it must be
                |an event data port carrying ${(ROSOUT_CLASSIFIER, "::")}.
                |Rename the port if an ordinary port was intended.""".render)
      }

      PropertyUtil.getDiscreetPropertyValue(port.feature.properties, HamrProperties.HAMR__PORT_PROVENANCE) match {
        case Some(ir.ValueProp("Infrastructure")) =>
        case Some(x) =>
          reporter.error(port.posOpt, toolName,
            s"${HamrProperties.HAMR__PORT_PROVENANCE} of the reserved port '${ROSOUT_PORT_ID}' must be Infrastructure but found: $x")
        case _ => // absent is fine -- the reserved name is itself the trigger
      }
    }
  }

  // Resolves the native (ROS) package and message name of a platform-provided type.
  //
  // By default these come from model structure -- SysML/AADL package name = ROS package
  // name and data component name = message name, so sensor_msgs::Joy denotes
  // sensor_msgs/msg/Joy.  An explicit HAMR::Native_Name property overrides that
  // derivation; its value must be of the form "<package>/msg/<Type>".
  def getNativeTypeName(aadlType: AadlType, reporter: Reporter): Option[(String, String)] = {
    val posOpt: Option[Position] = aadlType.container match {
      case Some(c) => c.identifier.pos
      case _ => None()
    }
    PropertyUtil.getDiscreetPropertyValue(aadlType.properties, HamrProperties.HAMR__NATIVE_NAME) match {
      case Some(ir.ValueProp(nativeName)) =>
        val segments = ops.StringOps(nativeName).split(c => c == '/')
        if (segments.size != 3 || segments(1) != "msg") {
          reporter.error(posOpt, toolName,
            s"${HamrProperties.HAMR__NATIVE_NAME} of the platform-provided type ${aadlType.name} must have the form '<package>/msg/<Type>' but found '$nativeName'")
          return None()
        }
        return Some((segments(0), segments(2)))
      case Some(x) =>
        reporter.error(posOpt, toolName, s"Expecting a string value for ${HamrProperties.HAMR__NATIVE_NAME} but found: $x")
        return None()
      case _ =>
        if (aadlType.classifier.size != 2) {
          reporter.error(posOpt, toolName,
            st"""The native name of the platform-provided type ${aadlType.name} cannot be derived from its classifier.
                |The structural convention is <ros package>::<Message>, i.e. the type must be declared directly in a
                |package named after its ROS package.  Use ${HamrProperties.HAMR__NATIVE_NAME} to supply the name explicitly.""".render)
          return None()
        }
        return Some((aadlType.classifier(0), aadlType.classifier(1)))
    }
  }

  /** A GUMBO state variable of a thread: its name, its type (none: the classifier is not a model type, which
    * the GUMBO resolver reports) and position. */
  @datatype class StateVar(val name: String, val aadlTypeOpt: Option[AadlType], val posOpt: Option[Position])

  /** The GUMBO state variables of a thread, in declaration order. */
  @pure def getStateVars(thread: AadlThread, symbolTable: SymbolTable, aadlTypes: AadlTypes): ISZ[StateVar] = {
    var r = ISZ[StateVar]()
    symbolTable.annexClauseInfos.get(thread.path) match {
      case Some(infos) =>
        for (info <- infos) {
          info match {
            case g: GclAnnexClauseInfo =>
              for (sv <- g.annex.state) {
                r = r :+ StateVar(name = sv.name, aadlTypeOpt = aadlTypes.typeMap.get(sv.classifier), posOpt = sv.posOpt)
              }
            case _ =>
          }
        }
      case _ =>
    }
    return r
  }

  /** The types the interfaces package must define: every port's (of every thread), and the GUMBO state
    * variables' of `stateThreads` (the nodes that get their state variables as members: strict C++), with
    * what their records and arrays reach, ordered so that a type always follows the types it depends on.
    *
    * Platform-provided types are collected but not descended into: their fields are specification-level
    * mirrors rather than a layout claim, so codegen never emits them (nor anything they reference). They carry
    * no dependencies and are therefore appended after the ordered generated types.
    *
    * Returns None, after reporting an error, when a generated type has a platform-provided field: that field is
    * outside the generated set, so the types cannot be ordered. */
  def getTouchedTypes(aadlTypes: AadlTypes, symbolTable: SymbolTable, stateThreads: ISZ[AadlThread],
                      reporter: Reporter): Option[ISZ[AadlType]] = {
    var generated: Set[AadlType] = Set.empty
    var platformProvided: Set[AadlType] = Set.empty
    var hasPlatformProvidedField: B = F

    def add(posOpt: Option[Position], aadlType: AadlType): Unit = {
      if (isPlatformProvided(aadlType)) {
        platformProvided = platformProvided + aadlType
        return
      }

      aadlType match {
        case t: ArrayType =>
          add(posOpt, t.baseType)
        case t: RecordType =>
          for (f <- t.fields.values) {
            if (isPlatformProvided(f)) {
              reporter.error(posOpt, toolName,
                s"Platform-provided type ${f.name} is used as a field of the generated type ${t.name}, which is not currently supported")
              hasPlatformProvidedField = T
            }
            add(posOpt, f)
          }
        case _ =>
      }

      generated = generated + aadlType
    }

    for (thread <- symbolTable.getThreads();
         port <- thread.getPorts()) {
      port match {
        case d: AadlFeatureData => add(port.feature.identifier.pos, d.aadlType)
        case _ =>
      }
    }

    for (thread <- stateThreads; sv <- getStateVars(thread, symbolTable, aadlTypes)) {
      sv.aadlTypeOpt match {
        case Some(t) => add(sv.posOpt, t)
        case _ =>
      }
    }

    if (hasPlatformProvidedField) {
      return None()
    }

    val orderedGenerated: ISZ[AadlType] =
      if (generated.isEmpty) ISZ()
      else for (typeName <- TypeUtil.orderTypeDependencies(generated.elements)) yield aadlTypes.typeMap.get(typeName).get

    return Some(orderedGenerated ++ platformProvided.elements)
  }
}
