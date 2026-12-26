// #Sireum

package org.sireum.hamr.codegen.ros2

import org.sireum._
import org.sireum.hamr.codegen.common.containers.{BlockMarker, Marker}
import org.sireum.hamr.codegen.common.properties.{HamrProperties, Hamr_Ros_Properties, OsateProperties, PropertyUtil}
import org.sireum.hamr.codegen.common.symbols.{AadlComponent, AadlDataPort, AadlEventDataPort, AadlEventPort, AadlPort, AadlProcess, AadlSystem, AadlThread, Dispatch_Protocol}
import org.sireum.hamr.codegen.common.templates.CommentTemplate
import org.sireum.hamr.codegen.common.types.{AadlType, ArrayType, BaseType, EnumType, RecordType}
import org.sireum.hamr.codegen.common.util.HamrCli.CodegenNodesCodeLanguage
import org.sireum.hamr.ir
import org.sireum.hamr.ir.Direction
import org.sireum.message.{Position, Reporter}
import org.sireum.ops.{ISZOps, StringOps}

object Generator {

  val toolName: String = "Ros2Codegen"

  val node_executable_filename_suffix: String = "_exe"
  val launch_node_decl_suffix: String = "_node"
  val py_launch_file_name_suffix: String = ".launch.py"
  val xml_launch_file_name_suffix: String = ".launch.xml"
  val py_package_name_suffix: String = "_py_pkg"
  val cpp_package_name_suffix: String = "_cpp_pkg"
  val cpp_src_node_name_suffix: String = "_src.cpp"
  val cpp_src_node_header_name_suffix: String = "_src.hpp"
  val cpp_node_runner_name_suffix: String = "_runner.cpp"

  val microros_package_name_suffix: String = "_microros_pkg"
  val c_src_node_name_suffix: String = "_src.c"
  val c_src_node_header_name_suffix: String = "_src.h"
  val c_node_runner_name_suffix: String = "_runner.c"

  // This value will work for Python and C++ code
  val callback_group_type: String = "Reentrant"
  val callback_group_name: String = "cb_group_"
  val subscription_options_name: String = "subscription_options_"
  // Mutex is used for thread locking in C++
  // Strict mode uses two locks because the single `mutex_` it replaces was doing two unrelated
  // jobs: guarding the port queues, and (by being held for the whole dispatch lambda) serialising
  // dispatches.  Collapsing them forced the lock to be held across the user's entry point, so any
  // put_<port> or get_<port> from user code would deadlock on a non-recursive mutex.
  val state_mutex_name: String = "state_mutex_"
  val dispatch_mutex_name: String = "dispatch_mutex_"
  // Lax C++ nodes: guards the <port>_msg_holder pointers, which a subscription handler and
  // init_<port> store and get_<port> reads, possibly on different executor threads (the callback
  // group is Reentrant).  It protects the pointer, not the message it points to.  A lax periodic
  // node's event hand-over (timeTriggeredCaller taking a dispatch's events) holds it too.
  val holder_mutex_name: String = "holder_mutex_"
  val tick_running_name: String = "tickRunning_"
  val skipped_tick_log_name: String = "skippedTickLog_"
  val test_mutex_name: String = "test_mutex_"

  // Size of the shared MESSAGE_TO_STRING scratch buffer.  The bound has to appear in the extern
  // declaration too, not just the definition: the macro uses sizeof on it, and an unbounded
  // `extern char buf[]` is an incomplete type that sizeof cannot be applied to.
  val msgToStringBufName: String = "_MESSAGE_TO_STRING_buf"
  val msgToStringBufSize: Z = 512


  def genPyLaunchFileName(compNameS: String): String = {
    // create launch file name
    val nodeNameT: String = s"${compNameS}${py_launch_file_name_suffix}"
    return nodeNameT
  }

  def genXmlLaunchFileName(compNameS: String): String = {
    // create launch file name
    val nodeNameT: String = s"${compNameS}${xml_launch_file_name_suffix}"
    return nodeNameT
  }

  def genCppPackageName(packageNameS: String): String = {
    // create target package name
    val packageNameT: String = s"${packageNameS}${cpp_package_name_suffix}"
    return packageNameT
  }

  def genPyPackageName(packageNameS: String): String = {
    // create target package name
    val packageNameT: String = s"${packageNameS}${py_package_name_suffix}"
    return packageNameT
  }

  // The package holding a model's generated ROS 2 nodes, which is named for the node language.
  // The interfaces and bringup packages are not: they keep their C++-derived names whatever the
  // node language, so a model's message package does not change identity when its nodes do, and
  // the micro-ROS package, which imports the interfaces package by name, is unaffected
  // (doc/Ros2PythonNodes-design.md, design decision 1).  Anything that names one of these
  // packages goes through these three, never through a suffix on another package's name.
  def genNodePackageName(modelName: String, nodesLanguage: CodegenNodesCodeLanguage.Type): String = {
    nodesLanguage match {
      case CodegenNodesCodeLanguage.Python => return genPyPackageName(modelName)
      case CodegenNodesCodeLanguage.Cpp => return genCppPackageName(modelName)
    }
  }

  def genInterfacesPackageName(modelName: String): String = {
    return s"${genCppPackageName(modelName)}_interfaces"
  }

  def genBringupPackageName(modelName: String): String = {
    return s"${genCppPackageName(modelName)}_bringup"
  }

  // How diagnostics and docs name the client library of the generated ROS 2 nodes
  @strictpure def clientLibraryName(nodesLanguage: CodegenNodesCodeLanguage.Type): String =
    nodesLanguage match {
      case CodegenNodesCodeLanguage.Python => "rclpy"
      case CodegenNodesCodeLanguage.Cpp => "rclcpp"
    }

  def genCppNodeSourceName(compNameS: String): String = {
    // create node file name
    val nodeNameT: String = s"${compNameS}${cpp_src_node_name_suffix}"
    return nodeNameT
  }

  def genCppNodeSourceHeaderName(compNameS: String): String = {
    // create node header file name
    val nodeNameT: String = s"${compNameS}${cpp_src_node_header_name_suffix}"
    return nodeNameT
  }

  def genCppNodeRunnerName(compNameS: String): String = {
    // create runner file name
    val nodeNameT: String = s"${compNameS}${cpp_node_runner_name_suffix}"
    return nodeNameT
  }

  def genExecutableFileName(componentNameS: String): String = {
    // create target executable name
    val executableFileNameT: String = s"${componentNameS}${node_executable_filename_suffix}"
    return executableFileNameT
  }

  def genNodeName(component: AadlThread): String = {
    var name: ST = st""
    var i: Z = 1
    while (i < component.path.size) {
      name = st"${name}_${component.path.apply(i)}"
      i = i + 1
    }
    return ops.StringOps(name.render).substring(1, name.render.size)
  }

  def genPortName(port: AadlPort): String = {
    var name: ST = st""
    var i: Z = 1
    while (i < port.path.size) {
      name = st"${name}_${port.path.apply(i)}"
      i = i + 1
    }
    return ops.StringOps(name.render).substring(1, name.render.size)
  }

  def isEventPort(portType: String): B = {
    return ops.StringOps(portType).substring(portType.size - 7, portType.size) == "::Empty"
  }

  // Exactly Sporadic.  The strict C++, Python and micro-ROS generators use it as the opposite of
  // Periodic, which is sound only because RosLinter.checkHybridThreads rejects Hybrid threads there.
  // Code that can meet a Hybrid thread asks component.dispatchesOnArrival() or
  // component.hasPeriodicDispatch() instead.
  def isSporadic(component: AadlThread): B = {
    return component.dispatchProtocol == Dispatch_Protocol.Sporadic
  }

  def getPortNames(portNames: ISZ[ISZ[String]]): ISZ[String] = {
    var names: ISZ[String] = IS()
    for (portName <- portNames) {
      var name: ST = st""
      var i: Z = 1
      while (i < portName.size) {
        name = st"${name}_${portName.apply(i)}"
        i = i + 1
      }
      names = names :+ ops.StringOps(name.render).substring(1, name.render.size)
    }
    return names
  }

  // Returns the C++ type a port's messages are carried in.  For a generated type this is the
  // type in the model's interfaces package; for a platform-provided type it is the native ROS
  // type itself (e.g. "sensor_msgs::msg::Joy"), which is what makes generated nodes able to
  // exchange messages with preexisting ROS nodes.
  def genPortDatatype(port: AadlPort, packageName: String, datatypeMap: Map[AadlType, Ros2Datatype], reporter: Reporter): String = {
    val interfacesPackageName: String = s"${packageName}_interfaces"

    def resolve(aadlType: AadlType): String = {
      datatypeMap.get(aadlType) match {
        case Some(dtype) => return dtype.cppType(interfacesPackageName)
        case _ =>
          reporter.error(None(), toolName, s"Port ${port.identifier}: datatype unknown, setting datatype to Empty")
          return s"${interfacesPackageName}::msg::Empty"
      }
    }

    val s: String = port match {
      case dp: AadlDataPort => resolve(dp.aadlType)
      case edp: AadlEventDataPort => resolve(edp.aadlType)
      case _ => s"${interfacesPackageName}::msg::Empty"
    }
    return s
  }

  // The ports codegen emits data-plane code for.  Infrastructure-realized ports (an out `rosout`,
  // whose publisher is created and driven by rcl logging rather than by application code) are
  // excluded: no publisher, no put_ API, no queue, and no executor handle is generated for them.
  @strictpure def generatedPorts(component: AadlThread): ISZ[AadlPort] =
    ISZOps(component.getPorts()).filter(p => !RosUtil.isInfrastructureRealized(p))

  // Event and event data in ports on a PERIODIC node.
  //
  // On a sporadic node an arrival dispatches the port's handler directly, so nothing is buffered.
  // A periodic node runs on its timer instead, so an arrival has to wait for the next dispatch:
  // each such port records that one is waiting, and receiveInputs consumes it at the top of the
  // next dispatch.  Only the AADL default Queue_Size of 1 is realized -- RosLinter rejects any
  // larger declaration -- so a second arrival replaces the first rather than queueing behind it.
  // Data ports are excluded: they latch a single newest value, which is their semantics, not a
  // queue.
  def microRosQueuedInPorts(component: AadlThread): ISZ[AadlPort] = {
    return if (isSporadic(component)) IS()
    else ISZOps(ISZOps(generatedPorts(component)).filter(p => p.direction == Direction.In))
      .filter(p => !p.isInstanceOf[AadlDataPort])
  }

  // Arguments to the rclcpp Node base constructor.  The two-argument (name, namespace) form is
  // used only when the model assigns a namespace, so unnamespaced nodes keep the plain form.
  // The name and the rclcpp::NodeOptions come from a scoped hamr::ConstructionGuard when one is active (a test
  // giving each node a unique name and its own context), otherwise the model's name and default options,
  // as before (hamr_ros2_support.hpp).
  def genCppNodeCtorArgs(component: AadlThread): ST = {
    val nodeName = genNodeName(component)
    RosUtil.getRosNamespace(component) match {
      case string"" => return st"""hamr::ConstructionGuard::nodeName("${nodeName}"), hamr::ConstructionGuard::nodeOptions()"""
      case ns => return st"""hamr::ConstructionGuard::nodeName("${nodeName}"), "${ns}", hamr::ConstructionGuard::nodeOptions()"""
    }
  }

  // Topic bindings for every port, resolved once per run: port path -> the topics that port's
  // publishers/subscriptions bind to (one per edge for a fan-out out port, otherwise one).
  // Populated by resolveTopicBindings; a port absent from the map keeps the path-derived default.
  var topicBindings: Map[ISZ[String], ISZ[String]] = Map.empty

  // The GUMBO state variables of the nodes that get them as members (strict C++: milestone 3 of
  // doc/CppPythonTestingAndMonitoring-design.md, M3-d), by thread path; set by Ros2Codegen.run each run.
  var stateVariables: Map[ISZ[String], ISZ[RosUtil.StateVar]] = Map.empty

  // A node's state variables with their C++ types (the messages a port of the type carries)
  def stateVarDecls(component: AadlThread, packageName: String, datatypeMap: Map[AadlType, Ros2Datatype],
                    reporter: Reporter): ISZ[(String, String)] = {
    val interfacesPackageName: String = s"${packageName}_interfaces"
    var r = ISZ[(String, String)]()
    for (sv <- stateVariables.get(component.path).getOrElse(ISZ())) {
      val cppType: String = sv.aadlTypeOpt match {
        case Some(t) =>
          datatypeMap.get(t) match {
            case Some(dtype) => dtype.cppType(interfacesPackageName)
            case _ =>
              reporter.error(sv.posOpt, toolName, s"State variable ${sv.name}: its type ${t.name} has no message")
              s"${interfacesPackageName}::msg::Empty"
          }
        case _ => s"${interfacesPackageName}::msg::Empty"
      }
      r = r :+ ((sv.name, cppType))
    }
    return r
  }

  // The topics an in port subscribes to.  The platform pins the reserved `rosout` port to
  // /rosout; otherwise a resolved binding wins over the path-derived default.
  def subscriptionTopicNames(inPort: AadlPort, derived: ISZ[String]): ISZ[String] = {
    if (RosUtil.isRosoutPort(inPort)) {
      return ISZ(RosUtil.ROSOUT_TOPIC)
    }
    topicBindings.get(inPort.path.toISZ) match {
      case Some(topics) if topics.nonEmpty => return topics
      case _ => return derived
    }
  }

  // The topics an out port publishes to, one per edge (or one when explicitly named/unconnected).
  // A node has one publisher for each, so whatever declares, creates or uses them takes their number
  // from here and not from the number of connections; likewise for subscriptions.
  def publisherTopicNames(outPort: AadlPort, derived: ISZ[String]): ISZ[String] = {
    topicBindings.get(outPort.path.toISZ) match {
      case Some(topics) if topics.nonEmpty => return topics
      case _ => return derived
    }
  }

  // Checks the communication graph that topic *names* induce, which is what ROS actually wires up
  // -- ROS has no connections, its graph emerges from (topic, type) matching.  Where that graph
  // contradicts itself or the modeled one, say so at generation time rather than leaving it to
  // surface at runtime as endpoints that silently never talk.
  //
  // Ports are grouped by the fully-qualified topic they bind to, since a relative "joy" under
  // namespace uros_demo and an absolute "/uros_demo/joy" name the same topic.
  def validateTopicConsistency(threads: ISZ[AadlThread],
                               connectionMap: Map[ISZ[String], ISZ[ISZ[String]]],
                               invertTopicBinding: B,
                               datatypeMap: Map[AadlType, Ros2Datatype],
                               reporter: Reporter): Unit = {
    var portOf: Map[ISZ[String], AadlPort] = Map.empty
    var namespaceOf: Map[ISZ[String], String] = Map.empty
    for (thread <- threads;
         port <- generatedPorts(thread)) {
      portOf = portOf + (port.path.toISZ ~> port)
      namespaceOf = namespaceOf + (port.path.toISZ ~> RosUtil.getRosNamespace(thread))
    }

    // topic -> the ports bound to it
    var groups: Map[String, ISZ[ISZ[String]]] = Map.empty
    for (entry <- portOf.entries) {
      val portPath = entry._1
      val derived: ISZ[String] = ISZ(getPortNames(ISZ(portPath))(0))
      for (binding <- subscriptionTopicNames(entry._2, derived)) {
        val topic = RosUtil.absolutizeTopicName(binding, namespaceOf.get(portPath).get)
        val members: ISZ[ISZ[String]] = groups.get(topic) match {
          case Some(ms) => ms
          case _ => ISZ()
        }
        if (!ISZOps(members).contains(portPath)) {
          groups = groups + (topic ~> (members :+ portPath))
        }
      }
    }

    var modeled: Set[(ISZ[String], ISZ[String])] = Set.empty
    for (edge <- normalizedEdges(connectionMap, invertTopicBinding)) {
      modeled = modeled + edge
    }

    for (entry <- groups.entries) {
      val topic = entry._1
      val members = entry._2
      val ports: ISZ[AadlPort] = for (m <- members) yield portOf.get(m).get

      // 1. type disagreement -- ROS surfaces this only at runtime as incompatible endpoints
      var wireTypes: ISZ[String] = ISZ()
      for (p <- ports) {
        val wt = wireTypeOf(p, datatypeMap)
        if (!ISZOps(wireTypes).contains(wt)) {
          wireTypes = wireTypes :+ wt
        }
      }
      if (wireTypes.size > 1) {
        reporter.error(ports(0).posOpt, RosUtil.toolName,
          st"""Ports bound to topic '${topic}' disagree on message type: ${(wireTypes, ", ")}.
              |ROS matches endpoints by (topic, type), so these would never communicate.""".render)
      }

      val writers: ISZ[ISZ[String]] = ISZOps(members).filter(m => portOf.get(m).get.direction == Direction.Out)

      // 2. data-port fan-in -- several writers over a single logical value is nondeterministic
      // last-write-wins.  Event and event-data topics are multi-writer by design, so they are fine.
      if (writers.size > 1 && ISZOps(ports).exists(p => p.isInstanceOf[AadlDataPort])) {
        reporter.error(ports(0).posOpt, RosUtil.toolName,
          st"""Topic '${topic}' has ${writers.size} writers with data port semantics:
              |${(for (w <- writers) yield st"  ${(w, ".")}", "\n")}
              |A data port holds one logical value, so multiple writers make its value
              |nondeterministic (last write wins).""".render)
      }

      // 3. informational: the effective graph exceeding the intended one is legitimate (that is
      // how generated nodes join stock ones), so report the derived edges rather than flagging
      for (w <- writers;
           r <- members if portOf.get(r).get.direction == Direction.In && !modeled.contains((w, r))) {
        reporter.info(portOf.get(w).get.posOpt, RosUtil.toolName,
          st"""Topic '${topic}' induces a connection not declared in the model:
              |${(w, ".")} -> ${(r, ".")}.  Declaring it would let the static checks and
              |contract composition see this edge.""".render)
      }
    }
  }

  // connectionMap is keyed by the anchor end, which invertTopicBinding flips; normalize to
  // (out port path, in port path) pairs so callers do not have to care which way it is keyed
  def normalizedEdges(connectionMap: Map[ISZ[String], ISZ[ISZ[String]]],
                      invertTopicBinding: B): ISZ[(ISZ[String], ISZ[String])] = {
    var edges: ISZ[(ISZ[String], ISZ[String])] = ISZ()
    for (entry <- connectionMap.entries;
         peer <- entry._2) {
      edges = edges :+ (if (invertTopicBinding) (peer, entry._1) else (entry._1, peer))
    }
    return edges
  }

  // The C type rosidl generates for a sequence of this element type, or None() when codegen has
  // no name for it (a nested message or an enum, which needs its own struct rather than a scalar
  // backing array).
  def cSequenceElementType(baseType: AadlType): Option[String] = {
    baseType.name match {
      case "Base_Types::Boolean" => return Some("bool")
      case "Base_Types::Character" => return Some("signed char")
      case "Base_Types::Integer_8" => return Some("int8_t")
      case "Base_Types::Integer_16" => return Some("int16_t")
      case "Base_Types::Integer_32" => return Some("int32_t")
      case "Base_Types::Integer_64" => return Some("int64_t")
      case "Base_Types::Integer" => return Some("int64_t")
      case "Base_Types::Unsigned_8" => return Some("uint8_t")
      case "Base_Types::Unsigned_16" => return Some("uint16_t")
      case "Base_Types::Unsigned_32" => return Some("uint32_t")
      case "Base_Types::Unsigned_64" => return Some("uint64_t")
      case "Base_Types::Float_32" => return Some("float")
      case "Base_Types::Float" => return Some("double")
      case "Base_Types::Float_64" => return Some("double")
      case _ => return None()
    }
  }

  // The mirror's bounded array fields of a message type, as (field name, C element type,
  // capacity).  These are the numbers micro-ROS needs: the mirror's size projection ("the model
  // assumes at most 8 axes") and the receive buffer's capacity must be the same value, or
  // contracts touching the tail elements are vacuous.
  //
  // Only top-level fields are walked.  Nested messages would need their own storage, and an
  // opaque mirror has no fields to derive anything from -- both are reported by
  // validateMicroRosCapacities rather than guessed at.
  def mirrorSequenceFields(aadlType: AadlType): ISZ[(String, String, Z)] = {
    var fields: ISZ[(String, String, Z)] = ISZ()
    aadlType match {
      case r: RecordType =>
        for (entry <- r.fields.entries) {
          entry._2 match {
            case a: ArrayType if a.dimensions.size == 1 && a.dimensions(0) > 0 =>
              cSequenceElementType(a.baseType) match {
                case Some(cType) => fields = fields :+ ((entry._1, cType, a.dimensions(0)))
                case _ =>
              }
            case _ =>
          }
        }
      case _ =>
    }
    return fields
  }

  // The type a port's messages appear as on the wire.  Comparing these rather than AadlTypes is
  // what matters for topic compatibility: distinct model types can map onto the same ROS message.
  def wireTypeOf(port: AadlPort, datatypeMap: Map[AadlType, Ros2Datatype]): String = {
    portAadlTypeOpt(port) match {
      case Some(aadlType) =>
        datatypeMap.get(aadlType) match {
          case Some(dtype) =>
            dtype.nativePackageOpt match {
              case Some(nativePackage) => return s"${nativePackage}/msg/${dtype.name}"
              case _ => return dtype.name
            }
          case _ => return aadlType.name
        }
      // event ports carry no payload; they all ride the generated Empty message
      case _ => return "<event>"
    }
  }

  // Resolves every port's topic bindings from the model, replacing the path-derived default
  // wherever Ros_Topic_Name is modeled.
  //
  // A topic is a property of the *edge*, not of one port: an explicit name on either endpoint
  // governs both ends, so a connected peer that declares nothing still follows its partner rather
  // than falling back to its own path-derived name (which would silently sever the edge).  The
  // declaring end keeps its literal string -- rcl expands a relative name against that node's own
  // namespace -- while the peer is bound to the resolved absolute form, since the same relative
  // string under the peer's namespace would name a different topic.
  def resolveTopicBindings(threads: ISZ[AadlThread],
                           connectionMap: Map[ISZ[String], ISZ[ISZ[String]]],
                           invertTopicBinding: B,
                           reporter: Reporter): Map[ISZ[String], ISZ[String]] = {
    var portOf: Map[ISZ[String], AadlPort] = Map.empty
    var namespaceOf: Map[ISZ[String], String] = Map.empty
    for (thread <- threads;
         port <- thread.getPorts()) {
      portOf = portOf + (port.path.toISZ ~> port)
      namespaceOf = namespaceOf + (port.path.toISZ ~> RosUtil.getRosNamespace(thread))
    }

    val edges = normalizedEdges(connectionMap, invertTopicBinding)

    var bindings: Map[ISZ[String], ISZ[String]] = Map.empty

    def bind(portPath: ISZ[String], topic: String): Unit = {
      val existing: ISZ[String] = bindings.get(portPath) match {
        case Some(ts) => ts
        case _ => ISZ()
      }
      if (!ISZOps(existing).contains(topic)) {
        bindings = bindings + (portPath ~> (existing :+ topic))
      }
    }

    var connected: Set[ISZ[String]] = Set.empty

    for (edge <- edges) {
      val (outPath, inPath) = edge
      connected = connected + outPath + inPath

      val explicitOut: Option[String] = portOf.get(outPath) match {
        case Some(p) => RosUtil.getExplicitTopicName(p)
        case _ => None()
      }
      val explicitIn: Option[String] = portOf.get(inPath) match {
        case Some(p) => RosUtil.getExplicitTopicName(p)
        case _ => None()
      }

      (explicitOut, explicitIn) match {
        case (Some(outName), Some(inName)) =>
          // the model asserts these ports communicate and simultaneously configures them not to
          if (RosUtil.absolutizeTopicName(outName, namespaceOf.get(outPath).get) !=
              RosUtil.absolutizeTopicName(inName, namespaceOf.get(inPath).get)) {
            val posOpt: Option[Position] = portOf.get(outPath) match {
              case Some(p) => p.posOpt
              case _ => None()
            }
            reporter.error(posOpt, RosUtil.toolName,
              st"""Connected ports declare different topic names (${Hamr_Ros_Properties.HAMR_ROS__Ros_Topic_Name}, or ${HamrProperties.HAMR__NATIVE_NAME} on a platform-provided port),
                  |so the model both asserts they communicate and configures them not to:
                  |  ${(outPath, ".")} publishes to '${outName}'
                  |  ${(inPath, ".")} subscribes to '${inName}'""".render)
          }
          bind(outPath, outName)
          bind(inPath, inName)
        case (Some(outName), _) =>
          bind(outPath, outName)
          bind(inPath, RosUtil.absolutizeTopicName(outName, namespaceOf.get(outPath).get))
        case (_, Some(inName)) =>
          bind(inPath, inName)
          bind(outPath, RosUtil.absolutizeTopicName(inName, namespaceOf.get(inPath).get))
        case _ =>
          // no explicit name anywhere on the edge: today's path-derived default, which already
          // unifies the edge by anchoring on one end
          val defaultTopic: String =
            if (invertTopicBinding) getPortNames(ISZ(outPath))(0) else getPortNames(ISZ(inPath))(0)
          bind(outPath, defaultTopic)
          bind(inPath, defaultTopic)
      }
    }

    // unconnected ports still get a topic -- that is what lets non-generated components join
    for (thread <- threads;
         port <- thread.getPorts() if !connected.contains(port.path.toISZ)) {
      RosUtil.getExplicitTopicName(port) match {
        case Some(name) => bind(port.path.toISZ, name)
        case _ =>
      }
    }

    return bindings
  }

  // The payload type carried by the given port, or None() for ports that carry no data
  @strictpure def portAadlTypeOpt(port: AadlPort): Option[AadlType] =
    port match {
      case dp: AadlDataPort => Some(dp.aadlType)
      case edp: AadlEventDataPort => Some(edp.aadlType)
      case _ => None()
    }

  // True when the port's payload is a platform-provided type.  Codegen generates no
  // MESSAGE_TO_STRING printer for such a payload (the model's mirror fields are projections
  // rather than the native type's layout), so generated example code must not try to render it.
  @strictpure def isPlatformProvidedPayload(port: AadlPort): B =
    portAadlTypeOpt(port) match {
      case Some(aadlType) => RosUtil.isPlatformProvided(aadlType)
      case _ => F
    }

  // A handler for an in rosout port must not log through the ROS logger.  An rclcpp node
  // publishes its own log records to /rosout by default, and this node is subscribed to
  // /rosout -- so a log call here feeds the handler its own output.  It is self-sustaining
  // rather than merely noisy: measured at ~9000 records/sec from a 10 records/sec producer,
  // bounded only by CPU.  The skeleton therefore explains itself instead of demonstrating it.
  @strictpure def genRosoutHandlerNote: ST =
    st"""// Deliberately does not log.  This node subscribes to /rosout, and a ROS node
        |// publishes its own log records there -- so logging here would feed this handler
        |// its own output and run away.  Write records to a file, a socket, or stdout;
        |// anything routed through the ROS logger comes back."""

  // The example "Received <port>" log line emitted into generated user code.  msgExpr is the
  // C++ expression holding the message; a platform-provided payload has no printer, so only
  // the port name is logged.
  @strictpure def genCppReceivedLog(port: AadlPort, msgExpr: String): ST =
    if (RosUtil.isRosoutPort(port)) genRosoutHandlerNote
    else if (isPlatformProvidedPayload(port)) st"""LOG_INFO("Received ${port.identifier}");"""
    else st"""LOG_INFO("Received ${port.identifier}: %s", MESSAGE_TO_STRING(${msgExpr}));"""

  // The micro-ROS counterpart of genCppReceivedLog.  Generated C user code logs the port name
  // only -- there is no _Generic printer for an in port's payload -- but the rosout guard is
  // the same, since a micro-ROS consumer subscribed to /rosout can feed itself just as readily.
  @strictpure def genCppReceivedLogC(port: AadlPort, portId: String): ST =
    if (RosUtil.isRosoutPort(port)) genRosoutHandlerNote
    else st"""LOG_INFO("Received ${portId}");"""

  // The example "Sent <port>" log line emitted into generated micro-ROS user code; as with
  // genCppReceivedLog, a platform-provided payload is logged by port name only.
  @strictpure def genCSentLog(port: AadlPort): ST =
    if (isPlatformProvidedPayload(port)) st"""LOG_INFO("Sent ${port.identifier}");"""
    else st"""LOG_INFO("Sent ${port.identifier}: %s", MESSAGE_TO_STRING(&${port.identifier}));"""

  // The native ROS packages that the given threads' ports depend on -- i.e. the packages
  // supplying their platform-provided payload types.  These become build/runtime dependencies
  // of the generated node packages, so the walk follows generated code: an infrastructure-
  // realized port contributes nothing, since no generated code names its payload type.
  // The packages of the platform-provided types the nodes' ports carry, and their GUMBO state variables have
  // (strict C++: stateVariables)
  def getNativePackages(threadComponents: ISZ[AadlThread], datatypeMap: Map[AadlType, Ros2Datatype]): ISZ[String] = {
    var packages: ISZ[String] = IS()
    for (comp <- threadComponents;
         port <- generatedPorts(comp)) {
      portAadlTypeOpt(port) match {
        case Some(aadlType) =>
          datatypeMap.get(aadlType) match {
            case Some(dtype) =>
              dtype.nativePackageOpt match {
                case Some(nativePackage) =>
                  if (!ISZOps(packages).contains(nativePackage)) {
                    packages = packages :+ nativePackage
                  }
                case _ =>
              }
            case _ =>
          }
        case _ =>
      }
    }
    for (comp <- threadComponents; sv <- stateVariables.get(comp.path).getOrElse(ISZ())) {
      sv.aadlTypeOpt match {
        case Some(t) =>
          datatypeMap.get(t) match {
            case Some(dtype) =>
              dtype.nativePackageOpt match {
                case Some(nativePackage) =>
                  if (!ISZOps(packages).contains(nativePackage)) {
                    packages = packages :+ nativePackage
                  }
                case _ =>
              }
            case _ =>
          }
        case _ =>
      }
    }
    return packages
  }

  def formatDatatypeForInclude(datatype: String): String = {
    var prefix = ops.StringOps(datatype).substring(0, ops.StringOps(datatype).lastIndexOf(':') + 1)
    prefix = ops.StringOps(prefix).replaceAllLiterally("::", "/")
    var msg = ops.StringOps(datatype).substring(ops.StringOps(datatype).lastIndexOf(':') + 1, datatype.size)

    var char: C = 'A'
    while (char <= 'Z') {
      var index = ops.StringOps(msg).indexOf(char)
      while (index != -1) {
        msg = s"${ops.StringOps(msg).substring(0, index)}_${char + '\u0020'}${ops.StringOps(msg).substring(index + 1, msg.size)}"
        index = ops.StringOps(msg).indexOf(char)
      }
      char = char + '\u0001'
    }

    if (ops.StringOps(msg).startsWith("_")) {
      msg = ops.StringOps(msg).substring(1, msg.size)
    }

    msg = ops.StringOps(msg).replaceAllLiterally("__", "_")

    return s"${prefix}${msg}"
  }

  def seqToString(seq: ISZ[String], separator: String): String = {
    var str = ""
    for (s <- seq) {
      str = s"$str$s$separator"
    }
    str = ops.StringOps(str).substring(0, str.size - 1)
    return str
  }

  //================================================
  //  Setup files for node source package (C++)
  //    Example: https://github.com/santoslab/ros-examples/blob/main/tempControlcpp_ws/src/tc_cpp_pkg/CMakeLists.txt
  //             https://github.com/santoslab/ros-examples/blob/main/tempControlcpp_ws/src/tc_cpp_pkg/package.xml
  //================================================

  // A node's targets: its library <node>_lib with everything but main (the base, the regenerated
  // constructor and the user code; position-independent, so it can also go into a shared object, and
  // carrying the package's include directory), and its executable with only the runner's main.  The
  // preserved block comes before the targets, so it cannot name them directly: it sets
  // <node>_EXTRA_SOURCES and <node>_EXTRA_LIBRARIES, which go into the library.  Tests link the library: the
  // generated test block (genCppCMakeListsNodeTest) builds test/<node>_test.cpp as the target <node>_test.
  def genCppCMakeListsEntryPointDecl(modelName: String, componentName: String, hasEnumConverter: B,
                                     nativePackages: ISZ[String]): ST = {
    val node_executable_file_nameT = genExecutableFileName(componentName)
    val lib = s"${componentName}_lib"

    val librarySources: ISZ[String] = ISZ(
      s"src/base_code/${componentName}_base_src.cpp",
      s"src/base_code/${componentName}_ctor.cpp",
      s"src/user_code/${componentName}_src.cpp")

    val packages: ISZ[String] = ISZ[String](s"${genCppPackageName(modelName)}_interfaces") ++ nativePackages
    val enumLink: ISZ[ST] =
      if (hasEnumConverter) ISZ(st"target_link_libraries(${lib} ${genCppPackageName(modelName)}_enum_converter)") else ISZ()

    val lines: ISZ[ST] = ISZ(
      st"add_library(${lib} STATIC ${(librarySources, " ")})",
      st"set_target_properties(${lib} PROPERTIES POSITION_INDEPENDENT_CODE ON)",
      st"ament_target_dependencies(${lib} rclcpp ${(packages, " ")})",
      st"target_include_directories(${lib} PUBLIC include)") ++ enumLink ++ ISZ(
      st"""if(DEFINED ${componentName}_EXTRA_SOURCES)
          |    target_sources(${lib} PRIVATE $${${componentName}_EXTRA_SOURCES})
          |endif()""",
      st"""if(DEFINED ${componentName}_EXTRA_LIBRARIES)
          |    target_link_libraries(${lib} $${${componentName}_EXTRA_LIBRARIES})
          |endif()""",
      st"add_executable(${node_executable_file_nameT} src/base_code/${componentName}_runner.cpp)",
      st"target_link_libraries(${node_executable_file_nameT} ${lib})",
      st"ament_target_dependencies(${node_executable_file_nameT} rclcpp ${(packages, " ")})")
    return st"${(lines, "\n")}"
  }

  // A node's test target, built when test/<node>_test.cpp is among HAMR_NODE_TESTS, the test directory's files,
  // which genCppCMakeListsFile globs with CONFIGURE_DEPENDS so that adding or deleting a test reconfigures
  // (packages: the interfaces package and the native message packages)
  @strictpure def genCppCMakeListsNodeTest(componentName: String, packages: ISZ[String]): ST =
    st"""if("$${CMAKE_CURRENT_SOURCE_DIR}/test/${componentName}_test.cpp" IN_LIST HAMR_NODE_TESTS)
        |    ament_add_ros_isolated_gtest(${componentName}_test test/${componentName}_test.cpp)
        |    target_link_libraries(${componentName}_test ${componentName}_lib)
        |    ament_target_dependencies(${componentName}_test rclcpp ${(packages, " ")})
        |    if(DEFINED ${componentName}_TEST_LIBRARIES)
        |        target_link_libraries(${componentName}_test $${${componentName}_TEST_LIBRARIES})
        |    endif()
        |endif()"""

  //  Setup file for node source package
  //    Example: https://github.com/santoslab/ros-examples/blob/main/tempControlcpp_ws/src/tc_cpp_pkg/CMakeLists.txt
  def genCppCMakeListsFile(modelName: String, threadComponents: ISZ[AadlThread], hasEnumConverter: B,
                           nativePackages: ISZ[String], gumbox: Ros2GumboxC.Pkg): (ISZ[String], ST, B, ISZ[Marker]) = {
    val top_level_package_nameT: String = genCppPackageName(modelName)
    val fileName: String = "CMakeLists.txt"

    // build entry point declarations
    var entry_point_decls: ISZ[ST] = IS()
    var entry_point_executables: ISZ[String] = IS()
    var node_tests: ISZ[ST] = IS()
    for (comp <- threadComponents) {
      node_tests = node_tests :+ genCppCMakeListsNodeTest(genNodeName(comp),
        ISZ[String](s"${top_level_package_nameT}_interfaces") ++ nativePackages)
      entry_point_decls =
        entry_point_decls :+ genCppCMakeListsEntryPointDecl(modelName, genNodeName(comp), hasEnumConverter, nativePackages)
      entry_point_executables =
        entry_point_executables :+ genExecutableFileName(genNodeName(comp))
    }

    val packages: ISZ[String] = ISZ[String](s"${top_level_package_nameT}_interfaces") ++ nativePackages
    val pkgRequirements: ISZ[ST] = genCMakeListsPkgRequirements(packages)

    val marker = BlockMarker(
      id = "Additions within these tags will be preserved when re-running Codegen",
      beginPrefix = "#",
      optBeginSuffix = None(),
      endPrefix = "#",
      optEndSuffix = None())

    // (No further marker block: regenerating a workspace whose file lacks a new marker is an error, so an
    // existing workspace could not be regenerated.  A user's tests and a node's extra sources and libraries
    // go in the preserved block; genCppCMakeListsEntryPointDecl says how they reach the node's targets.)

    val gumboxBlock: Option[ST] =
      if (gumbox.isEmpty) None()
      else Some(Ros2GumboxC.cmakeBlock(top_level_package_nameT, gumbox, packages))

    val enumConverterLib: Option[ST] =
      if (hasEnumConverter) Some(
        st"""add_library(${top_level_package_nameT}_enum_converter STATIC src/base_code/enum_converter.cpp)
            |set_target_properties(${top_level_package_nameT}_enum_converter PROPERTIES POSITION_INDEPENDENT_CODE ON)
            |ament_target_dependencies(${top_level_package_nameT}_enum_converter rclcpp ${(packages, " ")})
            |
            |""")
      else None()

    // The package exports its compile commands by default (Makefile and Ninja generators), which
    // editors (the VS Code C/C++ extension, clangd) read for include paths: the interfaces package's
    // generated message headers are only on the compiler's include path, under install/.  colcon
    // also merges the packages' files into build/compile_commands.json.  On a fresh build tree,
    // project() creates the CMAKE_EXPORT_COMPILE_COMMANDS cache entry, empty unless the environment
    // variable of that name seeds it, so a non-FORCE cache default would never apply.  The guard
    // instead sets the variable only while its value is empty, so an explicit ON or OFF (-D, a
    // colcon mixin, a toolchain, or the environment variable on a fresh tree) still wins.
    val setupFileBody =
      st"""cmake_minimum_required(VERSION 3.8)
          |project(${top_level_package_nameT})
          |
          |${CommentTemplate.invertedMarkerComment_hash}
          |
          |# Export compile commands (build/${top_level_package_nameT}/compile_commands.json with colcon's default
          |# layout) for editors' include paths, unless the build sets CMAKE_EXPORT_COMPILE_COMMANDS itself
          |if("$${CMAKE_EXPORT_COMPILE_COMMANDS}" STREQUAL "")
          |    set(CMAKE_EXPORT_COMPILE_COMMANDS ON)
          |endif()
          |
          |if(CMAKE_COMPILER_IS_GNUCXX OR CMAKE_CXX_COMPILER_ID MATCHES "Clang")
          |    add_compile_options(-Wall -Wextra -Wpedantic)
          |endif()
          |
          |find_package(ament_cmake REQUIRED)
          |find_package(rclcpp REQUIRED)
          |${(pkgRequirements, "\n")}
          |
          |${marker.beginMarker}
          |
          |${marker.endMarker}
          |
          |include_directories(include)
          |
          |${enumConverterLib}${(entry_point_decls, "\n\n")}
          |
          |install(TARGETS
          |    ${(entry_point_executables, "\n")}
          |    DESTINATION lib/$${PROJECT_NAME}
          |)
          |
          |if(BUILD_TESTING)
          |    find_package(ament_cmake_gtest REQUIRED)
          |    find_package(ament_cmake_ros REQUIRED)
          |    # A node's test, test/<node>_test.cpp, is built when the file exists (adding or deleting one
          |    # reconfigures): a gtest run in an isolated ROS domain (an inherited ROS_DOMAIN_ID turns the isolation
          |    # off) that links the node's library and includes its test API,
          |    # ${top_level_package_nameT}/test/<node>_test_api.hpp.  Define no <node>_test target yourself.
          |    # <node>_TEST_LIBRARIES, set in the preserved block above, adds libraries (another node's, for a test of
          |    # two node types).
          |    file(GLOB HAMR_NODE_TESTS CONFIGURE_DEPENDS "$${CMAKE_CURRENT_SOURCE_DIR}/test/*_test.cpp")
          |    ${(node_tests, "\n")}
          |    $gumboxBlock
          |endif()
          |
          |ament_package()
        """

    val filePath: ISZ[String] = IS("src", top_level_package_nameT, fileName)

    return (filePath, setupFileBody, T, IS(marker))
  }

  //  Setup file for node source package
  //    Example: https://github.com/santoslab/ros-examples/blob/main/tempControlcpp_ws/src/tc_cpp_pkg/package.xml
  def genCppPackageFile(modelName: String, nativePackages: ISZ[String]): (ISZ[String], ST, B, ISZ[Marker]) = {
    val top_level_package_nameT: String = genCppPackageName(modelName)
    val fileName: String = "package.xml"

    val marker = BlockMarker(
      id = "Additions within these tags will be preserved when re-running Codegen",
      beginPrefix = "<!--",
      optBeginSuffix = Some("-->"),
      endPrefix = "<!--",
      optEndSuffix = Some("-->")
    )

    val packages: ISZ[String] = ISZ[String](s"${top_level_package_nameT}_interfaces") ++ nativePackages
    val pkgDependencies: ISZ[ST] = genPackageFilePkgDependencies(packages)

    val setupFileBody =
      st"""<?xml version="1.0"?>
          |<?xml-model href="http://download.ros.org/schema/package_format3.xsd" schematypens="http://www.w3.org/2001/XMLSchema"?>
          |
          |${CommentTemplate.invertedMarkerComment_xml}
          |
          |<package format="3">
          |    <name>${top_level_package_nameT}</name>
          |    <version>0.0.0</version>
          |    <description>TODO: Package description</description>
          |    <maintainer email="sireum@todo.todo">sireum</maintainer>
          |    <license>TODO: License declaration</license>
          |
          |    <buildtool_depend>ament_cmake</buildtool_depend>
          |
          |    <depend>rclcpp</depend>
          |    ${(pkgDependencies, "\n")}
          |
          |    ${marker.beginMarker}
          |
          |    ${marker.endMarker}
          |
          |    <test_depend>ament_lint_auto</test_depend>
          |    <test_depend>ament_lint_common</test_depend>
          |    <test_depend>ament_cmake_ros</test_depend>
          |    <test_depend>ament_cmake_gtest</test_depend>
          |
          |    <export>
          |        <build_type>ament_cmake</build_type>
          |    </export>
          |</package>
        """

    val filePath: ISZ[String] = IS("src", top_level_package_nameT, fileName)

    return (filePath, setupFileBody, T, IS(marker))
  }


  //================================================
  //  L a u n c h  File Setup Files
  //================================================

  def genLaunchCMakeListsFile(modelName: String): (ISZ[String], ST, B, ISZ[Marker]) = {
    val bringupPkgName: String = genBringupPackageName(modelName)
    val fileName: String = "CMakeLists.txt"

    val setupFileBody =
      st"""cmake_minimum_required(VERSION 3.8)
          |project(${bringupPkgName})
          |
          |${CommentTemplate.doNotEditComment_hash}
          |
          |if(CMAKE_COMPILER_IS_GNUCXX OR CMAKE_CXX_COMPILER_ID MATCHES "Clang")
          |    add_compile_options(-Wall -Wextra -Wpedantic)
          |endif()
          |
          |find_package(ament_cmake REQUIRED)
          |
          |install(DIRECTORY
          |    launch
          |    DESTINATION share/$${PROJECT_NAME}
          |)
          |
          |ament_package()
        """

    val filePath: ISZ[String] = IS("src", bringupPkgName, fileName)

    return (filePath, setupFileBody, T, IS())
  }

  // ros2PkgName is the package of the generated ROS 2 nodes the launch files start.  execDepends
  // are the ROS packages supplying platform-provided components, so that `rosdep install` pulls
  // the stock nodes the launch file starts -- the component-level analog of the
  // interfaces-package dependency for platform-provided types.
  def genLaunchPackageFile(modelName: String, ros2PkgName: String, execDepends: ISZ[String]): (ISZ[String], ST, B, ISZ[Marker]) = {
    val bringupPkgName: String = genBringupPackageName(modelName)
    val fileName: String = "package.xml"
    // One list rendered at the start of a line: interpolating a multi-line ST mid-line
    // would indent its continuation lines to that column rather than to the 4 spaces the
    // first entry sits at.
    val execDependEntries: ISZ[ST] =
      ISZ(st"<exec_depend>${ros2PkgName}</exec_depend>") ++
        (for (d <- execDepends) yield st"<exec_depend>${d}</exec_depend>")

    val marker = BlockMarker(
      id = "Additions within these tags will be preserved when re-running Codegen",
      beginPrefix = "<!--",
      optBeginSuffix = Some("-->"),
      endPrefix = "<!--",
      optEndSuffix = Some("-->")
    )
    val setupFileBody =
      st"""<?xml version="1.0"?>
          |<?xml-model href="http://download.ros.org/schema/package_format3.xsd" schematypens="http://www.w3.org/2001/XMLSchema"?>
          |
          |${CommentTemplate.invertedMarkerComment_xml}
          |
          |<package format="3">
          |    <name>${bringupPkgName}</name>
          |    <version>0.0.0</version>
          |    <description>TODO: Package description</description>
          |    <maintainer email="sireum@todo.todo">sireum</maintainer>
          |    <license>TODO: License declaration</license>
          |
          |    <buildtool_depend>ament_cmake</buildtool_depend>
          |
          |    ${(execDependEntries, "\n")}
          |
          |    ${marker.beginMarker}
          |
          |    ${marker.endMarker}
          |
          |    <test_depend>ament_lint_auto</test_depend>
          |    <test_depend>ament_lint_common</test_depend>
          |
          |    <export>
          |        <build_type>ament_cmake</build_type>
          |    </export>
          |</package>
        """

    val filePath: ISZ[String] = IS("src", bringupPkgName, fileName)

    return (filePath, setupFileBody, T, IS(marker))
  }


  //================================================
  //  L a u n c h  File (Python Format)
  //================================================

  // Example:
  //     tc_node = Node(           ## Example is "tc_node" python variable name
  //        package="tc_cpp_pkg",
  //        executable="tc_exe"
  //        )
  def genPyFormatLaunchNodeDeclName(componentNameS: String): String = {
    // create target launch node decl name
    val launch_node_decl_nameT: String = s"${componentNameS}${launch_node_decl_suffix}"
    return launch_node_decl_nameT
  }

  //================================================
  //  L a u n c h  File (XML Format)
  //================================================

  // Every node entry carries a preserved block for <param>, <remap> and the like.  A parameter
  // has to be a child of its <node>, so there is nowhere else it could go, and codegen cannot
  // know which nodes a project will parameterize -- so every node gets one.
  //
  // Deliberately not modeled: simple constant parameters could have been properties, but
  // launch-time dynamics (<arg> plus $(var ...) substitution) are launch-language features that
  // should not be shadowed in the model.  This is the node_options philosophy applied to the
  // launch layer.
  // "--" is illegal inside an XML comment, and a marker id is rendered into one at both ends.
  // Collapsing it here means a later edit to the prose cannot silently produce a launch file
  // that no XML parser will accept -- the failure would otherwise surface only at `ros2 launch`.
  @strictpure def xmlCommentSafe(text: String): String =
    ops.StringOps(text).replaceAllLiterally("--", "-")

  def launchNodeConfigMarker(thread: AadlThread): BlockMarker = {
    return BlockMarker(
      id = xmlCommentSafe(s"LAUNCH CONFIG ${genNodeName(thread)} -- additions within these tags will be preserved when re-running Codegen"),
      beginPrefix = "<!--",
      optBeginSuffix = Some("-->"),
      endPrefix = "<!--",
      optEndSuffix = Some("-->"))
  }

  // File-level block for <arg> declarations.  A <param> can reference $(var name) but cannot
  // introduce the argument, so parameterizing a launch file needs somewhere above the nodes too.
  val launchArgsMarker: BlockMarker = BlockMarker(
    id = xmlCommentSafe("LAUNCH ARGUMENTS - additions within these tags will be preserved when re-running Codegen"),
    beginPrefix = "<!--",
    optBeginSuffix = Some("-->"),
    endPrefix = "<!--",
    optEndSuffix = Some("-->"))

  def genXmlLaunchArgsBlock(): ST = {
    return (
      st"""${launchArgsMarker.beginMarker}
          |<!-- Declare launch arguments here, then reference them from a node's parameters, e.g.
          |         <arg name="log_file" default="uros-demo.txt"/>
          |     with, inside that node's config block:
          |         <param name="log_file_name" value="$$(var log_file)"/> -->
          |${launchArgsMarker.endMarker}""")
  }

  // Generate node launch code
  //   Example:
  //     <node pkg="tc_cpp_pkg" exec="tc_test_exe"></node>
  def genXmlFormatLaunchNodeDecl(top_level_package_nameT: String,
                                 thread: AadlThread): ST = {
    val node_executable_file_nameT = genExecutableFileName(genNodeName(thread))
    val marker = launchNodeConfigMarker(thread)
    val s =
      st"""
          |<node pkg="${top_level_package_nameT}" exec="${node_executable_file_nameT}"${genXmlLaunchNamespaceAttr(thread)}>
          |    ${marker.beginMarker}
          |    ${marker.endMarker}
          |</node>
        """
    return s
  }

  // A micro-ROS executable is built against rmw_microxrcedds and has to run under it.  Without
  // the pin the node loads the default RMW, whose C typesupport manages sequences dynamically:
  // it calls free() on the statically allocated receive buffers, so the process aborts with
  // "free(): invalid size" on the first message it receives -- with no diagnostic naming the
  // middleware as the cause.  `ros2 run` sets nothing, so the launch entry must.
  def genXmlFormatMicroRosLaunchNodeDecl(microrosPkgName: String, thread: AadlThread): ST = {
    val node_executable_file_nameT = genExecutableFileName(genNodeName(thread))
    val marker = launchNodeConfigMarker(thread)
    return (
      st"""
          |<node pkg="${microrosPkgName}" exec="${node_executable_file_nameT}"${genXmlLaunchNamespaceAttr(thread)}>
          |    <env name="RMW_IMPLEMENTATION" value="rmw_microxrcedds"/>
          |    ${marker.beginMarker}
          |    ${marker.endMarker}
          |</node>
        """)
  }

  @strictpure def genXmlLaunchNamespaceAttr(thread: AadlThread): String =
    RosUtil.getRosNamespace(thread) match {
      case string"" => ""
      case ns => s" namespace=\"${ns}\""
    }

  // The launch entry for a platform-provided component.  Nothing else is generated for it, so
  // every field is derived from the model: package/executable from the classifier (or
  // Native_Name), node name from the subcomponent usage name, namespace from Ros_Namespace, and
  // a topic-only remap rule for each port whose Native_Name and Ros_Topic_Name resolve to
  // different topics (RosUtil.platformProvidedRemaps).
  //
  // The generated rules come before the preserved block: rcl applies the first rule that
  // matches, so for a modeled native name the model wins over a hand-written <remap>, which is
  // what the topic bindings and consistency checks assume.
  //
  // The body carries a preserved block for parameters, further remappings and launch arguments.
  // Simple constant parameters could have been model properties, but launch-time dynamics
  // (DeclareLaunchArgument and substitutions) are launch-language features that should not be
  // shadowed in the model -- the node_options philosophy applied to the launch layer.
  def genXmlFormatPlatformProvidedNodeDecl(thread: AadlThread, reporter: Reporter): ST = {
    val nodeName = thread.identifier
    RosUtil.getNativeExecutable(thread, reporter) match {
      case Some((nativePackage, nativeExecutable)) =>
        val marker = launchNodeConfigMarker(thread)
        val rules = RosUtil.platformProvidedRemaps(thread)
        val remapLines: ISZ[ST] =
          if (rules.isEmpty) ISZ()
          else ISZ[ST](st"<!-- from the model (Native_Name -> Ros_Topic_Name); these take precedence over a remap of the same name below -->") ++
            (for (r <- rules) yield st"""<remap from="${RosUtil.TOPIC_REMAP_PREFIX}${r._1}" to="${r._2}"/>""")
        val body: ISZ[ST] = remapLines ++ ISZ[ST](st"${marker.beginMarker}", st"${marker.endMarker}")
        return (
          st"""
              |<!-- realized by `ros2 run ${nativePackage} ${nativeExecutable}` - no code is generated for it -->
              |<node pkg="${nativePackage}" exec="${nativeExecutable}" name="${nodeName}"${genXmlLaunchNamespaceAttr(thread)}>
              |    ${(body, "\n")}
              |</node>
            """)
      case _ => return st""
    }
  }

  // Generate system launch code (including a system launch file)
  //   Example:
  //     <include file="$(find-pkg-share gazebo_ros)/launch/gazebo.launch.py"/>
  def genXmlFormatLaunchSystemDecl(bringupPkgName: String,
                                   system: AadlSystem): ST = {
    val launchFileName: String = genXmlLaunchFileName(system.identifier)
    val s =
      st"""
          |<include file="$$(find-pkg-share ${bringupPkgName})/launch/${launchFileName}"/>
        """
    return s
  }

  // ros2PkgName is the package holding the generated ROS 2 nodes; bringupPkgName the package
  // holding the launch files themselves, which nested-system includes are resolved against.
  def genXmlFormatLaunchDecls(component: AadlComponent, ros2PkgName: String, bringupPkgName: String,
                             microrosPkgName: String, microRosThreadPaths: Set[ISZ[String]],
                             reporter: Reporter): (ISZ[ST], ISZ[ST], ISZ[Marker], ISZ[Marker]) = {
    var ros2Decls: ISZ[ST] = IS()
    var microRosDecls: ISZ[ST] = IS()
    var ros2Markers: ISZ[Marker] = IS()
    var microRosMarkers: ISZ[Marker] = IS()

    for (comp <- component.subComponents) {
      comp match {
        // a platform-provided component is a stock ROS 2 node, so it belongs with the ros2 half
        // regardless of what else the model contains
        case thread: AadlThread if RosUtil.isPlatformProvidedComponent(thread) =>
          ros2Decls = ros2Decls :+ genXmlFormatPlatformProvidedNodeDecl(thread, reporter)
          ros2Markers = ros2Markers :+ launchNodeConfigMarker(thread)
        case thread: AadlThread if microRosThreadPaths.contains(thread.path.toISZ) =>
          microRosDecls = microRosDecls :+ genXmlFormatMicroRosLaunchNodeDecl(microrosPkgName, thread)
          microRosMarkers = microRosMarkers :+ launchNodeConfigMarker(thread)
        case thread: AadlThread =>
          ros2Decls = ros2Decls :+ genXmlFormatLaunchNodeDecl(ros2PkgName, thread)
          ros2Markers = ros2Markers :+ launchNodeConfigMarker(thread)
        case system: AadlSystem =>
          ros2Decls = ros2Decls :+ genXmlFormatLaunchSystemDecl(bringupPkgName, system)
        case process: AadlProcess =>
          val (subRos2, subMicroRos, subRos2Markers, subMicroRosMarkers) = genXmlFormatLaunchDecls(process, ros2PkgName, bringupPkgName, microrosPkgName, microRosThreadPaths, reporter)
          ros2Decls = ros2Decls ++ subRos2
          microRosDecls = microRosDecls ++ subMicroRos
          ros2Markers = ros2Markers ++ subRos2Markers
          microRosMarkers = microRosMarkers ++ subMicroRosMarkers
        case _ =>
      }
    }

    return (ros2Decls, microRosDecls, ros2Markers, microRosMarkers)
  }

  // For example, see https://github.com/santoslab/ros-examples/blob/main/tempControl_ws/src/tc_bringup/launch/tc.launch.py
  // Creates a launch file for each system component in the model
  def genXmlFormatLaunchFiles(modelName: String, ros2PkgName: String, threadComponents: ISZ[AadlThread],
                              systemComponents: ISZ[AadlSystem],
                              microRosThreads: ISZ[AadlThread],
                              reporter: Reporter): ISZ[(ISZ[String], ST, B, ISZ[Marker])] = {
    val bringupPkgName: String = genBringupPackageName(modelName)
    val microrosPkgName: String = genMicroRosPackageName(modelName)

    var microRosThreadPaths: Set[ISZ[String]] = Set.empty
    for (t <- microRosThreads) {
      microRosThreadPaths = microRosThreadPaths + t.path.toISZ
    }

    var launchFiles: ISZ[(ISZ[String], ST, B, ISZ[Marker])] = IS()

    for (system <- systemComponents) {
      val fileName = genXmlLaunchFileName(system.identifier)
      val launchDir: ISZ[String] = IS("src", bringupPkgName, "launch")

      val (ros2Decls, microRosDecls, ros2NodeMarkers, microRosNodeMarkers) = genXmlFormatLaunchDecls(system, ros2PkgName, bringupPkgName, microrosPkgName, microRosThreadPaths, reporter)

      // Every launch file now carries preserved blocks -- per node for parameters, and one for
      // launch arguments -- so the header must say the file is regenerated except between
      // markers rather than wholly generated.
      val header: String = CommentTemplate.invertedMarkerComment_xml

      if (microRosDecls.isEmpty) {
        // no micro-ROS nodes: one launch file, nothing to separate
        val body: ST =
          st"""${header}
              |
              |<launch>
              |    ${genXmlLaunchArgsBlock()}
              |
              |    ${(ros2Decls, "\n")}
              |</launch>
          """
        launchFiles = launchFiles :+ (launchDir :+ fileName, body, T, ros2NodeMarkers :+ launchArgsMarker)
      } else {
        // A micro-ROS node runs on a microcontroller in a real deployment, where it is flashed
        // rather than launched by ROS, and the agent is infrastructure that must already be up.
        // Emitting one file for everything would bake in the host-simulation assumption and leave
        // no way to launch just the ROS 2 half once the micro-ROS node is on hardware.  So the
        // two halves are separate files and the top level includes both.
        val ros2FileName = genXmlLaunchFileName(s"${system.identifier}_ros2")
        val microRosFileName = genXmlLaunchFileName(s"${system.identifier}_microros")

        val ros2Body: ST =
          st"""${header}
              |
              |<launch>
              |    ${genXmlLaunchArgsBlock()}
              |
              |    ${(ros2Decls, "\n")}
              |</launch>
          """
        launchFiles = launchFiles :+ (launchDir :+ ros2FileName, ros2Body, T, ros2NodeMarkers :+ launchArgsMarker)

        val microRosBody: ST =
          st"""${header}
              |
              |<!-- The micro-ROS half of the system, valid for a host deployment only.  On an
              |     embedded target these nodes are flashed rather than launched, and the agent
              |     may run elsewhere; in that case launch ${ros2FileName} alone.
              |
              |     The agent's transport must agree with RMW_UXRCE_TRANSPORT and the
              |     RMW_UXRCE_DEFAULT_UDP_* settings in microros_apps/colcon.meta.  Those live in
              |     a preserved block there, so changing them does not update the line below. -->
              |
              |<launch>
              |    <!-- micro-ROS agent: bridges rmw_microxrcedds nodes to the ROS2 DDS world.
              |         Invoked through `ros2 run` because the binary lives in the package's lib
              |         directory rather than on PATH. -->
              |    <executable cmd="ros2 run micro_ros_agent micro_ros_agent udp4 --port 8888" output="screen"/>
              |
              |    ${genXmlLaunchArgsBlock()}
              |
              |    ${(microRosDecls, "\n")}
              |</launch>
          """
        launchFiles = launchFiles :+ (launchDir :+ microRosFileName, microRosBody, T, microRosNodeMarkers :+ launchArgsMarker)

        val topBody: ST =
          st"""${header}
              |
              |<!-- Brings up the whole system on a host.  Launch ${ros2FileName} on its own when
              |     the micro-ROS nodes run on hardware rather than on this machine. -->
              |
              |<launch>
              |    ${genXmlLaunchArgsBlock()}
              |
              |    <include file="$$(find-pkg-share ${bringupPkgName})/launch/${ros2FileName}"/>
              |    <include file="$$(find-pkg-share ${bringupPkgName})/launch/${microRosFileName}"/>
              |</launch>
          """
        launchFiles = launchFiles :+ (launchDir :+ fileName, topBody, T, IS(launchArgsMarker))
      }
    }

    return launchFiles
  }

  //================================================
  //  L a u n c h  File (Python Format)
  //================================================
  //
  // A feature-for-feature counterpart of the XML launch files above: same node set, same
  // namespaces, same deployment split, same preserved blocks.  Both formats are emitted for
  // every model -- they are alternative front ends over one topology, nothing consumes them
  // but `ros2 launch`, and a project picks whichever it prefers to hand-edit.
  //
  // The ids are taken verbatim from the XML markers so the two files carry identical marker
  // prose.  A Python comment has no terminator and no "--" hazard, so no collapsing is needed
  // on this side; xmlCommentSafe has already been applied to the shared id.

  def pyLaunchNodeConfigMarker(thread: AadlThread): BlockMarker = {
    return BlockMarker(
      id = launchNodeConfigMarker(thread).id,
      beginPrefix = "#",
      optBeginSuffix = None(),
      endPrefix = "#",
      optEndSuffix = None())
  }

  val pyLaunchArgsMarker: BlockMarker = BlockMarker(
    id = launchArgsMarker.id,
    beginPrefix = "#",
    optBeginSuffix = None(),
    endPrefix = "#",
    optEndSuffix = None())

  // File-level block above generate_launch_description, for imports and helper functions.  A
  // Python launch file is a module, so anything a project needs in scope -- an extra launch
  // action, a factory that wraps a Node, a constant -- has to be introduced at module level,
  // which is above every other preserved block in the file.
  val pyLaunchPreambleMarker: BlockMarker = BlockMarker(
    id = "LAUNCH PREAMBLE - additions within these tags will be preserved when re-running Codegen",
    beginPrefix = "#",
    optBeginSuffix = None(),
    endPrefix = "#",
    optEndSuffix = None())

  def genPyLaunchPreambleBlock(): ST = {
    return (
      st"""${pyLaunchPreambleMarker.beginMarker}
          |# Add imports and helper functions here, e.g.
          |#     from launch.actions import TimerAction
          |#
          |#     def delayed(action, seconds):
          |#         return TimerAction(period=float(seconds), actions=[action])
          |${pyLaunchPreambleMarker.endMarker}""")
  }

  // Per node, between its declaration and its add_action.  The config block inside Node(...) can
  // add keyword arguments; this one sits after the call has returned, so rebinding the variable
  // here replaces the generated declaration outright -- with a differently-constructed Node, a
  // wrapper such as the TimerAction above, or anything else the launch API accepts.  Python
  // takes the last binding, so the generated declaration above stays as the starting point.
  def pyLaunchOverrideMarker(thread: AadlThread): BlockMarker = {
    return BlockMarker(
      id = s"LAUNCH OVERRIDE ${genNodeName(thread)} - additions within these tags will be preserved when re-running Codegen",
      beginPrefix = "#",
      optBeginSuffix = None(),
      endPrefix = "#",
      optEndSuffix = None())
  }

  // Sits above the node declarations because a node's config block refers to the
  // LaunchConfiguration objects bound here.
  def genPyLaunchArgsBlock(): ST = {
    return (
      st"""${pyLaunchArgsMarker.beginMarker}
          |# Declare launch arguments here, e.g.
          |#     log_file = LaunchConfiguration("log_file")
          |#     ld.add_action(DeclareLaunchArgument("log_file", default_value="uros-demo.txt"))
          |# then reference them from a node's config block:
          |#     parameters=[{"log_file_name": log_file}],
          |${pyLaunchArgsMarker.endMarker}""")
  }

  // Only what a given file actually uses: an unused import is harmless but invites the reader to
  // wonder which action it belongs to.  DeclareLaunchArgument and LaunchConfiguration are the
  // exception -- they are always imported because the launch-arguments block tells the reader to
  // use them, and an import appearing only once the block is filled in would be a worse surprise.
  // One line per import, joined at the start of a line.  Assembling this from partial STs
  // interpolated mid-line would indent the continuation lines to the interpolation's column and
  // emit Python that does not parse -- the same hazard as the bringup package.xml exec_depend
  // list.
  def genPyLaunchImports(needsInclude: B, needsExecuteProcess: B, needsNode: B): ST = {
    var launchActions: ISZ[String] = ISZ("DeclareLaunchArgument")
    if (needsExecuteProcess) {
      launchActions = launchActions :+ "ExecuteProcess"
    }
    if (needsInclude) {
      launchActions = launchActions :+ "IncludeLaunchDescription"
    }

    var lines: ISZ[ST] = ISZ()
    if (needsInclude) {
      lines = lines :+ st"import os"
      lines = lines :+ st""
      lines = lines :+ st"from ament_index_python.packages import get_package_share_directory"
    }
    lines = lines :+ st"from launch import LaunchDescription"
    lines = lines :+ st"from launch.actions import ${(launchActions, ", ")}"
    if (needsInclude) {
      lines = lines :+ st"from launch.launch_description_sources import PythonLaunchDescriptionSource"
    }
    lines = lines :+ st"from launch.substitutions import LaunchConfiguration"
    if (needsNode) {
      lines = lines :+ st"from launch_ros.actions import Node"
    }
    return st"${(lines, "\n")}"
  }

  @strictpure def pyDeclsUse(decls: ISZ[ST], token: String): B =
    ISZOps(decls).exists(d => ops.StringOps(d.render).contains(token))

  // A node declaration plus the add_action that registers it, with a preserved block on each
  // side of the call.  The inner one sits inside Node(...) because that is where parameters=
  // and remappings= go; a trailing comma before the closing paren keeps it editable without
  // touching generated lines.  The outer one sits after the call, where the variable can be
  // rebound to something else entirely.
  //
  // Codegen therefore never emits parameters= or remappings= itself: a second one in the block
  // would be a repeated keyword argument, a SyntaxError.  The remap rules generated for a
  // platform-provided node use ros_arguments= instead (genPyFormatPlatformProvidedNodeDecl).
  def genPyLaunchNodeEntry(declName: String, args: ISZ[ST], thread: AadlThread, leadComment: ST): ST = {
    val configMarker = pyLaunchNodeConfigMarker(thread)
    val overrideMarker = pyLaunchOverrideMarker(thread)
    return (
      st"""${leadComment}${declName} = Node(
          |    ${(args, ",\n")},
          |    ${configMarker.beginMarker}
          |    ${configMarker.endMarker}
          |)
          |${overrideMarker.beginMarker}
          |# Rebind ${declName} here to replace the declaration above, e.g.
          |#     ${declName} = Node(package="...", executable="...")
          |${overrideMarker.endMarker}
          |ld.add_action(${declName})""")
  }

  def genPyFormatLaunchNodeDecl(top_level_package_nameT: String, thread: AadlThread): ST = {
    val declName = genPyFormatLaunchNodeDeclName(genNodeName(thread))
    val args: ISZ[ST] = ISZ(
      st"""package="${top_level_package_nameT}"""",
      st"""executable="${genExecutableFileName(genNodeName(thread))}"""") ++ genPyLaunchNamespaceArg(thread)
    return genPyLaunchNodeEntry(declName, args, thread, st"")
  }

  // additional_env is the Python counterpart of the XML <env> child; see
  // genXmlFormatMicroRosLaunchNodeDecl for why the RMW has to be pinned here.
  def genPyFormatMicroRosLaunchNodeDecl(microrosPkgName: String, thread: AadlThread): ST = {
    val declName = genPyFormatLaunchNodeDeclName(genNodeName(thread))
    val args: ISZ[ST] = ISZ(
      st"""package="${microrosPkgName}"""",
      st"""executable="${genExecutableFileName(genNodeName(thread))}"""") ++ genPyLaunchNamespaceArg(thread) ++
      ISZ(st"""additional_env={"RMW_IMPLEMENTATION": "rmw_microxrcedds"}""")
    return genPyLaunchNodeEntry(declName, args, thread, st"")
  }

  // The Python counterpart of genXmlFormatPlatformProvidedNodeDecl.  Its remap rules go in
  // ros_arguments= rather than remappings=, which stays free for the user's own rules in the
  // preserved block (see genPyLaunchNodeEntry).  launch_ros puts ros_arguments on the command
  // line before the rules it builds from name, namespace and remappings, so here too the model's
  // rules come first and win.
  def genPyFormatPlatformProvidedNodeDecl(thread: AadlThread, reporter: Reporter): ST = {
    RosUtil.getNativeExecutable(thread, reporter) match {
      case Some((nativePackage, nativeExecutable)) =>
        val declName = genPyFormatLaunchNodeDeclName(genNodeName(thread))
        val rules = RosUtil.platformProvidedRemaps(thread)
        val remapArgs: ISZ[ST] =
          if (rules.isEmpty) ISZ()
          else ISZ(
            st"""# from the model (Native_Name -> Ros_Topic_Name); these take precedence over remappings= below.
                |# Add your own rules with remappings= below, not a second ros_arguments=
                |ros_arguments=[${(for (r <- rules) yield st""""-r", "${RosUtil.TOPIC_REMAP_PREFIX}${r._1}:=${r._2}"""", ", ")}]""")
        val args: ISZ[ST] = ISZ(
          st"""package="${nativePackage}"""",
          st"""executable="${nativeExecutable}"""",
          st"""name="${thread.identifier}"""") ++ genPyLaunchNamespaceArg(thread) ++ remapArgs
        return genPyLaunchNodeEntry(declName, args, thread,
          st"""# realized by `ros2 run ${nativePackage} ${nativeExecutable}` - no code is generated for it
              |""")
      case _ => return st""
    }
  }

  @strictpure def genPyLaunchNamespaceArg(thread: AadlThread): ISZ[ST] =
    RosUtil.getRosNamespace(thread) match {
      case string"" => ISZ[ST]()
      case ns => ISZ(st"""namespace="${ns}"""")
    }

  def genPyLaunchInclude(bringupPkgName: String, launchFileName: String): ST = {
    return (
      st"""ld.add_action(IncludeLaunchDescription(
          |    PythonLaunchDescriptionSource(
          |        os.path.join(
          |            get_package_share_directory("${bringupPkgName}"),
          |            "launch",
          |            "${launchFileName}"))))""")
  }

  // ros2PkgName and bringupPkgName as for genXmlFormatLaunchDecls
  def genPyFormatLaunchDecls(component: AadlComponent, ros2PkgName: String, bringupPkgName: String,
                             microrosPkgName: String, microRosThreadPaths: Set[ISZ[String]],
                             reporter: Reporter): (ISZ[ST], ISZ[ST], ISZ[Marker], ISZ[Marker]) = {
    var ros2Decls: ISZ[ST] = IS()
    var microRosDecls: ISZ[ST] = IS()
    var ros2Markers: ISZ[Marker] = IS()
    var microRosMarkers: ISZ[Marker] = IS()

    for (comp <- component.subComponents) {
      comp match {
        case thread: AadlThread if RosUtil.isPlatformProvidedComponent(thread) =>
          ros2Decls = ros2Decls :+ genPyFormatPlatformProvidedNodeDecl(thread, reporter)
          ros2Markers = ros2Markers :+ pyLaunchNodeConfigMarker(thread) :+ pyLaunchOverrideMarker(thread)
        case thread: AadlThread if microRosThreadPaths.contains(thread.path.toISZ) =>
          microRosDecls = microRosDecls :+ genPyFormatMicroRosLaunchNodeDecl(microrosPkgName, thread)
          microRosMarkers = microRosMarkers :+ pyLaunchNodeConfigMarker(thread) :+ pyLaunchOverrideMarker(thread)
        case thread: AadlThread =>
          ros2Decls = ros2Decls :+ genPyFormatLaunchNodeDecl(ros2PkgName, thread)
          ros2Markers = ros2Markers :+ pyLaunchNodeConfigMarker(thread) :+ pyLaunchOverrideMarker(thread)
        case system: AadlSystem =>
          ros2Decls = ros2Decls :+ genPyLaunchInclude(bringupPkgName, genPyLaunchFileName(system.identifier))
        case process: AadlProcess =>
          val (subRos2, subMicroRos, subRos2Markers, subMicroRosMarkers) =
            genPyFormatLaunchDecls(process, ros2PkgName, bringupPkgName, microrosPkgName, microRosThreadPaths, reporter)
          ros2Decls = ros2Decls ++ subRos2
          microRosDecls = microRosDecls ++ subMicroRos
          ros2Markers = ros2Markers ++ subRos2Markers
          microRosMarkers = microRosMarkers ++ subMicroRosMarkers
        case _ =>
      }
    }

    return (ros2Decls, microRosDecls, ros2Markers, microRosMarkers)
  }

  def genPyFormatLaunchFiles(modelName: String, ros2PkgName: String, threadComponents: ISZ[AadlThread],
                             systemComponents: ISZ[AadlSystem],
                             microRosThreads: ISZ[AadlThread],
                             reporter: Reporter): ISZ[(ISZ[String], ST, B, ISZ[Marker])] = {
    val bringupPkgName: String = genBringupPackageName(modelName)
    val microrosPkgName: String = genMicroRosPackageName(modelName)

    var microRosThreadPaths: Set[ISZ[String]] = Set.empty
    for (t <- microRosThreads) {
      microRosThreadPaths = microRosThreadPaths + t.path.toISZ
    }

    var launchFiles: ISZ[(ISZ[String], ST, B, ISZ[Marker])] = IS()

    for (system <- systemComponents) {
      val fileName = genPyLaunchFileName(system.identifier)
      val launchDir: ISZ[String] = IS("src", bringupPkgName, "launch")

      val (ros2Decls, microRosDecls, ros2NodeMarkers, microRosNodeMarkers) =
        genPyFormatLaunchDecls(system, ros2PkgName, bringupPkgName, microrosPkgName, microRosThreadPaths, reporter)

      val header: String = CommentTemplate.invertedMarkerComment_hash

      // A nested system contributes an include, so the ros2 half may need the include imports
      // even when there is no micro-ROS split.
      val ros2HasInclude: B = pyDeclsUse(ros2Decls, "IncludeLaunchDescription")
      val ros2HasNode: B = pyDeclsUse(ros2Decls, "= Node(")

      if (microRosDecls.isEmpty) {
        val body: ST =
          st"""${header}
              |
              |${genPyLaunchImports(ros2HasInclude, F, ros2HasNode)}
              |
              |${genPyLaunchPreambleBlock()}
              |
              |
              |def generate_launch_description():
              |    ld = LaunchDescription()
              |
              |    ${genPyLaunchArgsBlock()}
              |
              |    ${(ros2Decls, "\n\n")}
              |
              |    return ld
          """
        launchFiles = launchFiles :+ (launchDir :+ fileName, body, T, ros2NodeMarkers :+ pyLaunchArgsMarker :+ pyLaunchPreambleMarker)
      } else {
        val ros2FileName = genPyLaunchFileName(s"${system.identifier}_ros2")
        val microRosFileName = genPyLaunchFileName(s"${system.identifier}_microros")

        val ros2Body: ST =
          st"""${header}
              |
              |${genPyLaunchImports(ros2HasInclude, F, ros2HasNode)}
              |
              |${genPyLaunchPreambleBlock()}
              |
              |
              |def generate_launch_description():
              |    ld = LaunchDescription()
              |
              |    ${genPyLaunchArgsBlock()}
              |
              |    ${(ros2Decls, "\n\n")}
              |
              |    return ld
          """
        launchFiles = launchFiles :+ (launchDir :+ ros2FileName, ros2Body, T, ros2NodeMarkers :+ pyLaunchArgsMarker :+ pyLaunchPreambleMarker)

        val microRosBody: ST =
          st"""${header}
              |
              |# The micro-ROS half of the system, valid for a host deployment only.  On an
              |# embedded target these nodes are flashed rather than launched, and the agent
              |# may run elsewhere; in that case launch ${ros2FileName} alone.
              |#
              |# The agent's transport must agree with RMW_UXRCE_TRANSPORT and the
              |# RMW_UXRCE_DEFAULT_UDP_* settings in microros_apps/colcon.meta.  Those live in
              |# a preserved block there, so changing them does not update the command below.
              |
              |${genPyLaunchImports(F, T, T)}
              |
              |${genPyLaunchPreambleBlock()}
              |
              |
              |def generate_launch_description():
              |    ld = LaunchDescription()
              |
              |    # micro-ROS agent: bridges rmw_microxrcedds nodes to the ROS2 DDS world.
              |    # Invoked through `ros2 run` because the binary lives in the package's lib
              |    # directory rather than on PATH.
              |    ld.add_action(ExecuteProcess(
              |        cmd=["ros2", "run", "micro_ros_agent", "micro_ros_agent", "udp4", "--port", "8888"],
              |        output="screen"))
              |
              |    ${genPyLaunchArgsBlock()}
              |
              |    ${(microRosDecls, "\n\n")}
              |
              |    return ld
          """
        launchFiles = launchFiles :+ (launchDir :+ microRosFileName, microRosBody, T, microRosNodeMarkers :+ pyLaunchArgsMarker :+ pyLaunchPreambleMarker)

        val topBody: ST =
          st"""${header}
              |
              |# Brings up the whole system on a host.  Launch ${ros2FileName} on its own when
              |# the micro-ROS nodes run on hardware rather than on this machine.
              |
              |${genPyLaunchImports(T, F, F)}
              |
              |${genPyLaunchPreambleBlock()}
              |
              |
              |def generate_launch_description():
              |    ld = LaunchDescription()
              |
              |    ${genPyLaunchArgsBlock()}
              |
              |    ${genPyLaunchInclude(bringupPkgName, ros2FileName)}
              |
              |    ${genPyLaunchInclude(bringupPkgName, microRosFileName)}
              |
              |    return ld
          """
        launchFiles = launchFiles :+ (launchDir :+ fileName, topBody, T, IS(pyLaunchArgsMarker, pyLaunchPreambleMarker))
      }
    }

    return launchFiles
  }


  //================================================
  //  I n t e r f a c e s  Setup Files
  //================================================
  // ROS2 data/message types are defined in a "{package_name}_interfaces" package according to convention
  // The "Empty" datatype, which has no data fields, is used for event ports

  def genMsgFiles(modelName: String, datatypeMap: Map[AadlType, Ros2Datatype]): ISZ[(ISZ[String], ST, B, ISZ[Marker])] = {
    var msg_files: ISZ[(ISZ[String], ST, B, ISZ[Marker])] = IS()
    // platform-provided types already exist on the target platform, so no .msg file is emitted.
    // Iterate the value *set*, as genInterfacesCMakeListsFile does: distinct AADL types can map to
    // the same ROS2 datatype -- Base_Types::Integer and Base_Types::Integer_64 both become Integer64,
    // as do Float and Float_64 -- and one .msg file per key would emit that file once per alias.
    for (datatype <- datatypeMap.valueSet.elements if !datatype.isPlatformProvided) {
      msg_files = msg_files :+ genMsgFile(modelName, datatype.name, datatype.content)
    }
    msg_files = msg_files :+ (ISZ("src", s"${genCppPackageName(modelName)}_interfaces", "msg", "Empty.msg"), st"${CommentTemplate.doNotEditComment_hash}", T, IS())
    return msg_files
  }

  def genMsgFile(modelName: String, datatypeName: String, datatypeContent: ISZ[String]): (ISZ[String], ST, B, ISZ[Marker]) = {
    val top_level_package_nameT: String = genCppPackageName(modelName)

    val fileBody =
      st"""${CommentTemplate.doNotEditComment_hash}
           |
           |${(datatypeContent, "\n")}"""

    val filePath: ISZ[String] = IS("src", s"${top_level_package_nameT}_interfaces", "msg", s"${datatypeName}.msg")

    return (filePath, fileBody, T, IS())
  }

  def genInterfacesCMakeListsFile(modelName: String, datatypeMap: Map[AadlType, Ros2Datatype]): (ISZ[String], ST, B, ISZ[Marker]) = {
    val top_level_package_nameT: String = genCppPackageName(modelName)
    val fileName: String = "CMakeLists.txt"
    var msgTypes: ISZ[String] = IS()
    for (msg <- datatypeMap.valueSet.elements if !msg.isPlatformProvided) {
      msgTypes = msgTypes :+ s"msg/${msg.name}.msg"
    }
    msgTypes = msgTypes :+ s"msg/Empty.msg"

    val setupFileBody =
      st"""cmake_minimum_required(VERSION 3.8)
          |project(${top_level_package_nameT}_interfaces)
          |
          |${CommentTemplate.doNotEditComment_hash}
          |
          |if(CMAKE_COMPILER_IS_GNUCXX OR CMAKE_CXX_COMPILER_ID MATCHES "Clang")
          |    add_compile_options(-Wall -Wextra -Wpedantic)
          |endif()
          |
          |find_package(ament_cmake REQUIRED)
          |
          |find_package(rosidl_default_generators REQUIRED)
          |
          |rosidl_generate_interfaces($${PROJECT_NAME}
          |  ${(msgTypes, "\n")}
          |)
          |
          |ament_export_dependencies(rosidl_default_runtime)
          |
          |ament_package()
        """

    val filePath: ISZ[String] = IS("src", s"${top_level_package_nameT}_interfaces", fileName)

    return (filePath, setupFileBody, T, IS())
  }

  def genInterfacesPackageFile(modelName: String): (ISZ[String], ST, B, ISZ[Marker]) = {
    val top_level_package_nameT: String = genCppPackageName(modelName)
    val fileName: String = "package.xml"

    val setupFileBody =
      st"""<?xml version="1.0"?>
          |<?xml-model href="http://download.ros.org/schema/package_format3.xsd" schematypens="http://www.w3.org/2001/XMLSchema"?>
          |
          |${CommentTemplate.doNotEditComment_xml}
          |
          |<package format="3">
          |    <name>${top_level_package_nameT}_interfaces</name>
          |    <version>0.0.0</version>
          |    <description>TODO: Package description</description>
          |    <maintainer email="sireum@todo.todo">sireum</maintainer>
          |    <license>TODO: License declaration</license>
          |
          |    <buildtool_depend>ament_cmake</buildtool_depend>
          |
          |    <build_depend>rosidl_default_generators</build_depend>
          |    <exec_depend>rosidl_default_runtime</exec_depend>
          |    <member_of_group>rosidl_interface_packages</member_of_group>
          |
          |    <test_depend>ament_lint_auto</test_depend>
          |    <test_depend>ament_lint_common</test_depend>
          |
          |    <export>
          |        <build_type>ament_cmake</build_type>
          |    </export>
          |</package>
        """

    val filePath: ISZ[String] = IS("src", s"${top_level_package_nameT}_interfaces", fileName)

    return (filePath, setupFileBody, T, IS())
  }


  //================================================
  //  Node files (C++)
  //    Example: https://github.com/santoslab/ros-examples/tree/main/tempControlcpp_ws/src/tc_cpp_pkg/src
  //================================================

  // Example:
  //  rclcpp::CallbackGroup::SharedPtr cb_group_;
  def genCppCallbackGroupVarHeader(): ST = {
    val callbackGroup: ST =
      st"rclcpp::CallbackGroup::SharedPtr ${callback_group_name};"
    return callbackGroup
  }

  // Example:
  //  cb_group_ = this->create_callback_group(rclcpp::CallbackGroupType::Reentrant);
  //
  // A Hybrid node's group is MutuallyExclusive.  Its timer and all its subscriptions, data ports
  // included, are in the group, so no two dispatches overlap and no data port changes during one; and
  // since the executor does not select the timer while the group is busy, periods missed during a long
  // dispatch collapse into one tick (doc/HybridDispatch-design.md, rules R2, R5 and R7).
  def genCppCallbackGroupVar(component: AadlThread): ST = {
    if (component.isHybrid()) {
      return (
        st"""// Hybrid dispatch: the timer and every subscription share one mutually exclusive group, so
            |// this node runs one dispatch at a time and no data port changes during a dispatch
            |${callback_group_name} = this->create_callback_group(rclcpp::CallbackGroupType::MutuallyExclusive);""")
    }
    val callbackGroup: ST =
      st"${callback_group_name} = this->create_callback_group(rclcpp::CallbackGroupType::${callback_group_type});"
    return callbackGroup
  }

  def genCppHeaderFileMsgTypeIncludes(msgTypes: ISZ[String]): ISZ[ST] = {
    var includes: ISZ[ST] = IS()

    for (msgType <- msgTypes) {
      val formattedInclude = formatDatatypeForInclude(msgType)
      includes = includes :+ st"#include \"${formattedInclude}.hpp\""
    }

    return includes
  }

  def genCMakeListsPkgRequirements(packages: ISZ[String]): ISZ[ST] = {
    var requirements: ISZ[ST] = IS()

    for (pkg <- packages) {
      requirements = requirements :+ st"find_package(${pkg} REQUIRED)"
    }

    return requirements
  }

  def genPackageFilePkgDependencies(packages: ISZ[String]): ISZ[ST] = {
    var requirements: ISZ[ST] = IS()

    for (pkg <- packages) {
      requirements = requirements :+ st"<depend>${pkg}</depend>"
    }

    return requirements
  }

  // Example:
  //  rclcpp::Subscription<example_interfaces::msg::Int32>::SharedPtr temp_control_currentTemp_subscription;
  def genCppTopicSubscriptionVarHeader(inPort: AadlPort, portType: String, derivedTopicNames: ISZ[String]): ST = {
    val outputPortCount: Z = subscriptionTopicNames(inPort, derivedTopicNames).size
    val portName = genPortName(inPort)

    if (outputPortCount == 1) {
      val varHeader: ST =
        st"rclcpp::Subscription<${portType}>::SharedPtr ${portName}_subscription_;"
      return varHeader
    }

    // If the port is a fan in port
    var inPortHeaders: ISZ[ST] = IS()
    for (i <- 1 to outputPortCount) {
      inPortHeaders = inPortHeaders :+
        st"rclcpp::Subscription<${portType}>::SharedPtr ${portName}_subscription_${i};"
    }

    val varHeader: ST =
      st"${(inPortHeaders, "\n")}"

    return varHeader
  }

  // Example:
  //  temp_control_currentTemp_subscription_ = this->create_subscription<example_interfaces::msg::Int32>(
  //    "temp_control_currentTemp",
  //     1,
  //     std::bind(&TempControl::handle_currentTemp, this, std::placeholders::_1));
  // dispatchesOnArrival: whether an arrival dispatches the receiving node.  If so (Sporadic, Hybrid),
  // an event port is bound to event_handle_<port>, which calls the user's no-argument handle_<port>;
  // a periodic node's event port is stored like any other input (genCppSubscriptionHandlerPeriodic),
  // the only handle_<port> its header declares.
  def genCppTopicSubscription(inPort: AadlPort, nodeName: String, portType: String, derivedTopicNames: ISZ[String],
                              dispatchesOnArrival: B): ST = {
    val portName = genPortName(inPort)
    val handlerName = inPort.identifier
    val outPortNames = subscriptionTopicNames(inPort, derivedTopicNames)

    var handler: ST = st""
    if (isEventPort(portType) && dispatchesOnArrival) {
      handler = st"&${nodeName}::event_handle_${handlerName}"
    }
    else {
      handler = st"&${nodeName}::handle_${handlerName}"
    }

    if (outPortNames.size == 1) {
      val topicName = outPortNames.apply(0)
      val portCode: ST =
        st"""${portName}_subscription_ = this->create_subscription<${portType}>(
            |    "${topicName}",
            |    1,
            |    std::bind(${handler}, this, std::placeholders::_1), ${subscription_options_name});
          """

      return portCode
    }

    // If the port is a fan in port
    var inputInstances: ISZ[ST] = IS()
    var counter = 1

    for (outPortName <- outPortNames) {
      inputInstances = inputInstances :+
        st"""${portName}_subscription_${counter} = this->create_subscription<${portType}>(
            |    "${outPortName}",
            |    1,
            |    std::bind(${handler}, this, std::placeholders::_1), ${subscription_options_name});
          """

      counter = counter + 1
    }

    val fanPortCode: ST =
      st"${(inputInstances, "\n")}"

    return fanPortCode
  }

  def genCppTopicSubscriptionStrict(inPort: AadlPort, nodeName: String, portType: String, derivedTopicNames: ISZ[String]): ST = {
    val portName = genPortName(inPort)
    val handlerName = inPort.identifier
    val outPortNames = subscriptionTopicNames(inPort, derivedTopicNames)

    val handler: ST = st"${nodeName}::accept_${handlerName}"

    if (outPortNames.size == 1) {
      val topicName = outPortNames.apply(0)

      val portCode: ST =
        st"""${portName}_subscription_ = this->create_subscription<${portType}>(
            |    "${topicName}",
            |    1,
            |    std::bind(&${handler}, this, std::placeholders::_1), ${subscription_options_name});
        """
      return portCode
    }

    // If the port is a fan in port
    var inputInstances: ISZ[ST] = IS()
    var counter = 1

    for (outPortName <- outPortNames) {
      inputInstances = inputInstances :+
        st"""${portName}_subscription_${counter} = this->create_subscription<${portType}>(
            |    "${outPortName}",
            |    1,
            |    std::bind(&${handler}, this, std::placeholders::_1), ${subscription_options_name});
        """

      counter = counter + 1
    }

    val fanPortCode: ST =
      st"${(inputInstances, "\n")}"

    return fanPortCode
  }

  def genCppSubscriptionHandlerHeaderStrictS(nodeName: String, isSporadic: B): ST = {
    // Handles all ports in periodic components, or data-ports in sporadic components
    var portCode: ST =
      st"""void dataSubscriptionHandler(MsgType msg, std::queue<MsgType>& queue);"""

    // Event-port handler for sporadic components
    if (isSporadic) {
      portCode =
        st"""${portCode}
            |
            |void eventSubscriptionHandler(MsgType msg, std::queue<MsgType>& infrastructureQueue, std::queue<MsgType>& applicationQueue, void (${nodeName}::*handleMsg)(MsgType));
          """
    }

    return portCode
  }

  def genCppMessageAcceptorHeader(inPort: AadlPort, portType: String): ST = {
    val handlerName = inPort.identifier

    return st"void accept_${handlerName}(${portType} msg);"
  }

  // A strict in port's subscription callback: the arrival is staged (stage_<port>) under state_mutex_ -- the
  // write side of the race ThreadSanitizer caught: receiveInputs reads the same infrastructure queues from a
  // dispatch -- and, for a dispatch trigger of a sporadic thread (spawnsDispatch), the port's production
  // dispatch (dispatch_<port>) runs on a detached thread of its own (HAMR_HOOK_SPAWN: hamr_ros2_support.hpp),
  // except in test mode, where the test API dispatches.  Data ports, a sporadic thread's other event ports (their
  // events wait for a trigger's dispatch) and every port of a periodic thread are only staged.
  def genCppMessageAcceptor(inPort: AadlPort, nodeName: String, spawnsDispatch: B, portType: String): ST = {
    val handlerName = inPort.identifier
    val stage: ST =
      st"""{
          |    std::lock_guard<std::mutex> lock(${state_mutex_name});
          |    stage_${handlerName}(msg);
          |    HAMR_HOOK("ACCEPT", "${handlerName}", msg);
          |}"""
    val handler: ST =
      if (!spawnsDispatch) stage
      else
        st"""${stage}
            |if (testMode_) {
            |    return;  // test mode: a dispatch request does nothing (the test API dispatches)
            |}
            |// A detached thread per arrival, running the port's dispatch (a member, not a macro argument)
            |auto spawned = [this]() { dispatch_${handlerName}(); };
            |HAMR_HOOK_SPAWN(std::move(spawned));"""

    return st"""void ${nodeName}::accept_${handlerName}(${portType} msg)
               |{
               |    ${handler}
               |}
               |"""
  }

  // Example:
  //  rclcpp::Publisher<example_interfaces::msg::Int32>::SharedPtr temp_control_currentTemp_publisher;
  def genCppTopicPublisherVarHeader(outPort: AadlPort, portType: String, derivedTopicNames: ISZ[String]): ST = {
    val inputPortCount: Z = publisherTopicNames(outPort, derivedTopicNames).size
    val portName = genPortName(outPort)

    if (inputPortCount == 1) {
      val varHeader: ST =
        st"rclcpp::Publisher<${portType}>::SharedPtr ${portName}_publisher_;"

      return varHeader
    }

    // If the port is a fan out port
    var outPortHeaders: ISZ[ST] = IS()
    for (i <- 1 to inputPortCount) {
      outPortHeaders = outPortHeaders :+
        st"rclcpp::Publisher<${portType}>::SharedPtr ${portName}_publisher_${i};"
    }

    val varHeader: ST =
      st"${(outPortHeaders, "\n")}"

    return varHeader
  }

  // Example:
  //  temp_control_currentTemp_publisher_ = this->create_publisher<example_interfaces::msg::Int32>(
  //    "operator_interface_currentTemp",
  //     1);
  def genCppTopicPublisher(outPort: AadlPort, portType: String, derivedTopicNames: ISZ[String]): ST = {
    val portName = genPortName(outPort)
    val inPortNames = publisherTopicNames(outPort, derivedTopicNames)

    if (inPortNames.size == 1) {
      val inPortName = inPortNames.apply(0)

      val portCode: ST =
        st"""${portName}_publisher_ = this->create_publisher<${portType}>(
            |    "${inPortName}",
            |    1);
          """
      return portCode
    }

    // If the port is a fan out port
    var outputInstances: ISZ[ST] = IS()
    var counter = 1

    for (inPortName <- inPortNames) {
      outputInstances = outputInstances :+
        st"""${portName}_publisher_${counter} = this->create_publisher<${portType}>(
            |    "${inPortName}",
            |    1);
          """
      counter = counter + 1
    }

    val fanPortCode: ST =
      st"${(outputInstances, "\n")}"

    return fanPortCode
  }

  // Example:
  //  void put_currentTemp(example_interfaces::msg::Int32 msg);
  def genCppPutMsgMethodHeader(outPort: AadlPort, portType: String): ST = {
    val handlerName = outPort.identifier

    var publisherHeader: ST = st"void put_${handlerName}("

    if (!isEventPort(portType)) {
      publisherHeader = st"${publisherHeader}${portType} msg"
    }

    publisherHeader = st"${publisherHeader});"
    return publisherHeader
  }

  // Only used for strict mode (in lax mode, the put_msg method publishes instantly)
  def genCppTopicPublishMethodHeaderStrict(outPort: AadlPort): ST = {
    val handlerName = outPort.identifier

    val publisherHeaders: ST =
      st"void sendOut_${handlerName}(MsgType msg);"

    return publisherHeaders
  }

  // A lax out port's put_<port>: published at once to every connected topic, or, in test mode, captured once
  // (whatever the fan-out) and not published.  Example:
  //  void TempControl::put_currentTemp(example_interfaces::msg::Int32 msg)
  //  {
  //    if (testMode_) { ...captured_currentTemp.push_back(msg); return; }
  //    HAMR_PUBLISH("currentTemp", 1, temp_control_currentTemp_publisher_, msg);
  //  }
  def genCppTopicPublishMethod(outPort: AadlPort, nodeName: String, portType: String, derivedTopicNames: ISZ[String]): ST = {
    val inputPortCount: Z = publisherTopicNames(outPort, derivedTopicNames).size
    val portName = genPortName(outPort)
    val handlerName = outPort.identifier

    var publishers: ISZ[ST] = IS()
    if (inputPortCount == 1) {
      publishers = publishers :+
        st"""HAMR_PUBLISH("${handlerName}", 1, ${portName}_publisher_, msg);"""
    }
    else {
      for (i <- 1 to inputPortCount) {
        publishers = publishers :+
          st"""HAMR_PUBLISH("${handlerName}", ${i}, ${portName}_publisher_${i}, msg);"""
      }
    }

    var publisherCode: ST = st""
    val capture: ST =
      st"""if (testMode_) {
          |    // Test mode: captured once, whatever the fan-out, and not published
          |    std::lock_guard<std::mutex> lock(${test_mutex_name});
          |    captured_${handlerName}.push_back(msg);
          |    HAMR_HOOK("CAPTURE", "${handlerName}", msg);
          |    return;
          |}"""

    if (isEventPort(portType)) {
      publisherCode =
        st"""void ${nodeName}::put_${handlerName}()
            |{
            |    ${portType} msg = ${portType}();
            |
            |    ${capture}
            |    ${(publishers, "\n")}
            |}
          """
    }
    else {
      publisherCode =
        st"""void ${nodeName}::put_${handlerName}(${portType} msg)
            |{
            |    ${capture}
            |    ${(publishers, "\n")}
            |}
          """
    }

    return publisherCode
  }

  def genCppTopicPublishMethodStrict(outPort: AadlPort, nodeName: String, portType: String, derivedTopicNames: ISZ[String]): ST = {
    val inputPortCount: Z = publisherTopicNames(outPort, derivedTopicNames).size
    val portName = genPortName(outPort)
    val handlerName = outPort.identifier

    var publishers: ISZ[ST] = IS()
    if (inputPortCount == 1) {
      publishers = publishers :+
        st"""HAMR_PUBLISH("${handlerName}", 1, ${portName}_publisher_, *typedMsg);"""
    }
    else {
      for (i <- 1 to inputPortCount) {
        publishers = publishers :+
          st"""HAMR_PUBLISH("${handlerName}", ${i}, ${portName}_publisher_${i}, *typedMsg);"""
      }
    }

    val publisherCode: ST =
      st"""void ${nodeName}::sendOut_${handlerName}(MsgType msg)
          |{
          |    if (auto typedMsg = std::get_if<${portType}>(&msg)) {
          |        if (testMode_) {
          |            // Test mode: captured once, whatever the fan-out, and not published
          |            std::lock_guard<std::mutex> lock(${test_mutex_name});
          |            captured_${handlerName}.push_back(*typedMsg);
          |            HAMR_HOOK("CAPTURE", "${handlerName}", *typedMsg);
          |            return;
          |        }
          |        ${(publishers, "\n")}
          |    } else {
          |        LOG_ERROR("Sending out wrong type of variable on port ${handlerName}.\nThis shouldn't be possible.  If you are seeing this message, please notify this tool's current maintainer.");
          |    }
          |}
         """

    return publisherCode
  }

  // This method is called by the user, and it puts a message into a port's outApplication queue
  def genCppPutMsgMethodStrict(outPort: AadlPort, nodeName: String, portType: String): ST = {
    val handlerName = outPort.identifier

    var putMsgCode: ST = st""

    if (isEventPort(portType)) {
      putMsgCode =
        st"""void ${nodeName}::put_${handlerName}()
            |{
            |    // Called from the compute entry point, which runs without state_mutex_ held.
            |    std::lock_guard<std::mutex> lock(${state_mutex_name});
            |    enqueue(applicationOut_${handlerName}, ${portType}());
            |    HAMR_HOOK("PUT", "${handlerName}", ${portType}());
            |}
        """
    }
    else {
      putMsgCode =
        st"""void ${nodeName}::put_${handlerName}(${portType} msg)
            |{
            |    // Called from the compute entry point, which runs without state_mutex_ held.
            |    std::lock_guard<std::mutex> lock(${state_mutex_name});
            |    enqueue(applicationOut_${handlerName}, msg);
            |    HAMR_HOOK("PUT", "${handlerName}", msg);
            |}
        """
    }

    return putMsgCode
  }

  // Example:
  //  virtual void handle_currentTemp(const example_interfaces::msg::Int32::SharedPtr currentTempMsg) = 0;
  def genCppSubscriptionHandlerVirtualHeader(inPort: AadlPort, portType: String): ST = {
    val handlerName = inPort.identifier

    var subscriptionHandlerHeader: ST = st""
    if (isEventPort(portType)) {
      subscriptionHandlerHeader = st"""void event_handle_${handlerName}(const ${portType}::SharedPtr msg);
                                      |virtual void handle_${handlerName}() = 0;"""
    }
    else {
      subscriptionHandlerHeader = st"virtual void handle_${handlerName}(const ${portType}::SharedPtr msg) = 0;"
    }
    return subscriptionHandlerHeader
  }

  def genCppSubscriptionHandlerVirtualHeaderStrict(inPort: AadlPort, portType: String): ST = {
    val handlerName = inPort.identifier

    var subscriptionHandlerHeader: ST = st""
    if (isEventPort(portType)) {
      subscriptionHandlerHeader = st"virtual void handle_${handlerName}() = 0;"
    }
    else {
      subscriptionHandlerHeader = st"virtual void handle_${handlerName}(const ${portType} msg) = 0;"
    }

    return subscriptionHandlerHeader
  }

  def genCppEventPortHandler(inPort: AadlPort, nodeName: String, portType: String): ST = {
    val handlerName = inPort.identifier

    val handler: ST = st"""void ${nodeName}::event_handle_${handlerName}(const ${portType}::SharedPtr msg)
                                    |{
                                    |    (void)msg;
                                    |    handle_${handlerName}();
                                    |}
                                    """

    return handler
  }

  def genCppSubscriptionHandlerSporadicWithExamples(inPort: AadlPort, nodeName: String, portType: String,
                                                    inDataPorts: ISZ[AadlPort], packageName: String,
                                                    datatypeMap: Map[AadlType, Ros2Datatype],
                                                    reporter: Reporter): ST = {
    val handlerName = inPort.identifier

    var exampleUsage: ST = st""
    if (inDataPorts.size > 0) {
      exampleUsage = st"// example receiving messages on data ports"
      for (inDataPort <- inDataPorts) {
        val dataPortType: String = genPortDatatype(inDataPort, packageName, datatypeMap, reporter)
        exampleUsage =
          st"""${exampleUsage}
              |${dataPortType}::SharedPtr ${inDataPort.identifier} = get_${inDataPort.identifier}();
              |${genCppReceivedLog(inDataPort, inDataPort.identifier)}"""
      }
    }


    var subscriptionHandlerHeader: ST = st""
    if (isEventPort(portType)) {
      subscriptionHandlerHeader = st"""void ${nodeName}::handle_${handlerName}()
                                      |{
                                      |    // Handle ${handlerName} event
                                      |    LOG_INFO("Received ${handlerName}");"""
    }
    else {
      subscriptionHandlerHeader = st"""void ${nodeName}::handle_${handlerName}(const ${portType}::SharedPtr msg)
                                      |{
                                      |    // Handle ${handlerName} msg
                                      |    ${genCppReceivedLog(inPort, "msg")}"""
    }

    if (inDataPorts.size > 0) {
      subscriptionHandlerHeader =
        st"""${subscriptionHandlerHeader}
            |
            |    ${exampleUsage}"""
    }

    subscriptionHandlerHeader =
      st"""${subscriptionHandlerHeader}
          |}
        """

    return subscriptionHandlerHeader
  }

  // Example:
  //  void handle_currentTemp(const example_interfaces::msg::Int32::SharedPtr currentTempMsg) {}
  def genCppSubscriptionHandlerSporadic(inPort: AadlPort, nodeName: String, portType: String): ST = {
    val handlerName = inPort.identifier

    var subscriptionHandlerHeader: ST = st""
    if (isEventPort(portType)) {
      subscriptionHandlerHeader = st"""void ${nodeName}::handle_${handlerName}()
                                      |{
                                      |    // Handle ${handlerName} event
                                      |    LOG_INFO("Received ${handlerName}");
                                      |}
                                    """
    }
    else {
      subscriptionHandlerHeader = st"""void ${nodeName}::handle_${handlerName}(const ${portType}::SharedPtr msg)
                                      |{
                                      |    // Handle ${handlerName} msg
                                      |    ${genCppReceivedLog(inPort, "msg")}
                                      |}
                                    """
    }

    return subscriptionHandlerHeader
  }

  def genCppSubscriptionHandlerSporadicStrictWithExamples(inPort: AadlPort, nodeName: String, portType: String,
                                                          inDataPorts: ISZ[AadlPort], packageName: String,
                                                          datatypeMap: Map[AadlType, Ros2Datatype],
                                                          reporter: Reporter): ST = {
    val handlerName = inPort.identifier

    var exampleUsage: ST = st""
    if (inDataPorts.size > 0) {
      exampleUsage = st"// example receiving messages on data ports"
      for (inDataPort <- inDataPorts) {
        val dataPortType: String = genPortDatatype(inDataPort, packageName, datatypeMap, reporter)
        exampleUsage =
          st"""${exampleUsage}
              |${dataPortType} ${inDataPort.identifier} = get_${inDataPort.identifier}();
              |${genCppReceivedLog(inDataPort, inDataPort.identifier)}"""
      }
    }

    var subscriptionHandlerHeader: ST = st""
    if (isEventPort(portType)) {
      subscriptionHandlerHeader = st"""void ${nodeName}::handle_${handlerName}()
                                      |{
                                      |    // Handle ${handlerName} event
                                      |    LOG_INFO("Received ${handlerName}");"""
    }
    else {
      subscriptionHandlerHeader = st"""void ${nodeName}::handle_${handlerName}(const ${portType} msg)
                                      |{
                                      |    // Handle ${handlerName} msg
                                      |    ${genCppReceivedLog(inPort, "msg")}"""
    }

    if (inDataPorts.size > 0) {
      subscriptionHandlerHeader =
        st"""${subscriptionHandlerHeader}
            |
            |    ${exampleUsage}"""
    }

    subscriptionHandlerHeader =
      st"""${subscriptionHandlerHeader}
          |}
        """

    return subscriptionHandlerHeader
  }

  def genCppSubscriptionHandlerSporadicStrict(inPort: AadlPort, nodeName: String, portType: String): ST = {
    val handlerName = inPort.identifier

    var subscriptionHandlerHeader: ST = st""
    if (isEventPort(portType)) {
      subscriptionHandlerHeader = st"""void ${nodeName}::handle_${handlerName}()
                                      |{
                                      |    // Handle ${handlerName} event
                                      |    LOG_INFO("Received ${handlerName}");
                                      |}
                                    """
    }
    else {
      subscriptionHandlerHeader = st"""void ${nodeName}::handle_${handlerName}(const ${portType} msg)
                                      |{
                                      |    // Handle ${handlerName} msg
                                      |    ${genCppReceivedLog(inPort, "msg")}
                                      |}
                                    """
    }

    return subscriptionHandlerHeader
  }

  // Only used for strict mode currently
  def genCppSubscriptionHandlerBaseSporadicHeader(inPort: AadlPort): ST = {
    val handlerName = inPort.identifier

    val handlerCode: ST =
      st"""void handle_${handlerName}_base(MsgType msg);"""

    return handlerCode
  }

  def genCppExamplePublisher(outPort: AadlPort, packageName: String,
                                   datatypeMap: Map[AadlType, Ros2Datatype],
                                   reporter: Reporter): ST = {
    val handlerName = outPort.identifier
    val dataPortType: String = genPortDatatype(outPort, packageName, datatypeMap, reporter)

    var publisherCode: ST = st""

    if (isEventPort(dataPortType)) {
      publisherCode =
        st"put_${handlerName}();"
    } else {
      val initExpr = portExampleInit(outPort, s"${dataPortType}()", datatypeMap)
      publisherCode =
        st"""${dataPortType} ${handlerName} = ${initExpr};
            |put_${handlerName}(${handlerName});"""
    }

    return publisherCode
  }

  // Used to convert the type of the msg from MsgType to the intended type before calling the user-defined handler
  def genCppSubscriptionHandlerBaseSporadic(inPort: AadlPort, nodeName: String, portType: String): ST = {
    val handlerName = inPort.identifier

    var handlerCode: ST = st""
    if (isEventPort(portType)) {
      handlerCode = st"""void ${nodeName}::handle_${handlerName}_base(MsgType msg)
                        |{
                        |    (void)msg;
                        |    handle_${handlerName}();
                        |}
                      """
    }
    else {
      handlerCode = st"""void ${nodeName}::handle_${handlerName}_base(MsgType msg)
                        |{
                        |    if (auto typedMsg = std::get_if<${portType}>(&msg)) {
                        |        handle_${handlerName}(*typedMsg);
                        |    } else {
                        |        LOG_ERROR("Receiving wrong type of variable on port ${handlerName}.\nThis shouldn't be possible.  If you are seeing this message, please notify this tool's current maintainer.");
                        |    }
                        |}
                      """
    }

    return handlerCode
  }

  // Example:
  //  void handle_currentTemp(const example_interfaces::msg::Int32::SharedPtr currentTempMsg);
  def genCppSubscriptionHandlerHeader(inPort: AadlPort, portType: String): ST = {
    val handlerName = inPort.identifier

    var subscriptionHandlerHeader: ST = st""
    if (isEventPort(portType)) {
      subscriptionHandlerHeader = st"void handle_${handlerName}();"
    }
    else {
      subscriptionHandlerHeader = st"void handle_${handlerName}(const ${portType}::SharedPtr msg);"
    }

    return subscriptionHandlerHeader
  }

  // The base header's handler for an input the node stores rather than dispatches on (every input of a
  // periodic node, a sporadic node's data inputs): it takes the message, event ports included, to match
  // genCppSubscriptionHandlerPeriodic, which defines it
  def genCppStoringHandlerHeader(inPort: AadlPort, portType: String): ST = {
    return st"void handle_${inPort.identifier}(const ${portType}::SharedPtr msg);"
  }

  def genCppSubscriptionHandlerHeaderStrict(inPort: AadlPort, portType: String): ST = {
    val handlerName = inPort.identifier

    var subscriptionHandlerHeader: ST = st""
    if (isEventPort(portType)) {
      subscriptionHandlerHeader = st"void handle_${handlerName}();"
    }
    else {
      subscriptionHandlerHeader = st"void handle_${handlerName}(const ${portType} msg);"
    }

    return subscriptionHandlerHeader
  }

  // A lax input's subscription callback: the message is held for get_<port> under holder_mutex_ (the holder is a
  // std::shared_ptr shared with get_<port>, which may run concurrently on another executor thread).  An event
  // port of a periodic node (handOver) is held for timeTriggeredCaller's hand-over, which takes it under the same
  // lock.
  def genCppSubscriptionHandlerPeriodic(inPort: AadlPort, nodeName: String, portType: String, handOver: B): ST = {
    val handlerName = inPort.identifier

    val lock: ST =
      if (handOver)
        st"""// Held for the next dispatch: timeTriggeredCaller takes it under the same lock
            |std::lock_guard<std::mutex> lock(${holder_mutex_name});
            |"""
      else
        st"""std::lock_guard<std::mutex> lock(${holder_mutex_name});
            |"""
    val subscriptionHandlerHeader: ST =
      st"""void ${nodeName}::handle_${handlerName}(const ${portType}::SharedPtr msg)
          |{
          |    ${lock}${handlerName}_msg_holder = msg;
          |    HAMR_HOOK("ACCEPT", "${handlerName}", msg);
          |}
        """
    return subscriptionHandlerHeader
  }

  // Example:
  // example_interfaces::msg::Int32::SharedPtr currentTemp_msg_holder;
  def genCppSubscriptionMessageVar(inPort: AadlPort, portType: String): ST = {
    val portName = inPort.identifier

    val subscriptionMessageVar: ST =
      st"${portType}::SharedPtr ${portName}_msg_holder;"
    return subscriptionMessageVar
  }

  def genCppInfrastructureInQueue(inPort: AadlPort): ST = {
    val portName = inPort.identifier

    val inMsgQueue: ST =
      st"std::queue<MsgType> infrastructureIn_${portName};"
    return inMsgQueue
  }

  def genCppApplicationInQueue(inPort: AadlPort): ST = {
    val portName = inPort.identifier

    val inMsgQueue: ST =
      st"std::queue<MsgType> applicationIn_${portName};"
    return inMsgQueue
  }

  def genCppInfrastructureOutQueue(inPort: AadlPort): ST = {
    val portName = inPort.identifier

    val outMsgQueue: ST =
      st"std::queue<MsgType> infrastructureOut_${portName};"
    return outMsgQueue
  }

  def genCppApplicationOutQueue(inPort: AadlPort): ST = {
    val portName = inPort.identifier

    val outMsgQueue: ST =
      st"std::queue<MsgType> applicationOut_${portName};"
    return outMsgQueue
  }

  // A lax getter's declaration.  An event port with a getter belongs to a periodic node (timeTriggeredCaller's
  // hand-over).
  def genCppGetSubscriptionMessageHeader(inPort: AadlPort, portType: String): ST = {
    val portName = inPort.identifier

    val subscriptionMessageHeader: ST =
      if (inPort.isInstanceOf[AadlDataPort]) st"${portType}::SharedPtr get_${portName}();"
      else
        st"""// ${portName}: the event that arrived since the previous period, or nullptr (an event is seen by one period
            |// only); for timeTriggered (the dispatch) only
            |${portType}::SharedPtr get_${portName}();"""
    return subscriptionMessageHeader
  }

  // A strict getter's declaration (its has_ follows)
  def genCppGetApplicationInValueHeader(inPort: AadlPort, portType: String): ST = {
    val portName = inPort.identifier

    val subscriptionMessageHeader: ST =
      if (inPort.isInstanceOf[AadlDataPort]) st"${portType} get_${portName}();"
      else
        st"""// ${portName}: the event of this dispatch (a periodic node sees an event in one period only); check
            |// has_${portName}() first: get_ of an absent event logs an error and returns a default
            |${portType} get_${portName}();"""
    return subscriptionMessageHeader
  }

  @strictpure def genCppHasApplicationInValueHeader(inPort: AadlPort): ST =
    st"bool has_${inPort.identifier}();"

  // The rate limit of get_<port>'s absent-value error, per node (hamr::LogThrottle)
  @strictpure def genCppAbsentGetThrottle(inPort: AadlPort): ST =
    st"hamr::LogThrottle absentLog_${inPort.identifier}_{std::chrono::milliseconds(10000)};"

  // get_<port> reads the dispatch's frozen value (the application queue).  An event port holds one only when an
  // event arrived for this dispatch (has_<port>); reading an absent value logs an error and returns a
  // default-constructed message (in test mode it is also a component failure).
  def genCppGetApplicationInValue(inPort: AadlPort, nodeName: String, portType: String): ST = {
    val portName = inPort.identifier

    val subscriptionMessageHeader: ST =
      st"""${portType} ${nodeName}::get_${portName}() {
          |    // Called from the compute entry point, which runs without state_mutex_ held.
          |    std::lock_guard<std::mutex> lock(${state_mutex_name});
          |    HAMR_HOOK("GET", "${portName}", applicationIn_${portName});
          |    if (applicationIn_${portName}.empty()) {
          |        if (absentLog_${portName}_.allow()) {
          |            RCLCPP_ERROR(this->get_logger(),
          |                "get_${portName}: port ${portName} holds no value for this dispatch (see has_${portName}); returning a default");
          |        }
          |        testFailure("get_${portName}: port ${portName} holds no value for this dispatch");
          |        return ${portType}();
          |    }
          |    MsgType msg = applicationIn_${portName}.front();
          |    return std::get<${portType}>(msg);
          |}
          |
          |bool ${nodeName}::has_${portName}() {
          |    // Called from the compute entry point, which runs without state_mutex_ held.
          |    std::lock_guard<std::mutex> lock(${state_mutex_name});
          |    const bool has = !applicationIn_${portName}.empty();
          |    HAMR_HOOK("HAS", "${portName}", has);
          |    return has;
          |}
        """
    return subscriptionMessageHeader
  }

  def genCppSendOutputsHeader(): ST = {
    val method: ST =
      st"void sendOutputs();"
    return method
  }

  // For all non-empty out application port queues, pop the queue and add the message to the corresponding infrastructure queue
  // Then, for all non-empty infrastructure queues, pop the queue and publish the message
  def genCppSendOutputs(nodeName: String): ST = {
    val method: ST =
      st"""void ${nodeName}::sendOutputs() {
          |    HAMR_HOOK("SEND_OUTPUTS");
          |
          |    // The queue work happens under state_mutex_; the publishing does not.  accept_<port>
          |    // runs from a subscription callback, so the middleware already holds locks of its own
          |    // when it takes state_mutex_.  Publishing while holding state_mutex_ would establish
          |    // the reverse order and put this lock into a cycle with the middleware's.  No such
          |    // cycle has been observed -- the lock-order inversions ThreadSanitizer reports here
          |    // are internal to Fast DDS and involve neither of this node's mutexes -- so this is
          |    // ordering hygiene rather than a fix for a diagnosed deadlock.  It also keeps the
          |    // critical section off the wire.  Collect first, release, then publish.
          |    std::vector<std::pair<void (${nodeName}::*)(MsgType), MsgType>> pending;
          |    {
          |        std::lock_guard<std::mutex> lock(${state_mutex_name});
          |        for (std::tuple<std::queue<MsgType>*, std::queue<MsgType>*, void (${nodeName}::*)(MsgType)> port : outPortTupleVector) {
          |            auto applicationQueue = std::get<0>(port);
          |            if (applicationQueue->size() != 0) {
          |                auto msg = applicationQueue->front();
          |                applicationQueue->pop();
          |                enqueue(*std::get<1>(port), msg);
          |            }
          |        }
          |
          |        for (std::tuple<std::queue<MsgType>*, std::queue<MsgType>*, void (${nodeName}::*)(MsgType)> port : outPortTupleVector) {
          |            auto infrastructureQueue = std::get<1>(port);
          |            if (infrastructureQueue->size() != 0) {
          |                auto msg = infrastructureQueue->front();
          |                infrastructureQueue->pop();
          |                pending.emplace_back(std::get<2>(port), msg);
          |            }
          |        }
          |    }
          |
          |    // Still one dispatch's worth of outputs, released together -- only the lock is gone.
          |    for (auto& entry : pending) {
          |        (this->*entry.first)(entry.second);
          |    }
          |}
        """
    return method
  }

  def genCppEnqueueHeader(): ST = {
    val method: ST =
      st"""void enqueue(std::queue<MsgType>& queue, MsgType val);"""
    return method
  }

  // Currently, all queues are treated as having a size of 1.
  // Caller must hold state_mutex_: this is a helper, not an entry point.
  def genCppEnqueue(nodeName: String): ST = {
    val method: ST =
      st"""void ${nodeName}::enqueue(std::queue<MsgType>& queue, MsgType val) {
          |    if (queue.size() >= 1) {
          |        queue.pop();
          |    }
          |    queue.push(val);
          |}
        """
    return method
  }

  // A lax getter, under holder_mutex_ (a subscription handler may be storing a new message concurrently): a copy of
  // the holder, whose message every caller shares, so user code must treat it as read-only.  An event port of a
  // periodic node (handOver) returns the event timeTriggeredCaller took for this dispatch (nullptr when none
  // arrived), not the holder, which an arrival during the dispatch replaces.
  def genCppGetSubscriptionMessage(inPort: AadlPort, nodeName: String, portType: String, handOver: B): ST = {
    val portName = inPort.identifier
    val source: String = if (handOver) s"${portName}_taken" else s"${portName}_msg_holder"

    val subscriptionMessage: ST =
      st"""${portType}::SharedPtr ${nodeName}::get_${portName}() {
          |    std::lock_guard<std::mutex> lock(${holder_mutex_name});
          |    HAMR_HOOK("GET", "${portName}", ${source});
          |    return ${source};
          |}
        """
    return subscriptionMessage
  }

  def genCppDataPortInitializerHeader(inDataPort: AadlPort, portType: String): ST = {
    val portName = inDataPort.identifier

    val initializerHeader: ST =
      st"void init_${portName}(${portType} val);"
    return initializerHeader
  }

  def genCppDataPortInitializerHeaderStrict(inDataPort: AadlPort, portType: String): ST = {
    val portName = inDataPort.identifier

    val initializerHeader: ST =
      st"void init_${portName}(${portType} val);"
    return initializerHeader
  }

  def genCppDataPortInitializer(inDataPort: AadlPort, nodeName: String, portType: String): ST = {
    val portName = inDataPort.identifier

    val initializer: ST =
      st"""void ${nodeName}::init_${portName}(${portType} val) {
          |    std::lock_guard<std::mutex> lock(${holder_mutex_name});
          |    ${portName}_msg_holder = std::make_shared<${portType}>(val);
          |    HAMR_HOOK("INIT_SEED", "${portName}", val);
          |}"""
    return initializer
  }

  def genCppDataPortInitializerStrict(inDataPort: AadlPort, nodeName: String, portType: String): ST = {
    val portName = inDataPort.identifier

    val initializer: ST =
      st"""void ${nodeName}::init_${portName}(${portType} val) {
          |    // Reachable from the initialize entry point.  That runs during construction, before
          |    // the executor spins, so there is no contention -- the lock is taken anyway to keep
          |    // one rule: anything user code can call takes state_mutex_.
          |    std::lock_guard<std::mutex> lock(${state_mutex_name});
          |    enqueue(infrastructureIn_${portName}, val);
          |    HAMR_HOOK("INIT_SEED", "${portName}", val);
          |}"""
    return initializer
  }

  def genCppTimeTriggeredMethodHeader(): ST = {
    val timeTriggeredHeader: ST =
      st"void timeTriggered();"
    return timeTriggeredHeader
  }

  // hasHandlers: the node (Hybrid) also has event inputs, which dispatch their handlers, so the stub says
  // how to get at them here
  def genCppTimeTriggeredMethod(nodeName: String, hasHandlers: B, inDataPorts: ISZ[AadlPort], examplePublishers: ISZ[ST],
                                packageName: String, datatypeMap: Map[AadlType, Ros2Datatype],
                                strictAADLMode: B, reporter: Reporter): ST = {
    var exampleUsage: ST = st""
    if (inDataPorts.size > 0) {
      exampleUsage = st"// example receiving messages on data ports"
      for (inDataPort <- inDataPorts) {
        val dataPortType: String = genPortDatatype(inDataPort, packageName, datatypeMap, reporter)

        if (strictAADLMode) {
          exampleUsage =
            st"""${exampleUsage}
                |${dataPortType} ${inDataPort.identifier} = get_${inDataPort.identifier}();
                |${genCppReceivedLog(inDataPort, inDataPort.identifier)}"""
        }
        else {
          exampleUsage =
            st"""${exampleUsage}
                |${dataPortType}::SharedPtr ${inDataPort.identifier} = get_${inDataPort.identifier}();
                |${genCppReceivedLog(inDataPort, inDataPort.identifier)}"""
        }
      }
    }

    var timeTriggered: ST =
      if (hasHandlers)
        st"""void ${nodeName}::timeTriggered()
            |{
            |    // Runs every period, never at the same time as a handle_<port> method.  Events are not
            |    // readable here: each is delivered to its handler, which can save what is needed here in
            |    // a member variable.
          """
      else
        st"""void ${nodeName}::timeTriggered()
            |{
            |    // Handle communication
          """

    if (inDataPorts.size > 0) {
      timeTriggered =
        st"""${timeTriggered}
            |    ${exampleUsage}
          """
    }

    if (examplePublishers.nonEmpty) {
      timeTriggered =
        st"""${timeTriggered}
            |    // Example publishing messages
            |    ${(examplePublishers, "\n")}"""
    }

    timeTriggered =
      st"""${timeTriggered}
          |}
        """

    return timeTriggered
  }

  def genCppTimeTriggeredTimerHeader(): ST = {
    val timer: ST =
      st"rclcpp::TimerBase::SharedPtr periodTimer_;"
    return timer
  }

  def genCppTimeTriggeredTimer(nodeName: String, component: AadlThread, reporter: Reporter): ST = {
    val periodNs = RosUtil.periodNs(component, reporter)

    val timer: ST =
      st"""periodTimer_ = this->create_wall_timer(std::chrono::nanoseconds(${periodNs}),
          |    [this]() { timeTriggeredCaller(); }, ${callback_group_name});
          |if (testMode_) {
          |    periodTimer_->cancel();  // test mode: no timer fires (the test API calls the period's dispatch)
          |}"""
    return timer
  }

  def genCppTimeTriggeredTimerStrict(nodeName: String, component: AadlThread, reporter: Reporter): ST = {
    val periodNs = RosUtil.periodNs(component, reporter)

    val timer: ST =
      st"""periodTimer_ = this->create_wall_timer(std::chrono::nanoseconds(${periodNs}),
          |    std::bind(&${nodeName}::timeTriggeredCaller, this), ${callback_group_name});
          |if (testMode_) {
          |    periodTimer_->cancel();  // test mode: no timer fires (the test API calls the period's dispatch)
          |}"""
    return timer
  }

  def genCppTimeTriggeredCallerHeader(): ST = {
    val timeTriggeredHeader: ST =
      st"""void timeTriggeredCaller();"""
    return timeTriggeredHeader
  }

  // The periodic composition (the timer's callback, and a synchronous operation called with no lock held): one
  // dispatch at a time; every in port received; the entry point; the events consumed (data values persist);
  // the outputs released
  def genCppTimeTriggeredCaller(nodeName: String, inPorts: ISZ[String], eventPorts: ISZ[String]): ST = {
    val ports: ISZ[String] = for (p <- inPorts) yield s"InPort::in_${p}"
    val events: ISZ[String] = for (p <- eventPorts) yield s"InPort::in_${p}"
    val consume: ST =
      if (events.isEmpty) st""
      else
        st"""{
            |    // The period's events are consumed: an event is seen by one period only
            |    std::lock_guard<std::mutex> lock(${state_mutex_name});
            |    clearEvents({${(events, ", ")}});
            |    HAMR_HOOK("CLEAR", "tick", hamr_hook_queues());
            |}
            |
            |"""
    val timeTriggered: ST =
      st"""void ${nodeName}::timeTriggeredCaller() {
          |    // One dispatch at a time: the callback group is Reentrant, so a period shorter than
          |    // the entry point would otherwise re-enter this concurrently.
          |    HAMR_HOOK("DISPATCH_ATTEMPT", "tick");
          |    std::lock_guard<std::mutex> dispatch(${dispatch_mutex_name});
          |    HAMR_HOOK("DISPATCH_BEGIN", "tick");
          |
          |    {
          |        std::lock_guard<std::mutex> lock(${state_mutex_name});
          |        HAMR_HOOK("ACQUIRE_BEFORE", "tick", hamr_hook_queues());
          |        receiveInputs({${(ports, ", ")}});
          |        HAMR_HOOK("ACQUIRE_AFTER", "tick", hamr_hook_queues());
          |    }
          |
          |    invoke_timeTriggered();
          |
          |    ${consume}sendOutputs();
          |    HAMR_HOOK("DISPATCH_END", "tick");
          |}
        """
    return timeTriggered
  }

  // A lax periodic node's timer callback.  The callback group is Reentrant, so a tick can come while the previous
  // dispatch still runs: one dispatch at a time, without blocking (a tick that finds one running is skipped and
  // logged, so it never replaces the events the running dispatch reads).  The running dispatch is a flag, not a
  // mutex: a test's tick nested in the running one (from an observer) is on that dispatch's thread, where trying
  // a mutex it holds is undefined; the flag is released on an exception too.  The hand-over: every held event is
  // taken (moved out of its holder) under holder_mutex_ at the start; get_<event port> reads the taken copy;
  // an event arriving during the dispatch stays held for the next one.  Data holders are read as they are.
  // Returns whether it dispatched (false: the tick was skipped).
  def genCppTimeTriggeredCallerLax(nodeName: String, eventPorts: ISZ[String]): ST = {
    val takes: ISZ[ST] = for (p <- eventPorts) yield st"${p}_taken = std::move(${p}_msg_holder);"
    val drops: ISZ[ST] = for (p <- eventPorts) yield st"${p}_taken.reset();"
    val handOver: ST =
      if (eventPorts.isEmpty) st""
      else
        st"""{
            |    // The hand-over (a moved-from holder is empty)
            |    std::lock_guard<std::mutex> lock(${holder_mutex_name});
            |    ${(takes, "\n")}
            |}
            |"""
    val drop: ST =
      if (eventPorts.isEmpty) st""
      else
        st"""// The taken events are this dispatch's only
            |${(drops, "\n")}
            |"""
    return st"""bool ${nodeName}::timeTriggeredCaller() {
               |    HAMR_HOOK("DISPATCH_ATTEMPT", "tick");
               |    bool idle = false;
               |    if (!${tick_running_name}.compare_exchange_strong(idle, true, std::memory_order_acquire)) {
               |        HAMR_HOOK("SKIP_TICK");
               |        if (${skipped_tick_log_name}.allow()) {
               |            RCLCPP_WARN(this->get_logger(), "timeTriggered is still running: this period's dispatch is skipped");
               |        }
               |        return false;
               |    }
               |    struct Running {
               |        std::atomic<bool> &running;
               |        ~Running() {
               |            running.store(false, std::memory_order_release);
               |        }
               |    } running{${tick_running_name}};
               |    HAMR_HOOK("DISPATCH_BEGIN", "tick");
               |    ${handOver}HAMR_HOOK("PRE", "tick");
               |    testObserve(false, "timeTriggered");
               |    timeTriggered();
               |    testObserve(true, "timeTriggered");
               |    HAMR_HOOK("POST", "tick");
               |    ${drop}HAMR_HOOK("DISPATCH_END", "tick");
               |    return true;
               |}
               |"""
  }

  // The outPortTupleVector is a vector of tuples, each tuple containing pointers to the port's out application queue,
  // out infrastructure queue, and put_portName method.
  def genCppOutPortTupleVectorHeader(nodeName: String): ST = {
    val vector: ST =
      st"std::vector<std::tuple<std::queue<MsgType>*, std::queue<MsgType>*, void (${nodeName}::*)(MsgType)>> outPortTupleVector;"
    return vector
  }

  def genCppOutPortTupleVector(nodeName: String, portNames: ISZ[String]): ST = {
    var tuples: ISZ[String] = IS()

    for (name <- portNames) {
      tuples = tuples :+ s"{&applicationOut_${name}, &infrastructureOut_${name}, &${nodeName}::sendOut_${name}}"
    }

    val vector: ST =
      st"""outPortTupleVector = {
          |    ${(tuples, ",\n")}
          |};
        """
    return vector
  }

  // The inPortTupleVector is a vector of tuples, each tuple containing pointers to the port's in infrastructure queue and
  // in application queue.  It only holds tuples of data ports.
  def genCppInDataPortTupleVectorHeader(): ST = {
    val vector: ST =
      st"std::vector<std::tuple<std::queue<MsgType>*, std::queue<MsgType>*>> inDataPortTupleVector;"
    return vector
  }

  def genCppInDataPortTupleVector(portNames: ISZ[String]): ST = {
    var tuples: ISZ[String] = IS()

    for (name <- portNames) {
      tuples = tuples :+ s"{&infrastructureIn_${name}, &applicationIn_${name}}"
    }

    val vector: ST =
      st"""inDataPortTupleVector = {
          |    ${(tuples, ",\n")}
          |};
        """
    return vector
  }


  //================================================
  //  Dispatch operations (strict; milestone 2 of doc/CppPythonTestingAndMonitoring-design.md)
  //================================================

  // The strict in ports (in model order), and which of them are event (or event data) ports
  @strictpure def strictInPorts(component: AadlThread): ISZ[AadlPort] =
    for (p <- generatedPorts(component) if p.direction == Direction.In) yield p

  @strictpure def strictInEventPorts(component: AadlThread): ISZ[AadlPort] =
    for (p <- strictInPorts(component) if !p.isInstanceOf[AadlDataPort]) yield p

  // A sporadic thread's dispatch triggers: its Dispatch_Trigger ports, or every event in port when the model
  // names none (as ART: Art.dispatchStatus, filtered by the bridge's dispatch triggers)
  def dispatchTriggers(component: AadlThread): ISZ[AadlPort] = {
    val events = strictInEventPorts(component)
    if (!PropertyUtil.hasProperty(component.component.properties, OsateProperties.THREAD_PROPERTIES__DISPATCH_TRIGGER)) {
      return events
    }
    var names: ISZ[String] = ISZ()
    for (v <- PropertyUtil.getPropertyValues(component.component.properties, OsateProperties.THREAD_PROPERTIES__DISPATCH_TRIGGER)) {
      v match {
        case r: ir.ReferenceProp => names = names :+ r.value.name(r.value.name.size - 1)
        case _ =>
      }
    }
    return for (p <- events if ISZOps(names).contains(p.identifier)) yield p
  }

  def genCppDispatchOperationsHeader(component: AadlThread): ST = {
    val inPorts = strictInPorts(component)
    val events = strictInEventPorts(component)
    val enumerators: ISZ[String] = for (p <- inPorts) yield s"in_${p.identifier}"
    val stages: ISZ[ST] = for (p <- inPorts) yield st"void stage_${p.identifier}(MsgType msg);"
    // arrival numbers: a sporadic node's (pendingTriggers orders by them); a periodic node has none
    val seqs: ISZ[ST] =
      if (isSporadic(component))
        for (p <- events) yield st"""std::uint64_t seqIn_${p.identifier} = 0;  // the waiting event's
                                    |std::uint64_t heldSeqIn_${p.identifier} = 0;  // the frozen event's"""
      else ISZ()
    val sporadicOps: ST =
      if (isSporadic(component)) {
        val invokes: ISZ[ST] = for (p <- events) yield st"void invoke_${p.identifier}();"
        val dispatches: ISZ[ST] = for (p <- dispatchTriggers(component)) yield st"bool dispatch_${p.identifier}();"
        st"""// The frozen dispatch triggers (receiveInputs moved their events to the application queues), in ART's
            |// dispatch order: ports with an Urgency first, higher urgency first; then the frozen events' arrival
            |// numbers.  The triggers are the model's Dispatch_Trigger ports, or every event in port when it names
            |// none.
            |std::vector<InPort> pendingTriggers();
            |
            |// The entry point of an event port, on its held event (production invokes only the triggers')
            |${(invokes, "\n")}
            |void invoke(InPort port);
            |
            |// The compositions, each a synchronous operation called with no lock held: a dispatch trigger's
            |// production dispatch (accept_<port> runs it on a thread of its own per arrival; the other event
            |// ports' waiting events are frozen with the trigger's and consumed by it), and ART's sporadic
            |// dispatch (every waiting event frozen at once, the triggers' entry points in pendingTriggers order,
            |// one release of the outputs; its name cannot clash with a port's dispatch_<port>).  Each returns
            |// whether an entry point ran (false: the early exit, no event was waiting).
            |${(dispatches, "\n")}
            |bool dispatchArt();"""
      } else {
        st"""// The entry point of the period (the composition is timeTriggeredCaller)
            |void invoke_timeTriggered();"""
      }
    return st"""//=================================================
               |//  D i s p a t c h   o p e r a t i o n s
               |//=================================================
               |// The steps a dispatch is made of; the compositions, and tests, are built from them.  stage_,
               |// receiveInputs, pendingTriggers and clearEvents expect the caller to hold state_mutex_; invoke_
               |// expects it not to (an entry point is user code, which takes it); sendOutputs and the
               |// compositions take the locks they need.
               |enum class InPort { ${(enumerators, ", ")} };
               |// A port's queues, and (sporadic event ports) its waiting and frozen events' arrival numbers
               |struct PortQueues {
               |    std::queue<MsgType>* infrastructure;
               |    std::queue<MsgType>* application;
               |    std::uint64_t* seq;
               |    std::uint64_t* heldSeq;
               |};
               |PortQueues queuesOf(InPort port);
               |
               |// An arrival: into the port's infrastructure queue; an event also gets the next arrival number
               |${(stages, "\n")}
               |
               |// Freezes the inputs: every data port's value (inDataPortTupleVector) copied, then the given ports'
               |// waiting values moved, to the application queues (an event's arrival number frozen with it);
               |// returns the given ports whose application queue then holds a value.  A periodic node passes
               |// every in port, data ports too.
               |std::vector<InPort> receiveInputs(const std::vector<InPort>& ports);
               |
               |// Consumes the given ports' frozen values (meant for event ports)
               |void clearEvents(const std::vector<InPort>& ports);
               |
               |${sporadicOps}
               |
               |${if (isSporadic(component)) st"// Arrival numbers (stage_<event port>), for pendingTriggers\nstd::uint64_t arrivalSeq_ = 0;" else st""}
               |${(seqs, "\n")}"""
  }

  // An in port's staging (a sporadic node's event also gets the next arrival number)
  @strictpure def genCppStage(nodeName: String, p: AadlPort, sporadic: B): ST =
    if (sporadic && !p.isInstanceOf[AadlDataPort])
      st"""void ${nodeName}::stage_${p.identifier}(MsgType msg) {
          |    enqueue(infrastructureIn_${p.identifier}, msg);
          |    seqIn_${p.identifier} = ++arrivalSeq_;
          |}
          |"""
    else
      st"""void ${nodeName}::stage_${p.identifier}(MsgType msg) {
          |    enqueue(infrastructureIn_${p.identifier}, msg);
          |}
          |"""

  // queuesOf's case for an in port (arrival numbers only for a sporadic node's event ports)
  @strictpure def genCppQueuesOfCase(p: AadlPort, sporadic: B): ST =
    if (sporadic && !p.isInstanceOf[AadlDataPort])
      st"case InPort::in_${p.identifier}: return {&infrastructureIn_${p.identifier}, &applicationIn_${p.identifier}, &seqIn_${p.identifier}, &heldSeqIn_${p.identifier}};"
    else
      st"case InPort::in_${p.identifier}: return {&infrastructureIn_${p.identifier}, &applicationIn_${p.identifier}, nullptr, nullptr};"

  // pendingTriggers' entry for a dispatch trigger holding a frozen event: its urgency, if it has one, and the
  // frozen event's arrival number
  def genCppWaitingTrigger(p: AadlPort): ST = {
    val urgency: Option[Z] = PropertyUtil.getUnitPropZ(p.feature.properties, OsateProperties.THREAD_PROPERTIES__URGENCY)
    val urgent: String = if (urgency.nonEmpty) "true" else "false"
    return st"""if (!applicationIn_${p.identifier}.empty()) {
        |    waiting.push_back({InPort::in_${p.identifier}, ${urgent}, ${urgency.getOrElse(0)}, heldSeqIn_${p.identifier}});
        |}"""
  }

  // An event port's operations: invoke_<port> and, for a dispatch trigger, the production dispatch_<port>, which
  // also freezes the waiting events of the event ports that are not triggers (others) and consumes them
  def genCppEventPortOperations(nodeName: String, p: AadlPort, isTrigger: B, others: ISZ[AadlPort]): ST = {
    val n = p.identifier
    val invoke: ST = genCppInvokeEventPort(nodeName, p)
    if (!isTrigger) {
      return invoke
    }
    val otherList: ISZ[String] = for (o <- others) yield s"InPort::in_${o.identifier}"
    val acquire: ST =
      if (others.isEmpty) st"held = receiveInputs({InPort::in_${n}});"
      else
        st"""held = receiveInputs({InPort::in_${n}});
            |if (!held.empty()) {
            |    // The other event ports (not dispatch triggers) wait for a trigger: their events are frozen with
            |    // this one and consumed by this dispatch
            |    const std::vector<InPort> others = receiveInputs({${(otherList, ", ")}});
            |    held.insert(held.end(), others.begin(), others.end());
            |}"""
    val doc: ST =
      if (others.isEmpty)
        st"""// The production dispatch of event port ${n}: one dispatch at a time (${dispatch_mutex_name}); the
            |// port's event and every data port's value frozen; an early exit when an earlier dispatch took
            |// the event; the entry point; the frozen events consumed; the outputs released."""
      else
        st"""// The production dispatch of event port ${n}: one dispatch at a time (${dispatch_mutex_name}); the
            |// port's event, the other event ports' waiting events and every data port's value frozen; an
            |// early exit when an earlier dispatch took the event; the entry point; the frozen events
            |// consumed; the outputs released."""
    return st"""${invoke}
        |${doc}
        |bool ${nodeName}::dispatch_${n}() {
        |    // One dispatch at a time.  This is what the old single mutex_ achieved by being
        |    // held for the whole dispatch; it is kept separate so that the state lock can be
        |    // released around the entry point.
        |    HAMR_HOOK("DISPATCH_ATTEMPT", "${n}");
        |    std::lock_guard<std::mutex> dispatch(${dispatch_mutex_name});
        |    HAMR_HOOK("DISPATCH_BEGIN", "${n}");
        |
        |    std::vector<InPort> held;
        |    {
        |        std::lock_guard<std::mutex> lock(${state_mutex_name});
        |        HAMR_HOOK("ACQUIRE_BEFORE", "${n}", hamr_hook_queues());
        |        ${acquire}
        |        HAMR_HOOK("ACQUIRE_AFTER", "${n}", hamr_hook_queues());
        |        if (held.empty()) {
        |            HAMR_HOOK("EARLY_EXIT", "${n}");
        |            return false;
        |        }
        |    }
        |
        |    invoke_${n}();
        |
        |    {
        |        std::lock_guard<std::mutex> lock(${state_mutex_name});
        |        clearEvents(held);
        |        HAMR_HOOK("CLEAR", "${n}", hamr_hook_queues());
        |    }
        |
        |    sendOutputs();
        |    HAMR_HOOK("DISPATCH_END", "${n}");
        |    return true;
        |}
        |"""
  }

  // An event port's invoke_<port>
  @strictpure def genCppInvokeEventPort(nodeName: String, p: AadlPort): ST =
    st"""// The entry point of event port ${p.identifier} on its held event.  The caller holds ${dispatch_mutex_name}, not
        |// ${state_mutex_name}: the entry point is user code and calls put_<port>/get_<port>, which take that
        |// lock themselves.  The event stays held until clearEvents, because get_<port> reads it from there.
        |void ${nodeName}::invoke_${p.identifier}() {
        |    MsgType held;
        |    {
        |        std::lock_guard<std::mutex> lock(${state_mutex_name});
        |        if (applicationIn_${p.identifier}.empty()) {
        |            LOG_ERROR("invoke_${p.identifier}: no event held on port ${p.identifier}");
        |            testFailure("invoke_${p.identifier}: no event held on port ${p.identifier}");
        |            return;
        |        }
        |        held = applicationIn_${p.identifier}.front();
        |    }
        |    HAMR_HOOK("PRE", "${p.identifier}");
        |    testObserve(false, "${p.identifier}");
        |    handle_${p.identifier}_base(held);
        |    testObserve(true, "${p.identifier}");
        |    HAMR_HOOK("POST", "${p.identifier}");
        |}
        |"""

  // P3-10 of the 2c review: the release must precede the first dispatch, whose sendOutputs would otherwise merge the
  // initialization outputs into its own release
  @strictpure def genCppCompleteInitializationHeader(): ST =
    st"""// Releases the initialization entry point's outputs, as ART does after initialize.  The regenerated runner
        |// calls it once, after construction and before spinning (a later call does nothing); a custom main must
        |// call it before the node's first dispatch.  Delivery is volatile: a subscriber in another process that
        |// has not been discovered yet misses the release.
        |void completeInitialization();
        |
        |// Waits, at most timeout, until the publishers of every out port holding an initialization output have
        |// matched the model's subscribers (one per topic; with inverted topic bindings, the port's connection
        |// count), so that completeInitialization's volatile release reaches them; false on timeout.  The
        |// regenerated runner calls it just before completeInitialization.
        |bool awaitInitializationSubscribers(std::chrono::milliseconds timeout);"""

  // An out port holding an initialization output whose publishers have not all matched their subscribers yet
  def genCppPendingUnmatched(port: String, pubs: ISZ[(String, Z)]): ST = {
    val unmatched: ISZ[ST] = for (pub <- pubs) yield st"${pub._1}->get_subscription_count() < ${pub._2}u"
    return st"(pending_${port} && (${(unmatched, " || ")}))"
  }

  def genCppAwaitInitializationSubscribers(nodeName: String, waits: ISZ[(String, ISZ[(String, Z)])]): ST = {
    val connected: ISZ[(String, ISZ[(String, Z)])] = for (w <- waits if w._2.nonEmpty) yield w
    if (connected.isEmpty) {
      return st"""bool ${nodeName}::awaitInitializationSubscribers(std::chrono::milliseconds timeout) {
                 |    (void) timeout;  // no out port has a subscriber in the model
                 |    return true;
                 |}
                 |"""
    }
    val pendingVars: ISZ[ST] = for (w <- connected) yield st"bool pending_${w._1} = false;"
    val pendingSets: ISZ[ST] = for (w <- connected) yield st"pending_${w._1} = !applicationOut_${w._1}.empty();"
    val conds: ISZ[ST] = for (w <- connected) yield genCppPendingUnmatched(w._1, w._2)
    return st"""bool ${nodeName}::awaitInitializationSubscribers(std::chrono::milliseconds timeout) {
               |    // the out ports holding an initialization output (initialize has run; nothing else writes them yet)
               |    ${(pendingVars, "\n")}
               |    {
               |        std::lock_guard<std::mutex> lock(${state_mutex_name});
               |        ${(pendingSets, "\n")}
               |    }
               |    const auto deadline = std::chrono::steady_clock::now() + timeout;
               |    while (${(conds, " ||\n")}) {
               |        if (std::chrono::steady_clock::now() >= deadline) {
               |            return false;
               |        }
               |        std::this_thread::sleep_for(std::chrono::milliseconds(10));
               |    }
               |    return true;
               |}
               |"""
  }

  @strictpure def genCppCompleteInitialization(nodeName: String): ST =
    st"""void ${nodeName}::completeInitialization() {
               |    std::lock_guard<std::mutex> dispatch(${dispatch_mutex_name});
               |    {
               |        std::lock_guard<std::mutex> lock(${state_mutex_name});
               |        if (initializationCompleted_) {
               |            LOG_WARN("completeInitialization: already called; nothing is released");
               |            return;
               |        }
               |        initializationCompleted_ = true;
               |    }
               |    HAMR_HOOK("INIT_DONE");
               |    sendOutputs();
               |}
               |"""

  def genCppDispatchOperations(component: AadlThread, nodeName: String): ST = {
    val inPorts = strictInPorts(component)
    val events = strictInEventPorts(component)
    val cases: ISZ[ST] = for (p <- inPorts) yield genCppQueuesOfCase(p, isSporadic(component))
    val stages: ISZ[ST] = for (p <- inPorts) yield genCppStage(nodeName, p, isSporadic(component))
    val common: ST =
      st"""auto ${nodeName}::queuesOf(InPort port) -> PortQueues {
          |    switch (port) {
          |        ${(cases, "\n")}
          |    }
          |    return {nullptr, nullptr, nullptr, nullptr};
          |}
          |
          |${(stages, "\n")}
          |std::vector<${nodeName}::InPort> ${nodeName}::receiveInputs(const std::vector<InPort>& ports) {
          |    for (std::tuple<std::queue<MsgType>*, std::queue<MsgType>*> port : inDataPortTupleVector) {
          |        auto infrastructureQueue = std::get<0>(port);
          |        if (!infrastructureQueue->empty()) {
          |            auto msg = infrastructureQueue->front();
          |            enqueue(*std::get<1>(port), msg);
          |        }
          |    }
          |    std::vector<InPort> held;
          |    for (InPort port : ports) {
          |        PortQueues queues = queuesOf(port);
          |        if (!queues.infrastructure->empty()) {
          |            MsgType msg = queues.infrastructure->front();
          |            queues.infrastructure->pop();
          |            enqueue(*queues.application, msg);
          |            if (queues.seq != nullptr) {
          |                *queues.heldSeq = *queues.seq;
          |            }
          |        }
          |        if (!queues.application->empty()) {
          |            held.push_back(port);
          |        }
          |    }
          |    return held;
          |}
          |
          |void ${nodeName}::clearEvents(const std::vector<InPort>& ports) {
          |    for (InPort port : ports) {
          |        PortQueues queues = queuesOf(port);
          |        if (!queues.application->empty()) {
          |            queues.application->pop();
          |        }
          |    }
          |}
          |"""
    if (!isSporadic(component)) {
      return st"""${common}
                 |void ${nodeName}::invoke_timeTriggered() {
                 |    // Deliberately outside state_mutex_: timeTriggered is user code and calls
                 |    // put_<port>/get_<port>, which take that lock themselves.
                 |    HAMR_HOOK("PRE", "tick");
                 |    testObserve(false, "timeTriggered");
                 |    timeTriggered();
                 |    testObserve(true, "timeTriggered");
                 |    HAMR_HOOK("POST", "tick");
                 |}
                 |"""
    }
    val triggers = dispatchTriggers(component)
    val waiting: ISZ[ST] = for (p <- triggers) yield genCppWaitingTrigger(p)
    val eventList: ISZ[String] = for (p <- events) yield s"InPort::in_${p.identifier}"
    val invokeCases: ISZ[ST] = for (p <- events) yield
      st"case InPort::in_${p.identifier}: invoke_${p.identifier}(); return;"
    val dataCases: ISZ[ST] = for (p <- inPorts if p.isInstanceOf[AadlDataPort]) yield st"case InPort::in_${p.identifier}:"
    val triggerNames: ISZ[String] = for (t <- triggers) yield t.identifier
    val others: ISZ[AadlPort] = for (e <- events if !ISZOps(triggerNames).contains(e.identifier)) yield e
    val perPort: ISZ[ST] = for (p <- events) yield
      genCppEventPortOperations(nodeName = nodeName, p = p, isTrigger = ISZOps(triggerNames).contains(p.identifier),
        others = others)
    return st"""${common}
               |std::vector<${nodeName}::InPort> ${nodeName}::pendingTriggers() {
               |    // (port, whether it has an Urgency, the urgency, arrival number) of each trigger holding a frozen event
               |    struct Waiting { InPort port; bool urgent; long long urgency; std::uint64_t seq; };
               |    std::vector<Waiting> waiting;
               |    ${(waiting, "\n")}
               |    std::stable_sort(waiting.begin(), waiting.end(), [](const Waiting& x, const Waiting& y) {
               |        if (x.urgent != y.urgent) {
               |            return x.urgent;  // a port with an Urgency before one without
               |        }
               |        if (x.urgent && x.urgency != y.urgency) {
               |            return x.urgency > y.urgency;  // higher urgency first
               |        }
               |        return x.seq < y.seq;  // then arrival order
               |    });
               |    std::vector<InPort> ports;
               |    for (const Waiting& w : waiting) {
               |        ports.push_back(w.port);
               |    }
               |    return ports;
               |}
               |
               |${(perPort, "\n")}
               |void ${nodeName}::invoke(InPort port) {
               |    switch (port) {
               |        ${(invokeCases, "\n")}
               |        ${(dataCases, "\n")}
               |        default:
               |            LOG_ERROR("invoke: not an event port");
               |            return;
               |    }
               |}
               |
               |// ART's sporadic dispatch (a test's; production runs a trigger's dispatch_<port> per arrival): every
               |// event port's waiting event and every data port's value frozen at once; the dispatch triggers' entry
               |// points in pendingTriggers order (a non-trigger's event is frozen and consumed without one); one
               |// release.  Returns whether an entry point ran.
               |bool ${nodeName}::dispatchArt() {
               |    HAMR_HOOK("DISPATCH_ATTEMPT", "art");
               |    std::lock_guard<std::mutex> dispatch(${dispatch_mutex_name});
               |    HAMR_HOOK("DISPATCH_BEGIN", "art");
               |
               |    std::vector<InPort> triggers;
               |    std::vector<InPort> held;
               |    {
               |        std::lock_guard<std::mutex> lock(${state_mutex_name});
               |        HAMR_HOOK("ACQUIRE_BEFORE", "art", hamr_hook_queues());
               |        held = receiveInputs({${(eventList, ", ")}});
               |        triggers = pendingTriggers();
               |        HAMR_HOOK("ACQUIRE_AFTER", "art", hamr_hook_queues());
               |        if (held.empty()) {
               |            HAMR_HOOK("EARLY_EXIT", "art");
               |            return false;
               |        }
               |    }
               |
               |    for (InPort port : triggers) {
               |        invoke(port);
               |    }
               |
               |    {
               |        std::lock_guard<std::mutex> lock(${state_mutex_name});
               |        clearEvents(held);
               |        HAMR_HOOK("CLEAR", "art", hamr_hook_queues());
               |    }
               |
               |    sendOutputs();
               |    HAMR_HOOK("DISPATCH_END", "art");
               |    return !triggers.empty();
               |}
               |"""
  }

  // The base class's test-mode members (test/<node>_test_api.hpp uses them): the mode, latched at construction from
  // the hamr::ConstructionGuard; the captures of the outputs (the capturing sink: sendOut_<port> when strict,
  // put_<port> when lax); the recorded component failures; the observation points
  def genCppTestModeMembersHeader(testApiHeader: String, captureVars: ISZ[ST], strict: B): ST = {
    val mode: ST =
      if (strict)
        st"""// Latched from the hamr::ConstructionGuard when the node is constructed.  In test mode the outputs are
            |// captured instead of published, a dispatch request does nothing, and component failures are
            |// recorded.  The test API drives the node: ${testApiHeader}"""
      else
        st"""// Latched from the hamr::ConstructionGuard when the node is constructed.  In test mode the outputs are
            |// captured instead of published.  The test API drives the node: ${testApiHeader}"""
    val failures: ST =
      if (strict) st"absent get_, invoke_ with no event, and the test API's"
      else st"the test API's: a lax node's own code records none"
    return st"""//=================================================
               |//  T e s t   m o d e
               |//=================================================
               |${mode}
               |const bool testMode_;
               |// Guards the captures and the failures; a leaf lock (nothing else is taken while it is held, apart from
               |// the dispatch hooks' own lock in a hook build)
               |std::mutex ${test_mutex_name};
               |// The component failures recorded in test mode (${failures})
               |std::vector<std::string> testFailures_;
               |// The test API's observation points, called with false before an entry point and true after it, and
               |// the entry point (an event port's name, or timeTriggered)
               |std::function<void(bool, const char *)> testObserver_;
               |${(captureVars, "\n")}
               |
               |void testFailure(const std::string& what) {
               |    if (testMode_) {
               |        std::lock_guard<std::mutex> lock(${test_mutex_name});
               |        testFailures_.push_back(what);
               |        HAMR_HOOK("FAIL", what.c_str());
               |    }
               |}
               |
               |void testObserve(bool post, const char *entry) {
               |    if (testObserver_) {
               |        testObserver_(post, entry);
               |    }
               |}"""
  }

  def genCppBaseNodeHeaderFile(packageName: String, component: AadlThread, connectionMap: Map[ISZ[String], ISZ[ISZ[String]]],
                               datatypeMap: Map[AadlType, Ros2Datatype], hasEnumConverter: B,
                               strictAADLMode: B, invertTopicBinding: B,
                               reporter: Reporter): (ISZ[String], ST, B, ISZ[Marker]) = {
    val nodeName = s"${genNodeName(component)}_base"
    val fileName = genCppNodeSourceHeaderName(nodeName)

    var subscriptionHeaders: ISZ[ST] = IS()
    var publisherHeaders: ISZ[ST] = IS()
    var putMethodHeaders: ISZ[ST] = IS()
    var subscriptionHandlerHeaders: ISZ[ST] = IS()
    var inMsgVars: ISZ[ST] = IS()
    // Lax mode: some input is stored in a <port>_msg_holder, so the node needs holder_mutex_
    var hasMsgHolders: B = F
    var outMsgVars: ISZ[ST] = IS()
    var subscriptionMessageAcceptorHeaders: ISZ[ST] = IS()
    var subscriptionMessageGetterHeaders: ISZ[ST] = IS()
    var strictPublisherHeaders: ISZ[ST] = IS()
    var msgTypes: ISZ[String] = IS()
    var dataPortInitializerHeaders: ISZ[ST] = IS()
    var msgToStringMacro: ST = st""
    // a lax periodic node's taken events (timeTriggeredCaller's hand-over)
    var laxTakenVars: ISZ[ST] = IS()
    val triggerNames: ISZ[String] = for (t <- dispatchTriggers(component)) yield t.identifier
    // test mode: each out port's captured outputs
    var captureVars: ISZ[ST] = IS()

    for (p <- generatedPorts(component)) {
      val portDatatype: String = genPortDatatype(p, packageName, datatypeMap, reporter)
      if (!ISZOps(msgTypes).contains(portDatatype)) {
        msgTypes = msgTypes :+ portDatatype
      }
      if (p.direction == Direction.Out) {
        captureVars = captureVars :+ st"std::vector<${portDatatype}> captured_${p.identifier};"
      }
      if (strictAADLMode) {
        if (p.direction == Direction.In) {
          if (p.isInstanceOf[AadlDataPort]) {
            dataPortInitializerHeaders = dataPortInitializerHeaders :+
              genCppDataPortInitializerHeaderStrict(p, portDatatype)
          }

          if (invertTopicBinding) {
            if (connectionMap.get(p.path).nonEmpty) {
              val outputPorts = connectionMap.get(p.path).get
              subscriptionHeaders = subscriptionHeaders :+ genCppTopicSubscriptionVarHeader(p, portDatatype, getPortNames(outputPorts))
            }
            else {
              // In ports with no connections should still subscribe to a topic (for other non-generated components
              // to publish to, for example)
              subscriptionHeaders = subscriptionHeaders :+ genCppTopicSubscriptionVarHeader(p, portDatatype, getPortNames(IS(p.path.toISZ)))
            }
          }
          else {
            subscriptionHeaders = subscriptionHeaders :+ genCppTopicSubscriptionVarHeader(p, portDatatype, getPortNames(IS(p.path.toISZ)))
          }
          subscriptionMessageAcceptorHeaders = subscriptionMessageAcceptorHeaders :+
            genCppMessageAcceptorHeader(p, portDatatype)

          inMsgVars = inMsgVars :+ genCppInfrastructureInQueue(p)
          inMsgVars = inMsgVars :+ genCppApplicationInQueue(p)
          if (!p.isInstanceOf[AadlDataPort] && isSporadic(component)) {
            subscriptionHandlerHeaders = subscriptionHandlerHeaders :+
              genCppSubscriptionHandlerVirtualHeaderStrict(p, portDatatype)
            subscriptionHandlerHeaders = subscriptionHandlerHeaders :+
              genCppSubscriptionHandlerBaseSporadicHeader(p)
          }
          // a getter for every in port but a sporadic node's dispatch triggers (their handlers get the event)
          if (p.isInstanceOf[AadlDataPort] || !isSporadic(component) || !ISZOps(triggerNames).contains(p.identifier)) {
            subscriptionMessageGetterHeaders = subscriptionMessageGetterHeaders :+ genCppGetApplicationInValueHeader(p, portDatatype)
            subscriptionMessageGetterHeaders = subscriptionMessageGetterHeaders :+ genCppHasApplicationInValueHeader(p)
            inMsgVars = inMsgVars :+ genCppAbsentGetThrottle(p)
          }
        }
        else {
          outMsgVars = outMsgVars :+ genCppInfrastructureOutQueue(p)
          outMsgVars = outMsgVars :+ genCppApplicationOutQueue(p)
          strictPublisherHeaders = strictPublisherHeaders :+ genCppTopicPublishMethodHeaderStrict(p)
          putMethodHeaders = putMethodHeaders :+ genCppPutMsgMethodHeader(p, portDatatype)
          if (invertTopicBinding) {
            publisherHeaders = publisherHeaders :+ genCppTopicPublisherVarHeader(p, portDatatype, getPortNames(IS(p.path.toISZ)))
          }
          else {
            if (connectionMap.get(p.path).nonEmpty) {
              val inputPorts = connectionMap.get(p.path).get
              publisherHeaders = publisherHeaders :+ genCppTopicPublisherVarHeader(p, portDatatype, getPortNames(inputPorts))
            }
            else {
              // Out ports with no connections should still publish to a topic (for other non-generated components
              // to subscribe to, for example)
              publisherHeaders = publisherHeaders :+ genCppTopicPublisherVarHeader(p, portDatatype, getPortNames(IS(p.path.toISZ)))
            }
          }
        }
      }
      else {
        if (p.direction == Direction.In) {
          if (p.isInstanceOf[AadlDataPort]) {
            dataPortInitializerHeaders = dataPortInitializerHeaders :+
              genCppDataPortInitializerHeader(p, portDatatype)
          }

          if (invertTopicBinding) {
            if (connectionMap.get(p.path).nonEmpty) {
              val outputPorts = connectionMap.get(p.path).get
              subscriptionHeaders = subscriptionHeaders :+ genCppTopicSubscriptionVarHeader(p, portDatatype, getPortNames(outputPorts))
            }
            else {
              // In ports with no connections should still subscribe to a topic (for other non-generated components
              // to publish to, for example)
              subscriptionHeaders = subscriptionHeaders :+ genCppTopicSubscriptionVarHeader(p, portDatatype, getPortNames(IS(p.path.toISZ)))
            }
          }
          else {
            subscriptionHeaders = subscriptionHeaders :+ genCppTopicSubscriptionVarHeader(p, portDatatype, getPortNames(IS(p.path.toISZ)))
          }
          if (component.dispatchesOnArrival() && !p.isInstanceOf[AadlDataPort]) {
            subscriptionHandlerHeaders = subscriptionHandlerHeaders :+
              genCppSubscriptionHandlerVirtualHeader(p, portDatatype)
          }
          else {
            subscriptionHandlerHeaders = subscriptionHandlerHeaders :+
              genCppStoringHandlerHeader(p, portDatatype)
            inMsgVars = inMsgVars :+ genCppSubscriptionMessageVar(p, portDatatype)
            hasMsgHolders = T
            subscriptionMessageGetterHeaders = subscriptionMessageGetterHeaders :+ genCppGetSubscriptionMessageHeader(p, portDatatype)
            if (!isSporadic(component) && !p.isInstanceOf[AadlDataPort]) {
              laxTakenVars = laxTakenVars :+ st"${portDatatype}::SharedPtr ${p.identifier}_taken;  // the event this dispatch took"
            }
          }
        }
        else {
          if (invertTopicBinding) {
            publisherHeaders = publisherHeaders :+ genCppTopicPublisherVarHeader(p, portDatatype, getPortNames(IS(p.path.toISZ)))
            putMethodHeaders = putMethodHeaders :+ genCppPutMsgMethodHeader(p, portDatatype)
          }
          else {
            if (connectionMap.get(p.path).nonEmpty) {
              val inputPorts = connectionMap.get(p.path).get
              publisherHeaders = publisherHeaders :+ genCppTopicPublisherVarHeader(p, portDatatype, getPortNames(inputPorts))
              putMethodHeaders = putMethodHeaders :+ genCppPutMsgMethodHeader(p, portDatatype)
            }
            else {
              // Out ports with no connections should still publish to a topic
              publisherHeaders = publisherHeaders :+ genCppTopicPublisherVarHeader(p, portDatatype, getPortNames(IS(p.path.toISZ)))
              putMethodHeaders = putMethodHeaders :+ genCppPutMsgMethodHeader(p, portDatatype)
            }
          }
        }
      }
    }

    if (subscriptionHeaders.size > 0) {
      subscriptionHeaders = subscriptionHeaders :+ st""
    }

    // the messages of the ports, and of the GUMBO state variables (strict C++), which no port of the node may carry
    // (they are not in MsgType, the ports' variant)
    var includeTypes: ISZ[String] = msgTypes
    if (strictAADLMode) {
      for (sv <- stateVarDecls(component, packageName, datatypeMap, reporter) if !ISZOps(includeTypes).contains(sv._2)) {
        includeTypes = includeTypes :+ sv._2
      }
    }
    val typeIncludes: ISZ[ST] = genCppHeaderFileMsgTypeIncludes(includeTypes)
    var stdIncludes: ST =
      st"""#include <queue>
          |#include <sstream>"""

    if (strictAADLMode) {
      stdIncludes =
        st"""${stdIncludes}
            |#include <vector>
            |#include <variant>
            |#include <mutex>
            |#include <utility>
            |#include <algorithm>
            |#include <cstdint>
            |#include <chrono>
            |#include <thread>
            |#include <functional>
            |#include <string>"""
    } else {
      stdIncludes =
        st"""${stdIncludes}
            |#include <mutex>
            |#include <utility>
            |#include <functional>
            |#include <string>
            |#include <vector>"""
    }

    val enumConverterInclude: ST = if (hasEnumConverter) st"""#include "${packageName}/base_headers/enum_converter.hpp"""" else st""
    val exampleTypesInclude: ST = st"""#include "${packageName}/base_headers/example_types.hpp""""
    val msgToStringBlockOpt = genCppMsgToStringBlock(component = component, packageName = packageName,
      datatypeMap = datatypeMap, hasEnumConverter = hasEnumConverter, reporter = reporter)
    // The printers are package-wide (message_to_string.hpp), so two nodes' headers can share a translation unit
    val msgToStringInclude: ST = if (msgToStringBlockOpt.nonEmpty) st"""#include "${packageName}/base_headers/message_to_string.hpp"""" else st""
    if (msgToStringBlockOpt.nonEmpty) {
      if (strictAADLMode) {
        msgToStringMacro = st"#define MESSAGE_TO_STRING(message) _messageToString(message).c_str()"
      } else {
        msgToStringMacro = st"#define MESSAGE_TO_STRING(message) _messageToString(*message).c_str()"
      }
    }

    var fileBody =
      st"""#pragma once
          |
          |#include "rclcpp/rclcpp.hpp"
          |${(typeIncludes, "\n")}
          |${(stdIncludes, "\n")}
          |${enumConverterInclude}
          |${exampleTypesInclude}
          |${msgToStringInclude}
          |#include "${packageName}/base_headers/hamr_ros2_support.hpp"
          |
          |${CommentTemplate.doNotEditComment_slash}
          |
          |class ${nodeName} : public rclcpp::Node
          |{
          |    // test code's access to the node's internals (milestone 2 of the testing design)
          |    friend class ${genNodeName(component)}_test_access;
          |
          |protected:"""

    if (strictAADLMode) {
      // A thread with no ports has no message types, and std::variant needs at least one
      // alternative; std::monostate stands in, so the (empty) port machinery still compiles
      val variantTypes: ISZ[String] = if (msgTypes.isEmpty) ISZ("std::monostate") else msgTypes
      fileBody =
        st"""${fileBody}
            |    using MsgType = std::variant<${(variantTypes, ", ")}>;
          """
    }

    fileBody =
      st"""${fileBody}
          |    ${nodeName}();
          |
          |    //=================================================
          |    //  C o m m u n i c a t i o n
          |    //=================================================
          |
          |    ${msgToStringMacro}
          |    #define LOG_INFO(...) RCLCPP_INFO(this->get_logger(), __VA_ARGS__)
          |    #define LOG_WARN(...) RCLCPP_WARN(this->get_logger(), __VA_ARGS__)
          |    #define LOG_ERROR(...) RCLCPP_ERROR(this->get_logger(), __VA_ARGS__)
          |
          |    ${(putMethodHeaders, "\n")}
        """

    if (subscriptionMessageGetterHeaders.size > 0) {
      fileBody =
        st"""${fileBody}
            |    ${(subscriptionMessageGetterHeaders, "\n")}
          """
    }

    if (dataPortInitializerHeaders.size > 0) {
      fileBody =
        st"""${fileBody}
            |    // Methods to be used to set initial values for data ports
            |    ${(dataPortInitializerHeaders, "\n")}
          """
    }

    val stateVars: ISZ[(String, String)] =
      if (strictAADLMode) stateVarDecls(component, packageName, datatypeMap, reporter) else ISZ()
    if (stateVars.nonEmpty) {
      val members: ISZ[ST] = for (sv <- stateVars) yield st"${sv._2} ${sv._1}{};"
      fileBody =
        st"""${fileBody}
            |    //=================================================
            |    //  G U M B O   S t a t e   V a r i a b l e s
            |    //=================================================
            |    // The thread's GUMBO state variables, which its contracts name: the entry points read and write them.
            |    // Each starts as the default-constructed message (zero, false, the first enum literal, empty strings and
            |    // unbounded arrays; element-wise in records and fixed arrays) until initialize sets it -- ART's example()
            |    // but for a Character (' ' in ART) and an unbounded array (one element in ART).  A member of the same name
            |    // in the node's class would hide one: the node's constructor file refuses it at compile time.
            |    ${(members, "\n")}
          """
    }

    if (strictAADLMode) {
      fileBody =
        st"""${fileBody}
            |public:
            |    ${genCppCompleteInitializationHeader()}
          """
    }

    fileBody =
      st"""${fileBody}
          |private:
          |    ${genCppCallbackGroupVarHeader()}
        """

    if (strictAADLMode) {
      if (subscriptionMessageAcceptorHeaders.size > 0) {
        fileBody =
          st"""${fileBody}
              |    ${(subscriptionMessageAcceptorHeaders, "\n")}
          """
      }

      fileBody =
        st"""${fileBody}
            |    // Methods for working with port queues
            |    ${genCppSendOutputsHeader()}
            |
            |    ${genCppEnqueueHeader()}
            |
            |    ${genCppDispatchOperationsHeader(component)}
          """
    }

    fileBody =
      st"""${fileBody}
          |    // SubscriptionOptions for assigning subscriptions to the callback group
          |    rclcpp::SubscriptionOptions ${subscription_options_name};
        """

    if (subscriptionHandlerHeaders.size > 0) {
      if (strictAADLMode) {
        fileBody =
          st"""${fileBody}
              |    ${genCppSubscriptionHandlerHeaderStrictS(nodeName, isSporadic(component))}"""
      }

      fileBody =
        st"""${fileBody}
            |
            |    //=================================================
            |    //  C o m p u t e    E n t r y    P o i n t
            |    //=================================================
            |    ${(subscriptionHandlerHeaders, "\n")}
          """
    }

    if (inMsgVars.size > 0) {
      fileBody =
        st"""${fileBody}
            |    ${(inMsgVars, "\n")}
          """
    }

    if (hasMsgHolders) {
      val holderComment: ST =
        if (component.isHybrid())
          st"""// Guards the holders above.  The callbacks of this node do not overlap, so this matters only
              |// if user code calls get_<port> from a thread of its own."""
        else if (laxTakenVars.nonEmpty)
          st"""// Guards the holders above: a subscription handler stores one while get_<port> may
              |// read it on another executor thread (the callback group is Reentrant), and
              |// timeTriggeredCaller takes the event holders at the start of a dispatch."""
        else
          st"""// Guards the holders above: a subscription handler stores one while get_<port> may
              |// read it on another executor thread (the callback group is Reentrant)."""
      fileBody =
        st"""${fileBody}
            |    ${holderComment}
            |    std::mutex ${holder_mutex_name};
          """
    }

    if (outMsgVars.size > 0) {
      fileBody =
        st"""${fileBody}
            |    ${(outMsgVars, "\n")}
            |
            |    ${(strictPublisherHeaders, "\n")}
          """
    }

    fileBody =
      st"""${fileBody}
          |    //=================================================
          |    //  C o m m u n i c a t i o n
          |    //=================================================
          |    ${(subscriptionHeaders ++ publisherHeaders, "\n")}
        """

    if (component.hasPeriodicDispatch()) {
      fileBody =
        st"""${fileBody}
            |    //=================================================
            |    //  C a l l b a c k   a n d   T i m e r
            |    //=================================================
            |    virtual void timeTriggered() = 0;
            |
            |    ${genCppTimeTriggeredTimerHeader()}
          """

      if (strictAADLMode) {
        fileBody =
          st"""${fileBody}
              |    ${genCppTimeTriggeredCallerHeader()}
          """
      } else {
        // the taken events; holder_mutex_, which guards the hand-over, is declared with the holders
        val holderLock: ST =
          if (laxTakenVars.isEmpty) st""
          else
            st"""${(laxTakenVars, "\n")}
                |"""
        fileBody =
          st"""${fileBody}
              |    // The timer's callback: one dispatch at a time (a tick that finds one running is skipped), the
              |    // held events handed over to it; returns whether it dispatched
              |    bool timeTriggeredCaller();
              |    ${holderLock}// Set while timeTriggeredCaller dispatches
              |    std::atomic<bool> ${tick_running_name}{false};
              |    hamr::LogThrottle ${skipped_tick_log_name}{std::chrono::milliseconds(10000)};
          """
      }
    }

    if (strictAADLMode) {
      fileBody =
        st"""${fileBody}
            |    // Used for thread locking
            |    // Guards the port queues.  Never held across the compute entry point -- user code
            |    // calls put_<port>/get_<port>, which take it themselves.
            |    std::mutex ${state_mutex_name};
            |
            |    // Held for the length of a dispatch so dispatches do not overlap.  The callback
            |    // group is Reentrant, so without this two arrivals on the same port could run the
            |    // entry point concurrently.
            |    std::mutex ${dispatch_mutex_name};
            |
            |    // Set by completeInitialization (under state_mutex_)
            |    bool initializationCompleted_ = false;
            |
            |    // Used by receiveInputs
            |    ${genCppInDataPortTupleVectorHeader()}"""

      fileBody =
        st"""${fileBody}
            |    // Used by sendOutputs
            |    ${genCppOutPortTupleVectorHeader(nodeName)}"""

      val hookQueues: ISZ[ST] =
        for (p <- generatedPorts(component) if p.direction == Direction.In) yield
          st"""hamr_hooks::queue(s, "${p.identifier}", infrastructureIn_${p.identifier}, applicationIn_${p.identifier});"""
      fileBody =
        st"""${fileBody}
            |
            |#ifdef HAMR_DISPATCH_HOOKS
            |    // The in ports' queues, for the dispatch hooks (hamr_ros2_support.hpp)
            |    std::string hamr_hook_queues() {
            |        std::string s;
            |        ${(hookQueues, "\n")}
            |        return s;
            |    }
            |#endif"""
    }

    val testModeMembers: ST = genCppTestModeMembersHeader(
      testApiHeader = s"${packageName}/test/${genNodeName(component)}_test_api.hpp", captureVars = captureVars,
      strict = strictAADLMode)
    // (a strict header's last section ends without a blank line, a lax one's with one)
    fileBody =
      if (strictAADLMode)
        st"""${fileBody}
            |
            |    ${testModeMembers}
            |};
          """
      else
        st"""${fileBody}
            |    ${testModeMembers}
            |};
          """

    val filePath: ISZ[String] = IS("src", packageName, "include", packageName, "base_headers", fileName)

    return (filePath, fileBody, T, IS())
  }

  def genCppBaseNodeCppFile(packageName: String, component: AadlThread, connectionMap: Map[ISZ[String], ISZ[ISZ[String]]],
                            datatypeMap: Map[AadlType, Ros2Datatype], strictAADLMode: B,
                            invertTopicBinding: B, reporter: Reporter): (ISZ[String], ST, B, ISZ[Marker]) = {
    val nodeName = s"${genNodeName(component)}_base"
    val fileName = genCppNodeSourceName(nodeName)

    var subscribers: ISZ[ST] = IS()
    var publishers: ISZ[ST] = IS()
    var subscriberMethods: ISZ[ST] = IS()
    var publisherMethods: ISZ[ST] = IS()
    var subscriptionMessageGetters: ISZ[ST] = IS()
    var eventPortHandlers: ISZ[ST] = IS()
    var dataPortInitializers: ISZ[ST] = IS()

    var outPortNames: ISZ[String] = IS()
    var inPortNames: ISZ[String] = IS()
    var strictPutMsgMethods: ISZ[ST] = IS()
    var strictSubscriptionMessageAcceptorMethods: ISZ[ST] = IS()
    var strictSubscriptionHandlerBaseMethods: ISZ[ST] = IS()
    var inDataPortNames: ISZ[String] = IS()
    var inEventPortNames: ISZ[String] = IS()
    // a lax periodic node's event ports (timeTriggeredCaller's hand-over)
    var laxEventPortNames: ISZ[String] = IS()
    val triggerNames: ISZ[String] = for (t <- dispatchTriggers(component)) yield t.identifier
    // strict: each out port's publishers and how many subscribers the model gives each (awaitInitializationSubscribers)
    var initWaits: ISZ[(String, ISZ[(String, Z)])] = IS()

    var hasInPorts = F
    for (p <- generatedPorts(component)) {
      val portDatatype: String = genPortDatatype(p, packageName, datatypeMap, reporter)
      if (strictAADLMode) {
        if (p.direction == Direction.In) {
          if (p.isInstanceOf[AadlDataPort]) {
            dataPortInitializers = dataPortInitializers :+ genCppDataPortInitializerStrict(p, nodeName, portDatatype)
          }

          if (invertTopicBinding) {
            if (connectionMap.get(p.path).nonEmpty) {
              val outputPorts = connectionMap.get(p.path).get
              val outputPortNames = getPortNames(outputPorts)

              subscribers = subscribers :+
                genCppTopicSubscriptionStrict(p, nodeName, portDatatype, outputPortNames)
            }
            else {
              // In ports with no connections should still subscribe to a topic
              subscribers = subscribers :+
                genCppTopicSubscriptionStrict(p, nodeName, portDatatype, getPortNames(IS(p.path.toISZ)))
            }
          }
          else {
            subscribers = subscribers :+
              genCppTopicSubscriptionStrict(p, nodeName, portDatatype, getPortNames(IS(p.path.toISZ)))
          }

          val isEvent: B = !p.isInstanceOf[AadlDataPort]
          val isTrigger: B = isSporadic(component) && isEvent && ISZOps(triggerNames).contains(p.identifier)
          strictSubscriptionMessageAcceptorMethods = strictSubscriptionMessageAcceptorMethods :+
            genCppMessageAcceptor(inPort = p, nodeName = nodeName, spawnsDispatch = isTrigger, portType = portDatatype)

          inPortNames = inPortNames :+ p.identifier
          if (isEvent) {
            inEventPortNames = inEventPortNames :+ p.identifier
          } else {
            inDataPortNames = inDataPortNames :+ p.identifier
          }
          if (isSporadic(component) && isEvent) {
            strictSubscriptionHandlerBaseMethods = strictSubscriptionHandlerBaseMethods :+
              genCppSubscriptionHandlerBaseSporadic(p, nodeName, portDatatype)
          }
          if (!isTrigger) {
            subscriptionMessageGetters = subscriptionMessageGetters :+ genCppGetApplicationInValue(p, nodeName, portDatatype)
          }

          hasInPorts = T
        }
        else {
          outPortNames = outPortNames :+ p.identifier
          if (invertTopicBinding) {
            publishers = publishers :+ genCppTopicPublisher(p, portDatatype, getPortNames(IS(p.path.toISZ)))
            publisherMethods = publisherMethods :+
              genCppTopicPublishMethodStrict(p, nodeName, portDatatype, getPortNames(IS(p.path.toISZ)))
          }
          else {
            if (connectionMap.get(p.path).nonEmpty) {
              val inputPorts = connectionMap.get(p.path).get
              val inputPortNames = getPortNames(inputPorts)
              publishers = publishers :+ genCppTopicPublisher(p, portDatatype, inputPortNames)
              publisherMethods = publisherMethods :+
                genCppTopicPublishMethodStrict(p, nodeName, portDatatype, inputPortNames)
            }
            else {
              // Out ports with no connections should still publish to a topic
              publishers = publishers :+ genCppTopicPublisher(p, portDatatype, getPortNames(IS(p.path.toISZ)))
              publisherMethods = publisherMethods :+
                genCppTopicPublishMethodStrict(p, nodeName, portDatatype, getPortNames(IS(p.path.toISZ)))
            }
          }
          strictPutMsgMethods = strictPutMsgMethods :+ genCppPutMsgMethodStrict(p, nodeName, portDatatype)
          initWaits = initWaits :+ ((p.identifier, initializationSubscribers(p, connectionMap, invertTopicBinding)))
        }
      }
      else {
        if (p.direction == Direction.In) {
          if (p.isInstanceOf[AadlDataPort]) {
            dataPortInitializers = dataPortInitializers :+ genCppDataPortInitializer(p, nodeName, portDatatype)
          }

          if (invertTopicBinding) {
            if (connectionMap.get(p.path).nonEmpty) {
              val outputPorts = connectionMap.get(p.path).get
              val outputPortNames = getPortNames(outputPorts)
              subscribers = subscribers :+ genCppTopicSubscription(p, nodeName, portDatatype, outputPortNames, component.dispatchesOnArrival())
            }
            else {
              // In ports with no connections should still subscribe to a topic
              subscribers = subscribers :+
                genCppTopicSubscription(p, nodeName, portDatatype, getPortNames(IS(p.path.toISZ)), component.dispatchesOnArrival())
            }
          }
          else {
            subscribers = subscribers :+
              genCppTopicSubscription(p, nodeName, portDatatype, getPortNames(IS(p.path.toISZ)), component.dispatchesOnArrival())
          }
          // Specifically for the event ports, not eventdata ports (no data to be handled), of a node that
          // arrivals dispatch; a periodic node stores an event like any other input
          if (isEventPort(portDatatype) && component.dispatchesOnArrival()) {
            eventPortHandlers = eventPortHandlers :+ genCppEventPortHandler(p, nodeName, portDatatype)
          }
          if (!component.dispatchesOnArrival() || p.isInstanceOf[AadlDataPort]) {
            val handOver: B = !component.dispatchesOnArrival() && !p.isInstanceOf[AadlDataPort]
            if (handOver) {
              laxEventPortNames = laxEventPortNames :+ p.identifier
            }
            subscriberMethods = subscriberMethods :+
              genCppSubscriptionHandlerPeriodic(inPort = p, nodeName = nodeName, portType = portDatatype, handOver = handOver)
            subscriptionMessageGetters = subscriptionMessageGetters :+
              genCppGetSubscriptionMessage(inPort = p, nodeName = nodeName, portType = portDatatype, handOver = handOver)
          }
          hasInPorts = T
        }
        else {
          if (invertTopicBinding) {
            publishers = publishers :+ genCppTopicPublisher(p, portDatatype, getPortNames(IS(p.path.toISZ)))
            publisherMethods = publisherMethods :+
              genCppTopicPublishMethod(p, nodeName, portDatatype, getPortNames(IS(p.path.toISZ)))
          }
          else {
            if (connectionMap.get(p.path).nonEmpty) {
              val inputPorts = connectionMap.get(p.path).get
              val inputPortNames = getPortNames(inputPorts)
              publishers = publishers :+ genCppTopicPublisher(p, portDatatype, inputPortNames)
              publisherMethods = publisherMethods :+
                genCppTopicPublishMethod(p, nodeName, portDatatype, inputPortNames)
            }
            else {
              // Out ports with no connections should still publish to a topic
              publishers = publishers :+ genCppTopicPublisher(p, portDatatype, getPortNames(IS(p.path.toISZ)))
              publisherMethods = publisherMethods :+
                genCppTopicPublishMethod(p, nodeName, portDatatype, getPortNames(IS(p.path.toISZ)))
            }
          }
        }
      }
    }

    var fileBody =
      st"""#include "${packageName}/base_headers/${nodeName}${cpp_src_node_header_name_suffix}"
          |
          |${CommentTemplate.doNotEditComment_slash}
          |
          |${nodeName}::${nodeName}() : Node(${genCppNodeCtorArgs(component)}), testMode_(hamr::ConstructionGuard::claim())
          |{
          |    ${genCppCallbackGroupVar(component)}"""

    if (hasInPorts) {
      fileBody =
        st"""${fileBody}
            |    ${subscription_options_name}.callback_group = ${callback_group_name};
          """
    }

    fileBody =
      st"""${fileBody}
          |    // Setting up connections
          |    ${(subscribers ++ publishers, "\n")}"""

    if (component.hasPeriodicDispatch()) {
      if (strictAADLMode) {
        fileBody =
          st"""${fileBody}
              |    // timeTriggeredCaller callback timer
              |    ${genCppTimeTriggeredTimerStrict(nodeName, component, reporter)}
            """
      }
      else {
        fileBody =
          st"""${fileBody}
              |    // timeTriggered callback timer
              |    ${genCppTimeTriggeredTimer(nodeName, component, reporter)}
            """
      }
    }

    if (strictAADLMode) {
      fileBody =
        st"""${fileBody}
            |    // Used by receiveInputs
            |    ${genCppInDataPortTupleVector(inDataPortNames)}"""

      fileBody =
        st"""${fileBody}
            |    // Used by sendOutputs
            |    ${genCppOutPortTupleVector(nodeName, outPortNames)}"""
    }

    fileBody =
      st"""${fileBody}
          |}
        """

    if (dataPortInitializers.size > 0) {
      fileBody =
        st"""${fileBody}
            |${(dataPortInitializers, "\n\n")}
          """
    }

    // eventPortHandlers too: a lax node that arrivals dispatch binds each event port's subscription to
    // event_handle_<port>, so those handlers must be emitted even when the node has nothing else for
    // this section -- no data inputs and no outputs, e.g. one that only receives events or event data
    if (subscriberMethods.size > 0 || publisherMethods.size > 0 || (strictAADLMode && subscribers.size > 0) ||
        eventPortHandlers.size > 0) {
      fileBody =
        st"""${fileBody}
            |//=================================================
            |//  C o m m u n i c a t i o n
            |//=================================================
          """

      if (strictSubscriptionMessageAcceptorMethods.size > 0) {
        fileBody =
          st"""${fileBody}
              |${(strictSubscriptionMessageAcceptorMethods, "\n")}"""
      }

      if (subscriberMethods.size > 0) {
        fileBody =
          st"""${fileBody}
              |${(subscriberMethods, "\n")}"""
      }

      if (subscriptionMessageGetters.size > 0) {
        fileBody =
          st"""${fileBody}
              |${(subscriptionMessageGetters, "\n")}"""
      }

      if (eventPortHandlers.size > 0) {
        fileBody =
          st"""${fileBody}
              |${(eventPortHandlers, "\n")}"""
      }

      if (strictSubscriptionHandlerBaseMethods.size > 0) {
        fileBody =
          st"""${fileBody}
              |${(strictSubscriptionHandlerBaseMethods, "\n")}"""
      }

      if (publisherMethods.size > 0) {
        fileBody =
          st"""${fileBody}
              |${(publisherMethods, "\n")}
              |${(strictPutMsgMethods, "\n")}"""
      }
    }

    if (strictAADLMode) {
      if (!isSporadic(component)) {
        fileBody =
          st"""${fileBody}
              |${genCppTimeTriggeredCaller(nodeName, inPortNames, inEventPortNames)}"""
      }

      fileBody =
        st"""${fileBody}
            |${genCppDispatchOperations(component, nodeName)}
            |${genCppCompleteInitialization(nodeName)}
            |${genCppAwaitInitializationSubscribers(nodeName, initWaits)}
            |${genCppEnqueue(nodeName)}
            |${genCppSendOutputs(nodeName)}"""
    }

    if (!strictAADLMode && !isSporadic(component)) {
      fileBody = st"${fileBody}${genCppTimeTriggeredCallerLax(nodeName, laxEventPortNames)}"
    }

    val filePath: ISZ[String] = IS("src", packageName, "src", "base_code", fileName)

    return (filePath, fileBody, T, IS())
  }

  def genCppUserNodeHeaderFile(packageName: String, component: AadlThread, datatypeMap: Map[AadlType, Ros2Datatype],
                               strictAADLMode: B, reporter: Reporter): (ISZ[String], ST, B, ISZ[Marker]) = {
    val nodeName = genNodeName(component)
    val fileName = genCppNodeSourceHeaderName(nodeName)

    var subscriptionHandlers: ISZ[ST] = IS()
    val triggerNames: ISZ[String] = for (t <- dispatchTriggers(component)) yield t.identifier
    if (component.dispatchesOnArrival()) {
      for (p <- generatedPorts(component)) {
        val portDatatype: String = genPortDatatype(p, packageName, datatypeMap, reporter)
        if (p.direction == Direction.In && !p.isInstanceOf[AadlDataPort]) {
          if (strictAADLMode && !ISZOps(triggerNames).contains(p.identifier)) {
            subscriptionHandlers = subscriptionHandlers :+
              st"""// ${p.identifier} is not a Dispatch_Trigger: production never calls this handler; a trigger's handler
                  |// reads the port's event with get_${p.identifier}() / has_${p.identifier}()
                  |${genCppSubscriptionHandlerHeaderStrict(p, portDatatype)}"""
          }
          else if (strictAADLMode) {
            subscriptionHandlers = subscriptionHandlers :+ genCppSubscriptionHandlerHeaderStrict(p, portDatatype)
          }
          else {
            subscriptionHandlers = subscriptionHandlers :+ genCppSubscriptionHandlerHeader(p, portDatatype)
          }
        }
      }
    }
    if (component.hasPeriodicDispatch()) {
      subscriptionHandlers = subscriptionHandlers :+ genCppTimeTriggeredMethodHeader()
    }

    var fileBody =
      st"""#pragma once
          |
          |#include "${packageName}/base_headers/${nodeName}_base${cpp_src_node_header_name_suffix}"
          |
          |${CommentTemplate.invertedMarkerComment_slash}
          |
          |class ${nodeName} : public ${nodeName}_base
          |{
          |    // test code's access to the node's internals (milestone 2 of the testing design)
          |    friend class ${nodeName}_test_access;
          |
          |public:
          |    ${nodeName}();
          |
          |private:
          |    //=================================================
          |    //  I n i t i a l i z e    E n t r y    P o i n t
          |    //=================================================
          |    void initialize();
        """

    if (subscriptionHandlers.size > 0) {
      // This header is regenerated, unlike the readme and the user file, so a thread that becomes Hybrid
      // in an existing workspace is explained here
      val entryPoints: ISZ[ST] =
        if (component.isHybrid())
          st"""// Hybrid thread: handle_<port> runs for each message on an event or event data port, and
              |// timeTriggered every period, one at a time.  Events have no get_<port>.  Define all of
              |// these in ${nodeName}_src.cpp; if this thread was not always Hybrid, some may be missing.""" +: subscriptionHandlers
        else subscriptionHandlers
      fileBody =
        st"""${fileBody}
            |    //=================================================
            |    //  C o m p u t e    E n t r y    P o i n t
            |    //=================================================
            |    ${(entryPoints, "\n")}
          """
    }

    val marker = BlockMarker(
      id = "Additions within these tags will be preserved when re-running Codegen",
      beginPrefix = "//",
      optBeginSuffix = None(),
      endPrefix = "//",
      optEndSuffix = None())

    fileBody =
      st"""${fileBody}
          |    //=================================================
          |    //  Include any additional declarations here
          |    //=================================================
          |    ${marker.beginMarker}
          |
          |    ${marker.endMarker}
          |};
          """

    val filePath: ISZ[String] = IS("src", packageName, "include", packageName, "user_headers", fileName)

    return (filePath, fileBody, T, IS(marker))
  }

  def genCppUserNodeCppFile(packageName: String, component: AadlThread, datatypeMap: Map[AadlType, Ros2Datatype],
                            hasConverterFiles: B, strictAADLMode: B, reporter: Reporter): (ISZ[String], ST, B, ISZ[Marker]) = {
    val nodeName = genNodeName(component)
    val fileName = genCppNodeSourceName(nodeName)
    var examplePublishers: ISZ[ST] = IS()
    var inDataPorts: ISZ[AadlPort] = IS()

    for (p <- generatedPorts(component)) {
      if (p.direction == Direction.Out) {
        examplePublishers = examplePublishers :+ genCppExamplePublisher(p, packageName, datatypeMap, reporter)
      }
      else if (p.direction == Direction.In && p.isInstanceOf[AadlDataPort]) {
        inDataPorts = inDataPorts :+ p
      }
    }

    var subscriptionHandlers: ISZ[ST] = IS()
    if (component.dispatchesOnArrival()) {
      var firstSubscriptionHandler: B = true
      val triggerNames: ISZ[String] = for (t <- dispatchTriggers(component)) yield t.identifier

      for (p <- generatedPorts(component)) {
        val portDatatype: String = genPortDatatype(p, packageName, datatypeMap, reporter)
        if (p.direction == Direction.In && !p.isInstanceOf[AadlDataPort]) {
          if (strictAADLMode && !ISZOps(triggerNames).contains(p.identifier)) {
            subscriptionHandlers = subscriptionHandlers :+
              st"""// ${p.identifier} is not a Dispatch_Trigger: production never calls this handler; a trigger's handler
                  |// reads the port's event with get_${p.identifier}() / has_${p.identifier}()
                  |${genCppSubscriptionHandlerSporadicStrict(p, nodeName, portDatatype)}"""
          } else if (strictAADLMode) {
            if (firstSubscriptionHandler) {
              subscriptionHandlers = subscriptionHandlers :+
                genCppSubscriptionHandlerSporadicStrictWithExamples(p, nodeName, portDatatype, inDataPorts,
                  packageName, datatypeMap, reporter)
              firstSubscriptionHandler = false
            } else {
              subscriptionHandlers = subscriptionHandlers :+
                genCppSubscriptionHandlerSporadicStrict(p, nodeName, portDatatype)
            }
          }
          else {
            if (firstSubscriptionHandler) {
              subscriptionHandlers = subscriptionHandlers :+
                genCppSubscriptionHandlerSporadicWithExamples(p, nodeName, portDatatype, inDataPorts,
                  packageName, datatypeMap, reporter)
              firstSubscriptionHandler = false
            } else {
              subscriptionHandlers = subscriptionHandlers :+
                genCppSubscriptionHandlerSporadic(p, nodeName, portDatatype)
            }
          }
        }
      }
    }
    if (component.hasPeriodicDispatch()) {
      subscriptionHandlers = subscriptionHandlers :+
        genCppTimeTriggeredMethod(nodeName, subscriptionHandlers.nonEmpty, inDataPorts, examplePublishers, packageName, datatypeMap,
          strictAADLMode, reporter)
    }

    var includeFiles: ST = st"#include \"${packageName}/user_headers/${nodeName}${cpp_src_node_header_name_suffix}\""

    if (hasConverterFiles) {
      includeFiles =
        st"""${includeFiles}
            |#include "${packageName}/base_headers/enum_converter.hpp""""
    }

    val inDataPortInitializers: ISZ[ST] = genCppUserDataPortInitializers(inDataPorts, packageName, datatypeMap, reporter)

    var fileBody =
      st"""${includeFiles}
          |
          |${CommentTemplate.safeToEditComment_slash}
          |
          |//=================================================
          |//  I n i t i a l i z e    E n t r y    P o i n t
          |//=================================================
          |void ${nodeName}::initialize()
          |{
          |    LOG_INFO("Initialize Entry Point invoked");
          |
          |    // Initialize the node"""

    if (inDataPortInitializers.size != 0) {
      fileBody =
        st"""${fileBody}
          |    // Optional: override the default-constructed values of the node's incoming data ports.
          |    // The generated constructor already gives every incoming data port a default value.
          |    ${(inDataPortInitializers, "\n")}"""
    }

    fileBody =
      st"""${fileBody}
          |}
          |
          |//=================================================
          |//  C o m p u t e    E n t r y    P o i n t
          |//=================================================
          |${(subscriptionHandlers, "\n")}
        """

    val filePath: ISZ[String] = IS("src", packageName, "src", "user_code", fileName)

    return (filePath, fileBody, F, IS())
  }

  def genCppUserDataPortInitializers(inDataPorts: ISZ[AadlPort], packageName: String,
                                           datatypeMap: Map[AadlType, Ros2Datatype], reporter: Reporter): ISZ[ST] = {
    var initializers: ISZ[ST] = IS()

    for (p <- inDataPorts) {
      val portDatatype = genPortDatatype(p, packageName, datatypeMap, reporter)
      val portName = p.identifier
      val initExpr = portExampleInit(p, s"${portDatatype}()", datatypeMap)

      initializers = initializers :+
        st"""${portDatatype} ${portName} = ${initExpr};
            |init_${portName}(${portName});
          """
    }

    return initializers
  }

  // An out port's publishers (the members genCppTopicPublisher creates) with the number of subscribers the model
  // gives each: none for an unconnected port; with inverted topic bindings one publisher, subscribed by every
  // connection's destination; otherwise one publisher per topic, each with (at least) one subscriber
  def initializationSubscribers(p: AadlPort, connectionMap: Map[ISZ[String], ISZ[ISZ[String]]],
                                invertTopicBinding: B): ISZ[(String, Z)] = {
    // (with inverted topic bindings connectionMap maps an in port to its sources, so the port's destinations are
    // the entries naming it)
    val destinations: ISZ[ISZ[String]] =
      if (invertTopicBinding) for (e <- connectionMap.entries if ISZOps(e._2).contains(p.path.toISZ)) yield e._1
      else connectionMap.get(p.path).getOrElse(ISZ())
    val connections: Z = destinations.size
    if (connections == 0) {
      return ISZ()
    }
    val portName = genPortName(p)
    val topics: ISZ[String] =
      if (invertTopicBinding) publisherTopicNames(p, getPortNames(IS(p.path.toISZ)))
      else publisherTopicNames(p, getPortNames(connectionMap.get(p.path).get))
    if (topics.size == 1) {
      return ISZ((s"${portName}_publisher_", if (invertTopicBinding) connections else z"1"))
    }
    return for (i <- 1 to topics.size) yield (s"${portName}_publisher_${i}", z"1")
  }

  // The node's runner, regenerated on every run: main only (the node's constructor is genCppNodeCtorFile's).  A
  // strict node's initialization outputs are released (completeInitialization) after construction and before the
  // executor spins.
  //
  // The executor is multi-threaded, except for a Hybrid node, all of whose dispatches are in one mutually
  // exclusive group: more threads could run no more of them, and while a message waits behind a running
  // tick they spin (rclcpp 28.1: 41 % of a core against 1 % with a tick of 10 ms in 20).  What else the
  // node has, its parameter services and groups the user creates, waits for a running dispatch too
  // (doc/HybridDispatch-design.md).
  def genCppNodeRunnerFile(packageName: String, component: AadlThread, strictAADLMode: B): (ISZ[String], ST, B, ISZ[Marker]) = {
    val nodeName = genNodeName(component)
    val fileName = genCppNodeRunnerName(nodeName)
    val release: ST =
      if (strictAADLMode)
        st"""// The initialization entry point's outputs, released before spinning, once the subscribers the model gives
            |// the ports holding one have matched (bounded: delivery is volatile, so an unmatched subscriber misses it)
            |if (!node->awaitInitializationSubscribers(std::chrono::seconds(2))) {
            |    RCLCPP_WARN(node->get_logger(), "initialization outputs released before every subscriber matched (2 s)");
            |}
            |node->completeInitialization();
            |"""
      else st""

    val fileBody =
      st"""#include "${packageName}/user_headers/${nodeName}${cpp_src_node_header_name_suffix}"
          |
          |${CommentTemplate.doNotEditComment_slash}
          |
          |// The node's constructor is in ${nodeName}_ctor.cpp, in the node's library with everything but main.
          |
          |int main(int argc, char **argv)
          |{
          |    rclcpp::init(argc, argv);
          |    auto executor = rclcpp::executors::${if (component.isHybrid()) "SingleThreadedExecutor" else "MultiThreadedExecutor"}();
          |    auto node = std::make_shared<${nodeName}>();
          |    ${release}executor.add_node(node);
          |    executor.spin();
          |    rclcpp::shutdown();
          |    return 0;
          |}
        """

    val filePath: ISZ[String] = IS("src", packageName, "src", "base_code", fileName)

    return (filePath, fileBody, T, IS())
  }

  // The node's constructor, regenerated on every run in <node>_ctor.cpp, in the node's library with everything
  // but main (so a test constructs the node without the runner).  Before the initialize entry point it gives every
  // incoming data port a default (value-initialized) message through init_<port>, so a get_<port> in
  // a compute entry point never sees an empty holder or queue, including for a data port added to the
  // model after the user code file was first written (that file is never overwritten, so it lacks an
  // init_<port> call for such a port).  In strict mode the default is a fallback in the incoming
  // queue: unless a user init_<port> call or an arriving message replaces it first, the first dispatch
  // (receiveInputs) moves it to the application queue.  A get_<port> in initialize() still reads the
  // empty application queue, but reading inputs in the initialize entry point is outside HAMR's
  // semantics.  An
  // init_<port> call in the user's initialize() still overrides the default: in lax mode it replaces
  // the holder, and in strict mode enqueue keeps only the newest value.  For a node with GUMBO state variables
  // (strict C++) it begins with one static_assert per state variable, which fails when the node's class declares
  // a member of that name (one that would hide the generated member of the base class).
  def genCppNodeCtorFile(packageName: String, component: AadlThread,
                         datatypeMap: Map[AadlType, Ros2Datatype], reporter: Reporter): (ISZ[String], ST, B, ISZ[Marker]) = {
    val nodeName = genNodeName(component)
    val fileName = s"${nodeName}_ctor.cpp"

    val defaultInits: ISZ[ST] =
      for (p <- generatedPorts(component) if p.direction == Direction.In && p.isInstanceOf[AadlDataPort]) yield
        st"init_${p.identifier}(${genPortDatatype(p, packageName, datatypeMap, reporter)}());"

    val defaultInitsOpt: Option[ST] =
      if (defaultInits.isEmpty) None()
      else Some(
        st"""// Default values for incoming data ports; initialize() may override them
            |${(defaultInits, "\n")}
            |
            |""")

    // the GUMBO state variables (strict C++): a member of the node's class of the same name would compile and hide
    // the generated one, so the build refuses it (&Node::m names the base class only when m is the inherited member)
    val stateVars: ISZ[(String, String)] = stateVarDecls(component, packageName, datatypeMap, reporter)
    val stateChecks: ISZ[ST] = for (sv <- stateVars) yield
      st"""static_assert(std::is_same<decltype(&${nodeName}::${sv._1}), ${sv._2} ${nodeName}_base::*>::value,
          |    "${nodeName} declares ${sv._1}, which hides the GUMBO state variable ${sv._1} of ${nodeName}_base: remove the declaration");"""
    val stateChecksOpt: Option[ST] =
      if (stateVars.isEmpty) None()
      else Some(
        st"""// The GUMBO state variables are ${nodeName}_base's: a member of ${nodeName} of the same name would hide one
            |${(stateChecks, "\n")}
            |
            |""")
    val typeTraitsOpt: Option[ST] = if (stateVars.isEmpty) None() else Some(st"#include <type_traits>\n\n")
    // one template argument, so that both parts are indented
    val preamble: ST = st"${stateChecksOpt}${defaultInitsOpt}"

    val fileBody =
      st"""${typeTraitsOpt}#include "${packageName}/user_headers/${nodeName}${cpp_src_node_header_name_suffix}"
          |
          |${CommentTemplate.doNotEditComment_slash}
          |
          |${nodeName}::${nodeName}() : ${nodeName}_base()
          |{
          |    ${preamble}// Invoke initialize entry point
          |    HAMR_HOOK("INITIALIZE_BEGIN", "${nodeName}");
          |    initialize();
          |    HAMR_HOOK("INITIALIZE_END", "${nodeName}");
          |
          |    LOG_INFO("${nodeName} infrastructure set up");
          |}
        """

    val filePath: ISZ[String] = IS("src", packageName, "src", "base_code", fileName)

    return (filePath, fileBody, T, IS())
  }

  // One in port of the test API: its put_ (an arrival, through the production callback: strict accept_<port>, which
  // stages it; lax, the subscription callback, which latches it), and its parameter and use in put_concrete_inputs.
  // None for an event of a lax sporadic node, which runs its handler at once: call_<port> delivers it.
  def genCppTestApiPut(p: AadlPort, portType: String, strict: B, sporadic: B): Option[(ST, ST, ST)] = {
    val n = p.identifier
    val isData: B = p.isInstanceOf[AadlDataPort]
    val pureEvent: B = isEventPort(portType)
    if (!strict && sporadic && !isData) {
      return None()
    }
    val arrival: ST =
      if (strict) st"node_->accept_${n}(value);"
      else st"node_->handle_${n}(std::make_shared<${portType}>(value));"
    val put: ST =
      if (pureEvent)
        st"""void put_${n}() {
            |    const ${portType} value{};
            |    ${arrival}
            |}"""
      else
        st"""void put_${n}(const ${portType} &value) {
            |    ${arrival}
            |}"""
    val param: ST =
      if (isData) st"const ${portType} &${n}"
      else if (pureEvent) st"bool ${n}"
      else st"const std::optional<${portType}> &${n}"
    val use: ST =
      if (isData) st"put_${n}(${n});"
      else if (pureEvent)
        st"""if (${n}) {
            |    put_${n}();
            |}"""
      else
        st"""if (${n}) {
            |    put_${n}(*${n});
            |}"""
    return Some((put, param, use))
  }

  // An in port's read for an observer (frozen_<port>): the value the running entry point reads.  Strict: the frozen
  // application input (an event between its freeze and its consumption, a data port's last frozen value).  Lax: the
  // latched data, or the event a periodic dispatch took.  None for an event of a lax sporadic node: the handler's
  // argument is the event.
  def genCppTestApiFrozen(p: AadlPort, portType: String, strict: B, sporadic: B): Option[ST] = {
    val n = p.identifier
    val isData: B = p.isInstanceOf[AadlDataPort]
    if (strict) {
      return Some(
        st"""// The frozen input of ${n} that the running entry point reads (none: nothing frozen)
            |std::optional<${portType}> frozen_${n}() {
            |    std::lock_guard<std::mutex> lock(node_->${state_mutex_name});
            |    if (node_->applicationIn_${n}.empty()) {
            |        return std::nullopt;
            |    }
            |    return std::get<${portType}>(node_->applicationIn_${n}.front());
            |}""")
    }
    if (sporadic && !isData) {
      // a lax handler gets its event as an argument, so the test API keeps the event of the running call_<port>
      // (frozenEvent_<port>_, set for the call by genCppTestApiCalls)
      return Some(
        st"""// The event of ${n} that the running entry point (call_${n}'s handler) runs on (none: another port's
            |// handler runs, or no handler)
            |std::optional<${portType}> frozen_${n}() const {
            |    return frozenEvent_${n}_;
            |}""")
    }
    val doc: String =
      if (isData) s"The latched data of ${n} that the running entry point reads (none: nothing arrived)"
      else s"The event of ${n} that this dispatch took, which the running entry point reads (none: no event)"
    val source: String = if (isData) s"${n}_msg_holder" else s"${n}_taken"
    return Some(
      st"""// ${doc}
          |std::optional<${portType}> frozen_${n}() {
          |    if (!node_->${source}) {
          |        return std::nullopt;
          |    }
          |    return *node_->${source};
          |}""")
  }

  // The test API's entry-point calls of one in event port (none for a strict non-trigger: production never runs
  // its handler)
  def genCppTestApiCalls(p: AadlPort, portType: String, strict: B, isTrigger: B, laxEvents: ISZ[(String, String)]): Option[ST] = {
    val n = p.identifier
    val pureEvent: B = isEventPort(portType)
    val param: ST = if (pureEvent) st"" else st"const ${portType} &value"
    val arg: ST = if (pureEvent) st"" else st"value"
    if (strict) {
      if (!isTrigger) {
        return None()
      }
      return Some(st"""// ${n}, a dispatch trigger: puts the event, then runs the port's production dispatch
                 |hamr::TestResult call_${n}(${param}) {
                 |    put_${n}(${arg});
                 |    return dispatch_${n}();
                 |}
                 |
                 |// The port's production dispatch on what is waiting (not dispatched: no event waits on ${n})
                 |hamr::TestResult dispatch_${n}() {
                 |    return run([this]() { return node_->dispatch_${n}(); });
                 |}""")
    }
    val handler: ST =
      if (pureEvent) st"node_->event_handle_${n}(std::make_shared<${portType}>());"
      else st"node_->handle_${n}(std::make_shared<${portType}>(value));"
    val event: ST = if (pureEvent) st"${portType}()" else st"value"
    // the port's frozen event is the call's, the other ports' none, for the call (restored after a nested one)
    val frozen: ISZ[ST] =
      for (e <- laxEvents) yield
        if (e._1 == n) st"hamr::ScopedValue<std::optional<${e._2}>> event_${e._1}(frozenEvent_${e._1}_, std::optional<${e._2}>(${event}));"
        else st"hamr::ScopedValue<std::optional<${e._2}>> event_${e._1}(frozenEvent_${e._1}_, std::nullopt);"
    return Some(
      st"""// ${n}: runs the port's handler on the event, as its subscription does (meanwhile frozen_${n}() is the
          |// event and the other ports' frozen_ none; a nested call's for that call only)
          |hamr::TestResult call_${n}(${param}) {
          |    return run([&]() {
          |        ${(frozen, "\n")}
          |        node_->testObserve(false, "${n}");
          |        ${handler}
          |        node_->testObserve(true, "${n}");
          |        return true;
          |    });
          |}""")
  }

  // The regenerated test API of a node, include/<package>/test/<node>_test_api.hpp (milestone 2 of the testing
  // design): the class <node>_test_access, which the base and user headers name as a friend.  It constructs the
  // node in test mode (hamr::ConstructionGuard), puts inputs through the production arrival callbacks, calls
  // the entry points through the production compositions, and reads the captured outputs.
  def genCppTestApiFile(packageName: String, component: AadlThread, datatypeMap: Map[AadlType, Ros2Datatype],
                        strict: B, reporter: Reporter): (ISZ[String], ST, B, ISZ[Marker]) = {
    val nodeName = genNodeName(component)
    val api = s"${nodeName}_test_access"
    val sporadic = isSporadic(component)
    val triggerNames: ISZ[String] = for (t <- dispatchTriggers(component)) yield t.identifier

    var puts: ISZ[ST] = IS()
    var params: ISZ[ST] = IS()
    var uses: ISZ[ST] = IS()
    var calls: ISZ[ST] = IS()
    var frozen: ISZ[ST] = IS()
    var staged: ISZ[ST] = IS()
    var outputs: ISZ[ST] = IS()
    var clears: ISZ[ST] = IS()
    var discards: ISZ[ST] = IS()
    var frozenEvents: ISZ[ST] = IS()
    val typedPorts: ISZ[(AadlPort, String)] =
      for (p <- generatedPorts(component)) yield (p, genPortDatatype(p, packageName, datatypeMap, reporter))
    // a lax sporadic node's event ports (each call_<port> sets its own frozen event and clears the others')
    val laxEvents: ISZ[(String, String)] =
      if (strict || !sporadic) ISZ()
      else for (tp <- typedPorts if tp._1.direction == Direction.In && !tp._1.isInstanceOf[AadlDataPort]) yield (tp._1.identifier, tp._2)
    for (tp <- typedPorts) {
      val p = tp._1
      val portType = tp._2
      val n = p.identifier
      if (p.direction == Direction.In) {
        genCppTestApiPut(p = p, portType = portType, strict = strict, sporadic = sporadic) match {
          case Some((put, param, use)) =>
            puts = puts :+ put
            params = params :+ param
            uses = uses :+ use
          case _ =>
        }
        genCppTestApiFrozen(p = p, portType = portType, strict = strict, sporadic = sporadic) match {
          case Some(v) => frozen = frozen :+ v
          case _ =>
        }
        if (!strict && sporadic && !p.isInstanceOf[AadlDataPort]) {
          frozenEvents = frozenEvents :+
            st"std::optional<${portType}> frozenEvent_${n}_;  // the event of the running call_${n} (frozen_${n})"
        }
        if (sporadic && !p.isInstanceOf[AadlDataPort]) {
          genCppTestApiCalls(p = p, portType = portType, strict = strict, isTrigger = ISZOps(triggerNames).contains(n), laxEvents = laxEvents) match {
            case Some(v) => calls = calls :+ v
            case _ =>
          }
        }
      } else {
        val per: String = if (strict) "one per release" else s"one per put_${n}"
        outputs = outputs :+
          st"""// Every output of ${n} since the last call (${per})
              |std::vector<${portType}> captured_${n}() {
              |    std::lock_guard<std::mutex> lock(node_->${test_mutex_name});
              |    return node_->captured_${n};
              |}
              |
              |// The last output of ${n} since the last call, if any
              |std::optional<${portType}> get_${n}() {
              |    std::lock_guard<std::mutex> lock(node_->${test_mutex_name});
              |    if (node_->captured_${n}.empty()) {
              |        return std::nullopt;
              |    }
              |    return node_->captured_${n}.back();
              |}"""
        clears = clears :+ st"node_->captured_${n}.clear();"
        if (strict) {
          staged = staged :+
            st"""// The output of ${n} that the running entry point has staged and not yet released (none: nothing staged)
                |std::optional<${portType}> staged_${n}() {
                |    std::lock_guard<std::mutex> lock(node_->${state_mutex_name});
                |    if (node_->applicationOut_${n}.empty()) {
                |        return std::nullopt;
                |    }
                |    return std::get<${portType}>(node_->applicationOut_${n}.back());
                |}"""
        }
        discards = discards :+
          st"""node_->applicationOut_${n} = std::queue<MsgType>();
              |node_->infrastructureOut_${n} = std::queue<MsgType>();"""
      }
    }

    val concrete: ISZ[ST] =
      if (params.isEmpty) ISZ()
      else ISZ(
        st"""// Puts every input, in port declaration order, which is the arrival order an ART dispatch sees (an absent
            |// event is not put)
            |void put_concrete_inputs(${(params, ", ")}) {
            |    ${(uses, "\n")}
            |}""")
    val periodicCall: ISZ[ST] =
      if (sporadic) ISZ()
      else if (strict) ISZ(
        st"""// The period's dispatch: timeTriggeredCaller, the production composition (every input frozen, the entry
            |// point, the events consumed, the outputs released)
            |hamr::TestResult call_timeTriggered() {
            |    return run([this]() {
            |        node_->timeTriggeredCaller();
            |        return true;
            |    });
            |}""")
      else ISZ(
        st"""// The period's dispatch: timeTriggeredCaller, the timer's hand-over wrapper (not dispatched: the tick
            |// was skipped because a dispatch was running)
            |hamr::TestResult call_timeTriggered() {
            |    return run([this]() { return node_->timeTriggeredCaller(); });
            |}""")
    val artCall: ISZ[ST] =
      if (!sporadic || !strict) ISZ()
      else ISZ(
        st"""// ART's sporadic dispatch (dispatchArt): every waiting event frozen at once, the triggers' entry points in
            |// urgency and arrival order, one release (not dispatched: no trigger's event was waiting)
            |hamr::TestResult callArt() {
            |    return run([this]() { return node_->dispatchArt(); });
            |}""")
    val nonTriggerNames: ISZ[String] =
      if (!strict || !sporadic) ISZ()
      else
        for (p <- generatedPorts(component) if p.direction == Direction.In && !p.isInstanceOf[AadlDataPort] &&
          !ISZOps(triggerNames).contains(p.identifier)) yield p.identifier
    val nonTriggers: ISZ[ST] =
      if (nonTriggerNames.isEmpty) ISZ()
      else if (nonTriggerNames.size == 1)
        ISZ(st"""// ${nonTriggerNames(0)}: not a dispatch trigger, so production never runs its handler and there is no
                |// call_${nonTriggerNames(0)}: an event put with put_${nonTriggerNames(0)} is frozen and consumed by a trigger's dispatch.""")
      else
        ISZ(st"""// ${(nonTriggerNames, ", ")}: not dispatch triggers, so production never runs their handlers and there
                |// is no call_ for them: an event put with their put_ is frozen and consumed by a trigger's dispatch.""")
    val release: ST =
      if (strict) st"node_->completeInitialization();\n"
      else st""
    val discard: ST =
      if (strict && discards.nonEmpty)
        st"""{
            |    // the staged outputs are discarded
            |    std::lock_guard<std::mutex> lock(node_->${state_mutex_name});
            |    ${(discards, "\n")}
            |}
            |"""
      else st""
    val ctorDoc: ST =
      if (strict)
        st"""// initialize() runs, then afterInitialize (the initialization's observation point), then
            |// completeInitialization() releases the initialization outputs into the captures."""
      else
        st"""// initialize() runs (its outputs are captured as it puts them), then afterInitialize (the
            |// initialization's observation point)."""
    val inputs: ISZ[ST] = puts ++ concrete
    val entries: ISZ[ST] = calls ++ nonTriggers ++ artCall ++ periodicCall
    val reads: ISZ[ST] = frozen ++ staged
    val observationSection: ST =
      if (reads.isEmpty) st""
      else
        st"""//=================================================
            |//  O b s e r v a t i o n  (for pre and post: what the running entry point reads and has staged)
            |//=================================================
            |${(reads, "\n\n")}
            |
            |"""
    val inputSection: ST =
      if (inputs.isEmpty) st""
      else
        st"""//=================================================
            |//  I n p u t s  (as an arrival on the port: a waiting event is replaced)
            |//=================================================
            |${(inputs, "\n\n")}
            |
            |"""
    val stateVars: ISZ[(String, String)] =
      if (strict) stateVarDecls(component, packageName, datatypeMap, reporter) else ISZ()
    val stateAccessors: ISZ[ST] = for (sv <- stateVars) yield
      st"""${sv._2} get_${sv._1}() const {
          |    return node_->${sv._1};
          |}
          |
          |void put_${sv._1}(const ${sv._2} &value) {
          |    node_->${sv._1} = value;
          |}"""
    val stateSection: ST =
      if (stateVars.isEmpty) st""
      else
        st"""//=================================================
            |//  S t a t e   v a r i a b l e s  (GUMBO: the thread running the entry points owns them, so read and set
            |//  them between calls, or from an observer)
            |//=================================================
            |${(stateAccessors, "\n\n")}
            |
            |"""
    // one template argument, so that the sections are indented
    val sections: ST = st"${observationSection}${stateSection}${inputSection}"
    val observerError: ST =
      st"std::exception_ptr observerError_;  // the first exception an observer threw during the call"
    // with the lax handlers' frozen events (one template argument, so that it is indented)
    val observerState: ST =
      if (frozenEvents.isEmpty) observerError
      else
        st"""${observerError}
            |${(frozenEvents, "\n")}"""
    val clearCaptured: ST =
      if (clears.isEmpty) st"void clearCaptured() {}"
      else
        st"""void clearCaptured() {
            |    std::lock_guard<std::mutex> lock(node_->${test_mutex_name});
            |    ${(clears, "\n")}
            |}"""
    val msgTypeAlias: ST =
      if (strict) st"using MsgType = ${nodeName}_base::MsgType;\n" else st""
    val nested: ST =
      if (strict)
        st"""if (running_ > 0) {
            |    // the entry point's dispatch lock is held on this thread: a nested dispatch would deadlock
            |    const std::string what = "an entry point was called from inside an entry point (an observer): refused";
            |    node_->testFailure(what);
            |    result.failures.push_back(what);
            |    return result;
            |}
            |clearCaptured();"""
      else
        st"""if (running_ == 0) {
            |    clearCaptured();  // a nested call (from an observer) keeps the running call's captures
            |}"""

    val body =
      st"""#pragma once
          |
          |#include <cstddef>
          |#include <exception>
          |#include <functional>
          |#include <memory>
          |#include <mutex>
          |#include <optional>
          |#include <queue>
          |#include <string>
          |#include <variant>
          |#include <vector>
          |
          |#include "${packageName}/user_headers/${nodeName}${cpp_src_node_header_name_suffix}"
          |#include "${packageName}/base_headers/hamr_ros2_support.hpp"
          |
          |${CommentTemplate.doNotEditComment_slash}
          |
          |// The test API of node ${nodeName}.
          |// It constructs the node in test mode, in which nothing is published (the outputs are captured), no
          |// executor or timer runs the node and a dispatch request does nothing.  A test puts inputs as arrivals
          |// would and calls entry points, which run the production dispatch code.  This class is the friend that the
          |// node's headers name, so its name is global: define no other class of that name.  Construct it after
          |// the test's hamr::TestContext, so the node ends first.  Constructions are serialized process-wide
          |// (hamr::testConstructionMutex); the calls of one instance belong to one thread at a time.
          |class ${api} {
          |public:
          |    // Constructs the node in test mode under the test's context, named name (a unique name when empty).
          |    ${ctorDoc}
          |    explicit ${api}(rclcpp::Context::SharedPtr context, const std::string &name = "",
          |            const std::function<void(${nodeName} &)> &afterInitialize = nullptr) {
          |        rclcpp::NodeOptions options;
          |        options.context(context);
          |        // no parameter services or parameter events (the node's own parameters still work)
          |        options.start_parameter_services(false);
          |        options.start_parameter_event_publisher(false);
          |        {
          |            std::lock_guard<std::recursive_mutex> serial(hamr::testConstructionMutex());
          |            hamr::ConstructionGuard guard(name.empty() ? hamr::testNodeName("${nodeName}") : name, options, true);
          |            node_ = std::make_shared<${nodeName}>();
          |        }
          |        if (afterInitialize) {
          |            afterInitialize(*node_);
          |        }
          |        ${release}node_->testObserver_ = [this](bool isPost, const char *entry) {
          |            // a copy: the observer may reassign pre or post
          |            const std::function<void(${nodeName} &, const char *)> observe = isPost ? post : pre;
          |            if (observe) {
          |                try {
          |                    observe(*node_, entry);
          |                } catch (...) {
          |                    if (!observerError_) {
          |                        observerError_ = std::current_exception();
          |                    }
          |                }
          |            }
          |        };
          |    }
          |
          |    ~${api}() {
          |        if (node_) {
          |            node_->testObserver_ = nullptr;
          |        }
          |    }
          |
          |    ${api}(const ${api} &) = delete;
          |    ${api} &operator=(const ${api} &) = delete;
          |
          |    ${nodeName} &node() {
          |        return *node_;
          |    }
          |
          |    // The observation points of each entry point, given the node and the entry point (an event port's name, or
          |    // timeTriggered): pre after its inputs are frozen and before it runs, post after it and before its
          |    // events are consumed and its outputs released.  An observer may read (the Observation section) and
          |    // put_; an entry point called from it is refused (strict) or runs nested (lax).  An exception from an
          |    // observer does not stop the entry point: the call rethrows it at its end, and the node is not failed.
          |    std::function<void(${nodeName} &, const char *)> pre;
          |    std::function<void(${nodeName} &, const char *)> post;
          |
          |    ${sections}//=================================================
          |    //  E n t r y   p o i n t s  (each clears the captures first; after one throws, the node refuses calls)
          |    //=================================================
          |    ${(entries, "\n\n")}
          |
          |    //=================================================
          |    //  O u t p u t s
          |    //=================================================
          |    ${(outputs :+ clearCaptured, "\n\n")}
          |
          |    // Every component failure recorded so far (each call's own are in its hamr::TestResult)
          |    std::vector<std::string> failures() {
          |        std::lock_guard<std::mutex> lock(node_->${test_mutex_name});
          |        return node_->testFailures_;
          |    }
          |
          |    // Whether an entry point threw: the node's state is not trusted afterwards
          |    bool failed() const {
          |        return failed_;
          |    }
          |
          |private:
          |    ${msgTypeAlias}std::shared_ptr<${nodeName}> node_;
          |    bool failed_ = false;
          |    int running_ = 0;  // the entry-point calls running on the test's thread (nested: from an observer)
          |    ${observerState}
          |
          |    // One entry-point call: the captures cleared, the call, an exception made a component failure (the
          |    // node then failed), the call's failures collected, an observer's exception rethrown
          |    template <class Entry>
          |    hamr::TestResult run(Entry entry) {
          |        hamr::TestResult result;
          |        if (failed_) {
          |            result.failures.push_back("an entry point threw in an earlier call, so the node's state is not trusted");
          |            return result;
          |        }
          |        ${nested}
          |        std::size_t before = 0;
          |        {
          |            std::lock_guard<std::mutex> lock(node_->${test_mutex_name});
          |            before = node_->testFailures_.size();
          |        }
          |        ++running_;
          |        try {
          |            result.dispatched = entry();
          |        } catch (const std::exception &e) {
          |            threw(std::string("entry point threw: ") + e.what());
          |        } catch (...) {
          |            threw("entry point threw a non-standard exception");
          |        }
          |        --running_;
          |        {
          |            std::lock_guard<std::mutex> lock(node_->${test_mutex_name});
          |            result.failures.assign(node_->testFailures_.begin() + static_cast<std::ptrdiff_t>(before), node_->testFailures_.end());
          |        }
          |        if (observerError_) {
          |            std::exception_ptr e = observerError_;
          |            observerError_ = nullptr;
          |            std::rethrow_exception(e);
          |        }
          |        return result;
          |    }
          |
          |    void threw(const std::string &what) {
          |        failed_ = true;
          |        ${discard}node_->testFailure(what);
          |    }
          |};
          |"""
    return (IS("src", packageName, "include", packageName, "test", s"${nodeName}_test_api.hpp"), body, T, IS())
  }

  def genCppNodeFiles(modelName: String, threadComponents: ISZ[AadlThread], connectionMap: Map[ISZ[String], ISZ[ISZ[String]]],
                      datatypeMap: Map[AadlType, Ros2Datatype], hasConverterFiles: B, strictAADLMode: B,
                      invertTopicBinding: B, reporter: Reporter): ISZ[(ISZ[String], ST, B, ISZ[Marker])] = {
    val top_level_package_nameT: String = genCppPackageName(modelName)

    var cpp_files: ISZ[(ISZ[String], ST, B, ISZ[Marker])] = IS()

    for (comp <- threadComponents) {
      cpp_files =
        cpp_files :+ genCppBaseNodeHeaderFile(top_level_package_nameT, comp, connectionMap, datatypeMap, hasConverterFiles,
                                              strictAADLMode, invertTopicBinding, reporter)
      cpp_files =
        cpp_files :+ genCppBaseNodeCppFile(top_level_package_nameT, comp, connectionMap, datatypeMap, strictAADLMode,
                                           invertTopicBinding, reporter)
      cpp_files =
        cpp_files :+ genCppUserNodeHeaderFile(top_level_package_nameT, comp, datatypeMap, strictAADLMode, reporter)
      cpp_files =
        cpp_files :+ genCppUserNodeCppFile(top_level_package_nameT, comp, datatypeMap, hasConverterFiles, strictAADLMode, reporter)
      cpp_files =
        cpp_files :+ genCppNodeCtorFile(packageName = top_level_package_nameT, component = comp, datatypeMap = datatypeMap,
          reporter = reporter)
      cpp_files =
        cpp_files :+ genCppNodeRunnerFile(top_level_package_nameT, comp, strictAADLMode)
      cpp_files =
        cpp_files :+ genCppTestApiFile(packageName = top_level_package_nameT, component = comp, datatypeMap = datatypeMap,
          strict = strictAADLMode, reporter = reporter)
    }

    return cpp_files
  }

  def genCppEnumConverterHeaderFile(packageName: String, enumTypes: ISZ[(String, AadlType)]): (ISZ[String], ST, B, ISZ[Marker]) = {
    var includes: ISZ[ST] = IS()
    var converterHeaders: ISZ[ST] = IS()

    for (enum <- enumTypes) {
      val enumName: String = ops.StringOps(enum._2.classifier.apply(enum._2.classifier.size - 1)).replaceAllLiterally("_", "")

      includes = includes :+ st"#include \"${packageName}_interfaces/msg/${enum._1}.hpp\""

      converterHeaders = converterHeaders :+
        st"const char* enumToString(const ${packageName}_interfaces::msg::${enumName}& value);"
    }

    // The guard is the package's: one translation unit may include the headers of several packages
    val guard: String = ops.StringOps(s"${packageName}_ENUM_CONVERTER_HPP").toUpper
    val fileBody =
      st"""#ifndef ${guard}
          |#define ${guard}
          |
          |${CommentTemplate.doNotEditComment_slash}
          |
          |#include <string>
          |${(includes, "\n")}
          |
          |${(converterHeaders, "\n")}
          |
          |#endif
        """

    val filePath: ISZ[String] = IS("src", packageName, "include", packageName, "base_headers", "enum_converter.hpp")

    return (filePath, fileBody, T, IS())
  }

  def genCppEnumConverters(packageName: String, enumTypes: ISZ[(String, AadlType)]): ISZ[ST] = {
    var converters: ISZ[ST] = IS()

    for (enum <- enumTypes) {
      val enumName: String = ops.StringOps(enum._2.classifier.apply(enum._2.classifier.size - 1)).replaceAllLiterally("_", "")
      val enumValues: ISZ[String] = enum._2.asInstanceOf[EnumType].values

      var cases: ISZ[ST] = IS()

      for (value <- enumValues) {
        cases = cases :+
          st"""case ${packageName}_interfaces::msg::${enumName}::${StringOps(enum._1).toUpper}_${StringOps(value).toUpper}:
              |    return "${enumName} ${value}";"""
      }

      converters = converters :+
        st"""const char* enumToString(const ${packageName}_interfaces::msg::${enumName}& value) {
            |    switch (value.${enum._1}) {
            |        ${(cases, "\n")}
            |        default:
            |            return "Unknown value for ${enumName}";
            |    }
            |}
        """
    }

    return converters
  }

  def genCppEnumConverterFile(packageName: String, enumTypes: ISZ[(String, AadlType)]): (ISZ[String], ST, B, ISZ[Marker]) = {
    val fileBody =
      st"""#include "${packageName}/base_headers/enum_converter.hpp"
          |
          |${CommentTemplate.doNotEditComment_slash}
          |
          |${(genCppEnumConverters(packageName, enumTypes), "\n")}
        """

    val filePath: ISZ[String] = IS("src", packageName, "src", "base_code", "enum_converter.cpp")

    return (filePath, fileBody, T, IS())
  }

  def genCppEnumConverterFiles(modelName: String, datatypeMap: Map[AadlType, Ros2Datatype],
                               strictAADLMode: B): ISZ[(ISZ[String], ST, B, ISZ[Marker])] = {
    var enumTypes: ISZ[(String, AadlType)] = IS()

    for (key <- datatypeMap.keys if !datatypeMap.get(key).get.isPlatformProvided) {
      key match {
        case _: EnumType =>
          val datatype: String = datatypeMap.get(key).get.content.apply(0)
          val datatypeName: String = StringOps(datatype).substring(StringOps(datatype).indexOf(' ') + 1, datatype.size)
          enumTypes = enumTypes :+ (datatypeName, key)
        case x =>
      }
    }

    if (enumTypes.size == 0) {
      return IS()
    }

    var files: ISZ[(ISZ[String], ST, B, ISZ[Marker])] = IS()
    val packageName: String = genCppPackageName(modelName)

    files = files :+ genCppEnumConverterHeaderFile(packageName, enumTypes)
    files = files :+ genCppEnumConverterFile(packageName, enumTypes)

    return files
  }


  //================================================
  //  P a c k a g e   G e n e r a t o r s
  //================================================

  // The bringup package, carrying both launch formats.  ros2PkgName is the package of the
  // generated ROS 2 nodes (genNodePackageName), which the node entries name.
  //
  // ros2LaunchLanguage is deliberately not consulted: XML and Python are alternative front ends
  // over the same topology, nothing but `ros2 launch` consumes either, and emitting both costs a
  // few files while letting a project hand-edit whichever it prefers.  The CMakeLists installs
  // the whole launch directory, so both formats ship without further wiring.  The option is
  // expected to be dropped.
  def genLaunchPkg(modelName: String, ros2PkgName: String, threadComponents: ISZ[AadlThread], systemComponents: ISZ[AadlSystem],
                   microRosThreads: ISZ[AadlThread], reporter: Reporter): ISZ[(ISZ[String], ST, B, ISZ[Marker])] = {
    var files: ISZ[(ISZ[String], ST, B, ISZ[Marker])] = IS()

    files = files ++ genXmlFormatLaunchFiles(modelName, ros2PkgName, threadComponents, systemComponents, microRosThreads, reporter)
    files = files ++ genPyFormatLaunchFiles(modelName, ros2PkgName, threadComponents, systemComponents, microRosThreads, reporter)
    files = files :+ genLaunchCMakeListsFile(modelName)
    // the bringup package declares its stock-node dependencies regardless of launch format
    files = files :+ genLaunchPackageFile(modelName, ros2PkgName, getNativeExecPackages(threadComponents, reporter))

    return files
  }

  // HAMR's support for the package's C++ nodes, regenerated: the scoped construction guard (a test gives a
  // node its name, rclcpp::NodeOptions and test mode), the test API's result and context types, and the
  // dispatch hooks (compiled out unless HAMR_DISPATCH_HOOKS is defined).  Its content is the same in every package, so one include guard serves them all.
  def genCppSupportHeaderFile(modelName: String): (ISZ[String], ST, B, ISZ[Marker]) = {
    val packageName = genCppPackageName(modelName)
    val body =
      st"""// Every package of a workspace has a copy of this header and one program may include several: the copies
          |// share one include guard, so they must be identical, which the version checks.
          |#ifndef HAMR_ROS2_SUPPORT_HPP
          |#define HAMR_ROS2_SUPPORT_HPP
          |#define HAMR_ROS2_SUPPORT_VERSION 2
          |
          |${CommentTemplate.doNotEditComment_slash}
          |
          |#include <atomic>
          |#include <chrono>
          |#include <cstdlib>
          |#include <mutex>
          |#include <stdexcept>
          |#include <string>
          |#include <thread>
          |#include <utility>
          |#include <vector>
          |#ifdef _WIN32
          |#include <process.h>
          |#else
          |#include <unistd.h>
          |#endif
          |#include "rclcpp/rclcpp.hpp"
          |
          |// The version's own inline namespace: translation units built against different versions of this header
          |// share no definitions (the include guard and the version check work per translation unit only)
          |namespace hamr {
          |inline namespace v2 {
          |
          |// A scoped choice of the name, the rclcpp::NodeOptions and the mode of the node constructed on this thread
          |// while it lives (a test giving its node a unique name, its own context and test mode).  Outside a guard a
          |// node gets the model's name, default options and production mode.  A guard is for one node: the first
          |// generated node constructed in its scope takes it, and constructing another one there throws
          |// std::logic_error.  Guards nest; the innermost one applies, and guards must end in the reverse order of
          |// their start (a scoped local does).  A guard is seen on its own thread only, and within one shared
          |// object: code in another shared object with its own copy of the guard storage does not see it.  Test
          |// mode is latched by the node when it is constructed, so ending the guard changes nothing for it.  Nodes
          |// are constructed in test mode one at a time: a test-mode guard started while another one lives, on any
          |// thread, throws std::logic_error (the test API serializes its constructions with testConstructionMutex).
          |class ConstructionGuard {
          |public:
          |    ConstructionGuard(std::string name, rclcpp::NodeOptions options, bool testMode = false)
          |        : name_(std::move(name)), options_(std::move(options)), testMode_(testMode), previous_(current()) {
          |        if (testMode_ && liveTestGuards().fetch_add(1) != 0) {
          |            liveTestGuards().fetch_sub(1);
          |            throw std::logic_error("hamr::ConstructionGuard: nodes are constructed in test mode one at a time");
          |        }
          |        current() = this;
          |    }
          |
          |    ~ConstructionGuard() {
          |        if (current() != this) {
          |            std::abort();  // guards ended out of order: the active one would dangle
          |        }
          |        current() = previous_;
          |        if (testMode_) {
          |            liveTestGuards().fetch_sub(1);
          |        }
          |    }
          |
          |    ConstructionGuard(const ConstructionGuard &) = delete;
          |    ConstructionGuard &operator=(const ConstructionGuard &) = delete;
          |
          |    // the active guard's name if it gives one, else the model's (the base constructor's)
          |    static std::string nodeName(const char *modelName) {
          |        ConstructionGuard *g = unclaimed();
          |        return g != nullptr && !g->name_.empty() ? g->name_ : std::string(modelName);
          |    }
          |
          |    // the active guard's options, else the defaults (the base constructor's)
          |    static rclcpp::NodeOptions nodeOptions() {
          |        ConstructionGuard *g = unclaimed();
          |        return g != nullptr ? g->options_ : rclcpp::NodeOptions();
          |    }
          |
          |    // the base constructor's, after nodeName and nodeOptions: takes the active guard for the node under
          |    // construction and returns its mode (production without a guard)
          |    static bool claim() {
          |        ConstructionGuard *g = unclaimed();
          |        if (g == nullptr) {
          |            return false;
          |        }
          |        g->claimed_ = true;
          |        return g->testMode_;
          |    }
          |
          |private:
          |    static ConstructionGuard *&current() {
          |        static thread_local ConstructionGuard *guard = nullptr;
          |        return guard;
          |    }
          |
          |    static std::atomic<int> &liveTestGuards() {
          |        static std::atomic<int> count{0};
          |        return count;
          |    }
          |
          |    static ConstructionGuard *unclaimed() {
          |        ConstructionGuard *g = current();
          |        if (g != nullptr && g->claimed_) {
          |            throw std::logic_error("hamr::ConstructionGuard: a guard is for one node, and a node was already constructed in its scope");
          |        }
          |        return g;
          |    }
          |
          |    std::string name_;
          |    rclcpp::NodeOptions options_;
          |    bool testMode_;
          |    bool claimed_ = false;
          |    ConstructionGuard *previous_;
          |};
          |
          |// The outcome of a test API call of an entry point (test/<node>_test_api.hpp)
          |struct TestResult {
          |    bool dispatched = false;  // an entry point ran (false: no event was waiting, production's early exit)
          |    std::vector<std::string> failures;  // the component failures of the call
          |
          |    bool ok() const {
          |        return dispatched && failures.empty();
          |    }
          |
          |    std::string describe() const {
          |        std::string s = dispatched ? "dispatched" : "not dispatched";
          |        for (const std::string &f : failures) {
          |            s += "; " + f;
          |        }
          |        return s;
          |    }
          |};
          |
          |// A test's own initialized rclcpp context, shut down when it ends; the default context is not used
          |class TestContext {
          |public:
          |    TestContext() : context_(std::make_shared<rclcpp::Context>()) {
          |        context_->init(0, nullptr);
          |    }
          |
          |    ~TestContext() {
          |        context_->shutdown("test finished");
          |    }
          |
          |    TestContext(const TestContext &) = delete;
          |    TestContext &operator=(const TestContext &) = delete;
          |
          |    rclcpp::Context::SharedPtr get() const {
          |        return context_;
          |    }
          |
          |private:
          |    rclcpp::Context::SharedPtr context_;
          |};
          |
          |// A node name unique among the processes of a host, <model name>_test_<pid>_<counter> (nodes sharing a name
          |// share its rosout publisher; test processes share a domain when the isolation is off)
          |inline std::string testNodeName(const char *modelName) {
          |    static std::atomic<unsigned long> counter{0};
          |#ifdef _WIN32
          |    const long pid = static_cast<long>(_getpid());
          |#else
          |    const long pid = static_cast<long>(getpid());
          |#endif
          |    return std::string(modelName) + "_test_" + std::to_string(pid) + "_" + std::to_string(++counter);
          |}
          |
          |// Serializes the test API's constructions of test-mode nodes, so tests on several threads can each construct
          |// their own (recursive: a construction nested on one thread reaches the guard, which refuses it)
          |inline std::recursive_mutex &testConstructionMutex() {
          |    static std::recursive_mutex mutex;
          |    return mutex;
          |}
          |
          |// A rate limit for a diagnostic of one node, safe on any thread: allow() is true at most once per period,
          |// the first call's included (the RCLCPP_*_THROTTLE macros keep an unsynchronized static per call site,
          |// shared by every node of the type, which threads dispatching at once race on)
          |class LogThrottle {
          |public:
          |    explicit LogThrottle(std::chrono::milliseconds period) : period_(period) {}
          |
          |    bool allow() {
          |        const std::chrono::steady_clock::time_point now = std::chrono::steady_clock::now();
          |        std::lock_guard<std::mutex> lock(mutex_);
          |        if (logged_ && now - last_ < period_) {
          |            return false;
          |        }
          |        logged_ = true;
          |        last_ = now;
          |        return true;
          |    }
          |
          |    LogThrottle(const LogThrottle &) = delete;
          |    LogThrottle &operator=(const LogThrottle &) = delete;
          |
          |private:
          |    std::mutex mutex_;
          |    const std::chrono::milliseconds period_;
          |    bool logged_ = false;
          |    std::chrono::steady_clock::time_point last_;
          |};
          |
          |// Sets slot to value for its scope and restores the previous value when the scope ends, also on an
          |// exception (the test API's frozen event of a lax handler call, kept across a nested call)
          |template <class T>
          |class ScopedValue {
          |public:
          |    ScopedValue(T &slot, T value) : slot_(slot), saved_(std::move(slot)) {
          |        slot_ = std::move(value);
          |    }
          |
          |    ~ScopedValue() {
          |        slot_ = std::move(saved_);
          |    }
          |
          |    ScopedValue(const ScopedValue &) = delete;
          |    ScopedValue &operator=(const ScopedValue &) = delete;
          |
          |private:
          |    T &slot_;
          |    T saved_;
          |};
          |
          |}  // inline namespace v2
          |}  // namespace hamr
          |
          |// The dispatch hooks: the dispatch code calls HAMR_HOOK at fixed points, publishes through HAMR_PUBLISH
          |// and starts each sporadic dispatch thread through HAMR_HOOK_SPAWN.  Unless HAMR_DISPATCH_HOOKS is defined,
          |// HAMR_HOOK compiles to nothing (its arguments are never evaluated), HAMR_PUBLISH to the publish alone and
          |// HAMR_HOOK_SPAWN to a detached thread.  A test build that defines HAMR_DISPATCH_HOOKS supplies
          |// hamr_dispatch_hooks.hpp with the definitions of HAMR_HOOK and HAMR_HOOK_SPAWN; HAMR_PUBLISH then also
          |// reports each publish, as it happens, through HAMR_HOOK.
          |#ifdef HAMR_DISPATCH_HOOKS
          |#include "hamr_dispatch_hooks.hpp"
          |#define HAMR_PUBLISH(port, index, publisher, msg) \
          |    do { HAMR_HOOK("PUBLISH", port, index, msg); (publisher)->publish(msg); } while (0)
          |#else
          |#define HAMR_HOOK(...) ((void) 0)
          |#define HAMR_PUBLISH(port, index, publisher, msg) (publisher)->publish(msg)
          |#define HAMR_HOOK_SPAWN(...) std::thread(__VA_ARGS__).detach()
          |#endif
          |
          |#elif HAMR_ROS2_SUPPORT_VERSION != 2
          |#error "hamr_ros2_support.hpp: packages generated by different HAMR versions in one program"
          |#endif  // HAMR_ROS2_SUPPORT_HPP
          |"""
    return (IS("src", packageName, "include", packageName, "base_headers", "hamr_ros2_support.hpp"), body, T, IS())
  }

  /** The C++ node package; `gumbox`, the C GUMBOX of its strict nodes with contracts (Ros2GumboxC; empty for
    * none), adds its files and its CMake part. */
  def genCppNodePkg(modelName: String, threadComponents: ISZ[AadlThread], connectionMap: Map[ISZ[String], ISZ[ISZ[String]]],
                    datatypeMap: Map[AadlType, Ros2Datatype], strictAADLMode: B, invertTopicBinding: B,
                    gumbox: Ros2GumboxC.Pkg, reporter: Reporter): ISZ[(ISZ[String], ST, B, ISZ[Marker])] = {
    var files: ISZ[(ISZ[String], ST, B, ISZ[Marker])] = ISZ()

    val converterFiles: ISZ[(ISZ[String], ST, B, ISZ[Marker])] = genCppEnumConverterFiles(modelName, datatypeMap, strictAADLMode)
    val hasConverterFiles: B = (converterFiles.size > 0)

    files = files ++
      genCppNodeFiles(modelName, threadComponents, connectionMap, datatypeMap, hasConverterFiles, strictAADLMode,
                      invertTopicBinding, reporter)
    files = files ++ converterFiles
    files = files :+ genCppExampleTypesFile(modelName, datatypeMap)
    files = files :+ genCppSupportHeaderFile(modelName)
    files = files ++ genCppMsgToStringFile(modelName = modelName, threadComponents = threadComponents,
      datatypeMap = datatypeMap, hasEnumConverter = hasConverterFiles, reporter = reporter).toIS

    // the packages supplying the platform-provided payload types the nodes use
    val nativePackages: ISZ[String] = getNativePackages(threadComponents, datatypeMap)
    files = files :+ genCppCMakeListsFile(modelName = modelName, threadComponents = threadComponents,
      hasEnumConverter = hasConverterFiles, nativePackages = nativePackages, gumbox = gumbox)
    files = files ++ gumbox.files
    files = files :+ genCppPackageFile(modelName, nativePackages)

    return files
  }

  // The distinct ROS packages supplying the platform-provided components among the given threads
  def getNativeExecPackages(threadComponents: ISZ[AadlThread], reporter: Reporter): ISZ[String] = {
    var packages: ISZ[String] = ISZ()
    for (thread <- threadComponents if RosUtil.isPlatformProvidedComponent(thread)) {
      RosUtil.getNativeExecutable(thread, reporter) match {
        case Some((nativePackage, _)) =>
          if (!ISZOps(packages).contains(nativePackage)) {
            packages = packages :+ nativePackage
          }
        case _ =>
      }
    }
    return packages
  }


  //================================================
  //  M i c r o R O S   C   H e l p e r s
  //================================================

  def genMicroRosPackageName(packageNameS: String): String = {
    return s"${packageNameS}${microros_package_name_suffix}"
  }

  // Convert C++ type "pkg_interfaces::msg::Foo" to C struct name "pkg_interfaces__msg__Foo"
  def cppTypeToCStructName(cppType: String): String = {
    return ops.StringOps(cppType).replaceAllLiterally("::", "__")
  }

  // Non-empty parts of splitting C++ type "pkg::msg::Foo" by ':'
  def cppTypeParts(cppType: String): ISZ[String] = {
    return ISZOps(ops.StringOps(cppType).split(c => c == ':')).filter(s => s.size > 0)
  }

  // "pkg_interfaces::msg::Foo" → "ROSIDL_GET_MSG_TYPE_SUPPORT(pkg_interfaces, msg, Foo)"
  def cppTypeToROSIDLSupport(cppType: String): String = {
    val parts = cppTypeParts(cppType)
    return s"ROSIDL_GET_MSG_TYPE_SUPPORT(${parts(0)}, ${parts(1)}, ${parts(2)})"
  }

  // "pkg_interfaces::msg::Foo" → "pkg_interfaces/msg/foo.h"  (using existing snake_case formatter)
  def cppTypeToCHeaderPath(cppType: String): String = {
    return s"${formatDatatypeForInclude(cppType)}.h"
  }

  // Generate C #include lines for a set of C++ type strings
  def genCHeaderFileMsgTypeIncludes(msgTypes: ISZ[String]): ISZ[ST] = {
    var includes: ISZ[ST] = IS()
    for (msgType <- msgTypes) {
      val path = cppTypeToCHeaderPath(msgType)
      includes = includes :+ st"""#include "${path}""""
    }
    return includes
  }

  // Derive the C put function parameter declaration for an out port
  // For data/eventdata ports: "CStructName * msg"  For event ports: no payload param
  def isEventPortType(portType: String): B = {
    return isEventPort(portType)
  }

  //================================================
  //  E x a m p l e   T y p e s
  //================================================

  // Returns "example_TypeName()" for RecordType ports, fallback otherwise.
  // fallback is e.g. "DataType()" for C++ or "{0}" for C.
  def portExampleInit(port: AadlPort, fallback: String,
      datatypeMap: Map[AadlType, Ros2Datatype]): String = {
    portAadlTypeOpt(port) match {
      case Some(aadlType) =>
        aadlType match {
          case _: RecordType =>
            datatypeMap.get(aadlType) match {
              // no example builder is generated for a platform-provided type: its fields are
              // mirrors rather than a layout claim, so codegen cannot construct one
              case Some(dtype) if !dtype.isPlatformProvided => return s"example_${dtype.name}()"
              case _ =>
            }
          case _ =>
        }
      case _ =>
    }
    return fallback
  }

  def cBaseTypeZeroLiteral(ros2TypeName: String): String = {
    if (ros2TypeName == "float32") {
      return "0.0f"
    } else if (ros2TypeName == "float64") {
      return "0.0"
    } else if (ros2TypeName == "bool") {
      return "false"
    } else {
      return "0"
    }
  }

  // Returns C field-init statements for a RecordType's fields, setting all to zero/first-enum-value.
  // accessPrefix ends with ".", e.g. "msg." or "msg.low."
  def genCExampleFieldInits(aadlType: AadlType, accessPrefix: String,
      cppPkgName: String, datatypeMap: Map[AadlType, Ros2Datatype]): ISZ[ST] = {
    val content: ISZ[String] = datatypeMap.get(aadlType).get.content
    val fieldLines: ISZ[String] = ISZOps(content).filter(line => !ops.StringOps(line).contains("="))
    var stmts: ISZ[ST] = IS()
    for (line <- fieldLines) {
      val parts = ops.StringOps(line).split(c => c == ' ')
      val fieldTypeName = parts(0)
      val fieldName = parts(1)
      val fieldAccess: String = st"${accessPrefix}${fieldName}".render
      lookupAadlTypeByRos2Name(fieldTypeName, datatypeMap) match {
        case Some(nestedType) =>
          nestedType match {
            case _: BaseType =>
              val ros2Type = ops.StringOps(datatypeMap.get(nestedType).get.content(0)).split(c => c == ' ')(0)
              if (ros2Type == "string") {
                // TODO: investigate replacing the default heap allocator with a static memory pool allocator
                //       (e.g. via rcutils_allocator_t / micro_ros_utilities) to avoid malloc on embedded targets
                stmts = stmts :+ st"""rosidl_runtime_c__String__assign(&${fieldAccess}.data, "");"""
              } else {
                stmts = stmts :+ st"${fieldAccess}.data = ${cBaseTypeZeroLiteral(ros2Type)};"
              }
            case et: EnumType =>
              val enumContent = datatypeMap.get(nestedType).get.content
              val enumFieldLine = ISZOps(enumContent).filter(l => !ops.StringOps(l).contains("="))(0)
              val enumFieldName = ops.StringOps(enumFieldLine).split(c => c == ' ')(1)
              val firstConstLine = ISZOps(enumContent).filter(l => ops.StringOps(l).contains("="))(0)
              val firstConst = ops.StringOps(ops.StringOps(firstConstLine).split(c => c == ' ')(1)).split(c => c == '=')(0)
              val enumCStructName = cppTypeToCStructName(st"${cppPkgName}_interfaces::msg::${et.simpleName}".render)
              stmts = stmts :+ st"${fieldAccess}.${enumFieldName} = ${enumCStructName}__${firstConst};"
            case _: RecordType =>
              val simpleTypeName = datatypeMap.get(nestedType).get.name
              stmts = stmts :+ st"${fieldAccess} = example_${simpleTypeName}();"
            case _ =>
          }
        case _ =>
      }
    }
    return stmts
  }

  // Returns C++ field-init statements for a RecordType's fields.
  def genCppExampleFieldInits(aadlType: AadlType, accessPrefix: String,
      cppPkgName: String, datatypeMap: Map[AadlType, Ros2Datatype]): ISZ[ST] = {
    val content: ISZ[String] = datatypeMap.get(aadlType).get.content
    val fieldLines: ISZ[String] = ISZOps(content).filter(line => !ops.StringOps(line).contains("="))
    var stmts: ISZ[ST] = IS()
    for (line <- fieldLines) {
      val parts = ops.StringOps(line).split(c => c == ' ')
      val fieldTypeName = parts(0)
      val fieldName = parts(1)
      val fieldAccess: String = st"${accessPrefix}${fieldName}".render
      lookupAadlTypeByRos2Name(fieldTypeName, datatypeMap) match {
        case Some(nestedType) =>
          nestedType match {
            case _: BaseType =>
              val ros2Type = ops.StringOps(datatypeMap.get(nestedType).get.content(0)).split(c => c == ' ')(0)
              if (ros2Type == "string") {
                stmts = stmts :+ st"""${fieldAccess}.data = "";"""
              } else {
                stmts = stmts :+ st"${fieldAccess}.data = ${cBaseTypeZeroLiteral(ros2Type)};"
              }
            case et: EnumType =>
              val enumContent = datatypeMap.get(nestedType).get.content
              val enumFieldLine = ISZOps(enumContent).filter(l => !ops.StringOps(l).contains("="))(0)
              val enumFieldName = ops.StringOps(enumFieldLine).split(c => c == ' ')(1)
              val firstConstLine = ISZOps(enumContent).filter(l => ops.StringOps(l).contains("="))(0)
              val firstConst = ops.StringOps(ops.StringOps(firstConstLine).split(c => c == ' ')(1)).split(c => c == '=')(0)
              val enumCppType = st"${cppPkgName}_interfaces::msg::${et.simpleName}".render
              stmts = stmts :+ st"${fieldAccess}.${enumFieldName} = ${enumCppType}::${firstConst};"
            case _: RecordType =>
              val simpleTypeName = datatypeMap.get(nestedType).get.name
              stmts = stmts :+ st"${fieldAccess} = example_${simpleTypeName}();"
            case _ =>
          }
        case _ =>
      }
    }
    return stmts
  }

  def genMicroRosExampleTypesFile(modelName: String, cppPkgName: String,
      datatypeMap: Map[AadlType, Ros2Datatype]): (ISZ[String], ST, B, ISZ[Marker]) = {
    val microrosPkgName = genMicroRosPackageName(modelName)
    val interfacesPkg = st"${cppPkgName}_interfaces".render

    var includes: ISZ[ST] = IS()
    var forwardDecls: ISZ[ST] = IS()
    var definitions: ISZ[ST] = IS()

    // platform-provided types are skipped: their fields are specification-level mirrors,
    // so codegen cannot construct an example value of the native type
    for (key <- datatypeMap.keys if !datatypeMap.get(key).get.isPlatformProvided) {
      key match {
        case _: RecordType =>
          val typeName = datatypeMap.get(key).get.name
          val cppType = st"${interfacesPkg}::msg::${typeName}".render
          val cStructName = cppTypeToCStructName(cppType)
          includes = includes :+ st"#include \"${cppTypeToCHeaderPath(cppType)}\""
          forwardDecls = forwardDecls :+ st"static inline ${cStructName} example_${typeName}(void);"
          val fieldInits = genCExampleFieldInits(key, "msg.", cppPkgName, datatypeMap)
          val bodyLines: ISZ[ST] = ISZ(st"${cStructName} msg = {0};") ++ fieldInits :+ st"return msg;"
          definitions = definitions :+
            st"""static inline ${cStructName} example_${typeName}(void) {
                |    ${(bodyLines, "\n")}
                |}"""
        case _ =>
      }
    }

    val stringFunctionsInclude: ST =
      if (includes.nonEmpty) st"#include <rosidl_runtime_c/string_functions.h>" else st""

    val fileBody =
      st"""#ifndef EXAMPLE_TYPES_H
          |#define EXAMPLE_TYPES_H
          |
          |${CommentTemplate.doNotEditComment_slash}
          |
          |${(includes, "\n")}
          |${stringFunctionsInclude}
          |
          |${(forwardDecls, "\n")}
          |
          |${(definitions, "\n\n")}
          |
          |#endif  // EXAMPLE_TYPES_H
        """

    val filePath: ISZ[String] = IS("microros_apps", microrosPkgName, "include", microrosPkgName, "base_headers", "example_types.h")
    return (filePath, fileBody, T, IS())
  }

  def genCppExampleTypesFile(modelName: String, datatypeMap: Map[AadlType, Ros2Datatype]): (ISZ[String], ST, B, ISZ[Marker]) = {
    val packageName = genCppPackageName(modelName)
    val interfacesPkg = st"${packageName}_interfaces".render

    var includes: ISZ[ST] = IS()
    var forwardDecls: ISZ[ST] = IS()
    var definitions: ISZ[ST] = IS()

    // platform-provided types are skipped: their fields are specification-level mirrors,
    // so codegen cannot construct an example value of the native type
    for (key <- datatypeMap.keys if !datatypeMap.get(key).get.isPlatformProvided) {
      key match {
        case _: RecordType =>
          val typeName = datatypeMap.get(key).get.name
          val cppType = st"${interfacesPkg}::msg::${typeName}".render
          includes = includes :+ st"#include \"${formatDatatypeForInclude(cppType)}.hpp\""
          forwardDecls = forwardDecls :+ st"static inline ${cppType} example_${typeName}();"
          val fieldInits = genCppExampleFieldInits(key, "msg.", packageName, datatypeMap)
          val bodyLines: ISZ[ST] = ISZ(st"${cppType} msg;") ++ fieldInits :+ st"return msg;"
          definitions = definitions :+
            st"""static inline ${cppType} example_${typeName}() {
                |    ${(bodyLines, "\n")}
                |}"""
        case _ =>
      }
    }

    // The guard is the package's: one translation unit may include the headers of several packages (whose
    // example_<type> functions must then have different type names: they are not in a namespace)
    val guard: String = ops.StringOps(s"${packageName}_EXAMPLE_TYPES_HPP").toUpper
    val fileBody =
      st"""#ifndef ${guard}
          |#define ${guard}
          |
          |${CommentTemplate.doNotEditComment_slash}
          |
          |${(includes, "\n")}
          |
          |${(forwardDecls, "\n")}
          |
          |${(definitions, "\n\n")}
          |
          |#endif  // ${guard}
        """

    val filePath: ISZ[String] = IS("src", packageName, "include", packageName, "base_headers", "example_types.hpp")
    return (filePath, fileBody, T, IS())
  }

  //================================================
  //  C p p   M e s s a g e   T o   S t r i n g
  //================================================

  // Returns an oss << chain fragment for the given AadlType at the given access expression.
  // For BaseType: "accessExpr.data"
  // For EnumType: "enumToString(accessExpr)"
  // For RecordType: "\"TypeName{field1: \" << val1 << \", field2: \" << val2 << \"}\""
  // For ArrayType: an immediately invoked lambda printing "TypeName[e0, e1, ...]" (the elements of the
  // message's arr field, each printed by its element type's chain).  depth is the number of arrays
  // enclosing accessExpr: it names the lambda's locals, so a nested array's loop does not shadow an
  // enclosing one's.
  def genCppOssChain(aadlType: AadlType, accessExpr: String, simpleTypeName: String,
      datatypeMap: Map[AadlType, Ros2Datatype], hasEnumConverter: B, depth: Z): ST = {
    val content: ISZ[String] = datatypeMap.get(aadlType).get.content
    val fieldLines: ISZ[String] = ISZOps(content).filter(line => !ops.StringOps(line).contains("="))
    val r: ST = aadlType match {
      case _: BaseType =>
        st"${accessExpr}.data"
      case _: EnumType =>
        if (hasEnumConverter) {
          st"enumToString(${accessExpr})"
        } else {
          val fieldName = ops.StringOps(fieldLines(0)).split(c => c == ' ')(1)
          st"static_cast<int>(${accessExpr}.${fieldName})"
        }
      case _: RecordType =>
        var parts: ISZ[ST] = IS()
        var isFirst: B = T
        for (line <- fieldLines) {
          val lineParts = ops.StringOps(line).split(c => c == ' ')
          val fieldTypeName = lineParts(0)
          val fieldName = lineParts(1)
          val labelStr: String = if (isFirst) st"${simpleTypeName}{${fieldName}: ".render else st", ${fieldName}: ".render
          isFirst = F
          val nestedAccess: String = st"${accessExpr}.${fieldName}".render
          lookupAadlTypeByRos2Name(fieldTypeName, datatypeMap) match {
            case Some(nestedType) =>
              val innerChain = genCppOssChain(aadlType = nestedType, accessExpr = nestedAccess,
                simpleTypeName = fieldTypeName, datatypeMap = datatypeMap, hasEnumConverter = hasEnumConverter,
                depth = depth)
              parts = parts :+ st""""${labelStr}" << ${innerChain}"""
            case _ =>
              parts = parts :+ st""""${labelStr}" << ${nestedAccess}"""
          }
        }
        st"""${(parts, " << ")} << "}""""
      case at: ArrayType =>
        // an array message has one field, arr, of its base type's message (Ros2Codegen.aadlToRosArrayType;
        // a multi-dimensional array is flattened, row-major, with DIM_i constants)
        val oss: String = st"_oss${depth}".render
        val elem: String = st"_e${depth}".render
        val first: String = st"_first${depth}".render
        val elemChain: ST = datatypeMap.get(at.baseType) match {
          case Some(elemDatatype) =>
            genCppOssChain(aadlType = at.baseType, accessExpr = elem, simpleTypeName = elemDatatype.name,
              datatypeMap = datatypeMap, hasEnumConverter = hasEnumConverter, depth = depth + 1)
          case _ => st"${elem}"
        }
        st"""[&]() { std::ostringstream ${oss}; bool ${first} = true; ${oss} << "${simpleTypeName}["; for (const auto& ${elem} : ${accessExpr}.arr) { if (!${first}) { ${oss} << ", "; } ${first} = false; ${oss} << ${elemChain}; } ${oss} << "]"; return ${oss}.str(); }()"""
      case _ =>
        st""""unknown""""
    }
    return r
  }

  // The node's printers (the package's message_to_string.hpp has them all), or None if none of its data
  // ports has a printable, model-defined type (none, or only platform-provided ones).  Callers use only
  // whether there is one: then the node's header includes message_to_string.hpp and defines
  // MESSAGE_TO_STRING.
  def genCppMsgToStringBlock(component: AadlThread, packageName: String,
      datatypeMap: Map[AadlType, Ros2Datatype], hasEnumConverter: B,
      reporter: Reporter): Option[ST] = {
    val helpers = genCppMsgToStringHelpers(component = component, packageName = packageName, datatypeMap = datatypeMap,
      hasEnumConverter = hasEnumConverter, reporter = reporter)
    if (helpers.isEmpty) {
      return None()
    }
    return Some(st"${(for (h <- helpers) yield h._2, "\n\n")}")
  }

  // The package-wide printers (one per message type of any node's ports), in one header with an include
  // guard, so the headers of two nodes can share a translation unit (a test, the system harness)
  def genCppMsgToStringFile(modelName: String, threadComponents: ISZ[AadlThread],
      datatypeMap: Map[AadlType, Ros2Datatype], hasEnumConverter: B,
      reporter: Reporter): Option[(ISZ[String], ST, B, ISZ[Marker])] = {
    val packageName = genCppPackageName(modelName)
    var types: ISZ[String] = IS()
    var helpers: ISZ[ST] = IS()
    for (comp <- threadComponents; h <- genCppMsgToStringHelpers(component = comp, packageName = packageName,
      datatypeMap = datatypeMap, hasEnumConverter = hasEnumConverter, reporter = reporter)
         if !ISZOps(types).contains(h._1)) {
      types = types :+ h._1
      helpers = helpers :+ h._2
    }
    if (helpers.isEmpty) {
      return None()
    }
    val enumConverterInclude: ST = if (hasEnumConverter) st"""#include "${packageName}/base_headers/enum_converter.hpp"""" else st""
    val body =
      st"""#pragma once
          |
          |${(genCppHeaderFileMsgTypeIncludes(types), "\n")}
          |#include <sstream>
          |#include <string>
          |${enumConverterInclude}
          |
          |${CommentTemplate.doNotEditComment_slash}
          |
          |${(helpers, "\n\n")}
          |"""
    return Some((IS("src", packageName, "include", packageName, "base_headers", "message_to_string.hpp"), body, T, IS()))
  }

  // The printer of each distinct, model-defined message type of the node's ports: (type, printer)
  def genCppMsgToStringHelpers(component: AadlThread, packageName: String,
      datatypeMap: Map[AadlType, Ros2Datatype], hasEnumConverter: B,
      reporter: Reporter): ISZ[(String, ST)] = {
    var seen: ISZ[String] = IS()
    var helpers: ISZ[(String, ST)] = IS()
    for (p <- generatedPorts(component)) {
      val portDatatype = genPortDatatype(p, packageName, datatypeMap, reporter)
      if (!isEventPort(portDatatype)) {
        if (!ISZOps(seen).contains(portDatatype)) {
          seen = seen :+ portDatatype
          val parts = cppTypeParts(portDatatype)
          val simpleTypeName = parts(parts.size - 1)
          portAadlTypeOpt(p) match {
            // no printer is generated for a platform-provided payload: the model's mirror
            // fields (if any) are projections, not the native type's layout
            case Some(rawType) if !RosUtil.isPlatformProvided(rawType) =>
              var aadlType = rawType
              for (key <- datatypeMap.keys) {
                if (key.name == rawType.name) {
                  aadlType = key
                }
              }
              val ossChain = genCppOssChain(aadlType = aadlType, accessExpr = "msg", simpleTypeName = simpleTypeName,
                datatypeMap = datatypeMap, hasEnumConverter = hasEnumConverter, depth = 0)
              helpers = helpers :+ ((portDatatype,
                st"""static inline std::string _messageToString(const ${portDatatype}& msg) {
                    |    std::ostringstream oss;
                    |    oss << ${ossChain};
                    |    return oss.str();
                    |}"""))
            case _ =>
          }
        }
      }
    }
    return helpers
  }

  //================================================
  //  M i c r o R O S   M e s s a g e   T o   S t r i n g
  //================================================

  def ros2BaseTypeFmt(ros2TypeName: String): String = {
    if (ros2TypeName == "float32") {
      return "%f"
    } else if (ros2TypeName == "float64") {
      return "%lf"
    } else if (ros2TypeName == "int8" || ros2TypeName == "int16" || ros2TypeName == "int32" || ros2TypeName == "bool") {
      return "%d"
    } else if (ros2TypeName == "int64") {
      return "%ld"
    } else if (ros2TypeName == "uint8" || ros2TypeName == "uint16" || ros2TypeName == "uint32") {
      return "%u"
    } else if (ros2TypeName == "uint64") {
      return "%lu"
    } else if (ros2TypeName == "char") {
      return "%c"
    } else if (ros2TypeName == "string") {
      return "%s"
    } else {
      return "%p"
    }
  }

  def ros2BaseTypeCast(ros2TypeName: String): String = {
    if (ros2TypeName == "bool") {
      return "(int)"
    } else {
      return ""
    }
  }

  def lookupAadlTypeByRos2Name(name: String, datatypeMap: Map[AadlType, Ros2Datatype]): Option[AadlType] = {
    for (entry <- datatypeMap.entries) {
      if (entry._2.name == name) {
        return Some(entry._1)
      }
    }
    return None()
  }

  // Returns (printf format pattern, snprintf args) for the given AadlType.
  // accessPath ends with "->" (top-level pointer) or "." (nested struct value), e.g. "msg->" or "msg->degrees."
  def genCMsgFmtArgs(aadlType: AadlType, accessPath: String,
      datatypeMap: Map[AadlType, Ros2Datatype], hasEnumConverter: B): (String, ISZ[String]) = {
    val content: ISZ[String] = datatypeMap.get(aadlType).get.content
    val fieldLines: ISZ[String] = ISZOps(content).filter(line => !ops.StringOps(line).contains("="))
    val r: (String, ISZ[String]) = aadlType match {
      case _: BaseType =>
        val ros2Type = ops.StringOps(fieldLines(0)).split(c => c == ' ')(0)
        val fmt = ros2BaseTypeFmt(ros2Type)
        val cast = ros2BaseTypeCast(ros2Type)
        if (ros2Type == "string") {
          (fmt, ISZ(st"${accessPath}data".render))
        } else {
          (fmt, ISZ(st"${cast}${accessPath}data".render))
        }
      case et: EnumType =>
        val fieldName = ops.StringOps(fieldLines(0)).split(c => c == ' ')(1)
        if (hasEnumConverter) {
          ("%s", ISZ(st"enumToString_${et.simpleName}(${accessPath}${fieldName})".render))
        } else {
          ("%d", ISZ(st"(int)(${accessPath}${fieldName})".render))
        }
      case _: RecordType =>
        var fmtParts: ISZ[String] = IS()
        var args: ISZ[String] = IS()
        for (line <- fieldLines) {
          val lineParts = ops.StringOps(line).split(c => c == ' ')
          val ros2TypeName = lineParts(0)
          val fieldName = lineParts(1)
          lookupAadlTypeByRos2Name(ros2TypeName, datatypeMap) match {
            case Some(nestedType) =>
              val subAccessPath = st"${accessPath}${fieldName}.".render
              val (subFmt, subArgs) = genCMsgFmtArgs(nestedType, subAccessPath, datatypeMap, hasEnumConverter)
              fmtParts = fmtParts :+ st"${fieldName}: ${subFmt}".render
              args = args ++ subArgs
            case _ =>
              fmtParts = fmtParts :+ st"${fieldName}: %p".render
              args = args :+ st"(void*)&${accessPath}${fieldName}".render
          }
        }
        (st"${(fmtParts, ", ")}".render, args)
      case _ =>
        ("%p", ISZ(st"(void*)${accessPath}".render))
    }
    return r
  }

  // Generate a MESSAGE_TO_STRING macro block for the given out data ports.
  // Returns None if there are no data out ports.
  def genCMsgToStringBlock(outPorts: ISZ[AadlPort], cppPkgName: String,
      datatypeMap: Map[AadlType, Ros2Datatype], hasEnumConverter: B,
      reporter: Reporter): Option[ST] = {
    var seen: ISZ[String] = IS()
    var helpers: ISZ[ST] = IS()
    var caseLines: ISZ[ST] = IS()
    for (p <- outPorts) {
      val portDatatype = genPortDatatype(p, cppPkgName, datatypeMap, reporter)
      if (!isEventPort(portDatatype)) {
        val cStructName = cppTypeToCStructName(portDatatype)
        if (!ISZOps(seen).contains(cStructName)) {
          seen = seen :+ cStructName
          val parts = cppTypeParts(portDatatype)
          val simpleTypeName = parts(parts.size - 1)
          val helperName = st"_MESSAGE_TO_STRING_${simpleTypeName}".render
          portAadlTypeOpt(p) match {
            // no printer is generated for a platform-provided payload: the model's mirror
            // fields (if any) are projections, not the native type's layout
            case Some(rawType) if !RosUtil.isPlatformProvided(rawType) =>
              var aadlType = rawType
              for (key <- datatypeMap.keys) {
                if (key.name == rawType.name) {
                  aadlType = key
                }
              }
              val (fmt, args) = genCMsgFmtArgs(aadlType, "msg->", datatypeMap, hasEnumConverter)
              val argsSection: ST = if (args.nonEmpty) st",\n        ${(args, ",\n        ")}" else st""
              helpers = helpers :+
                st"""static inline const char* ${helperName}(
                    |        const ${cStructName}* msg, char* _buf, int _buf_size) {
                    |    snprintf(_buf, _buf_size, "${simpleTypeName}{${fmt}}"${argsSection});
                    |    return _buf;
                    |}"""
              caseLines = caseLines :+
                st"    ${cStructName}*: ${helperName}((msg), ${msgToStringBufName}, sizeof(${msgToStringBufName})), \\"
            case _ =>
          }
        }
      }
    }
    if (helpers.isEmpty) {
      return None()
    }
    val macroLines: ISZ[ST] =
      ISZ(st"#define MESSAGE_TO_STRING(msg) _Generic((msg), \\") ++
      caseLines :+
      st"""    default: "(unknown type)")"""
    val block: ST =
      st"""${(helpers, "\n\n")}
          |
          |// Scratch buffer for the printers above, defined once in the node's base source.  It is
          |// declared here rather than defined so that each translation unit including this header
          |// shares one buffer instead of getting a copy.  Sharing is safe because the rclc executor
          |// is single-threaded: no two expansions of MESSAGE_TO_STRING can be live at once.
          |extern char ${msgToStringBufName}[${msgToStringBufSize}];
          |${(macroLines, "\n")}"""
    return Some(block)
  }

  // Whether genCMsgToStringBlock will emit anything, and therefore whether the base source has to
  // define the shared buffer.  Mirrors the block's own filter: an event port carries no payload,
  // and no printer is generated for a platform-provided payload.  Deliberately avoids
  // genPortDatatype so that asking the question a second time cannot duplicate a diagnostic.
  def hasCMsgToString(outPorts: ISZ[AadlPort]): B = {
    for (p <- outPorts) {
      if (!p.isInstanceOf[AadlEventPort]) {
        portAadlTypeOpt(p) match {
          case Some(t) if !RosUtil.isPlatformProvided(t) => return T
          case _ =>
        }
      }
    }
    return F
  }

  //================================================
  //  M i c r o R O S   B a s e   H e a d e r
  //================================================

  // The topics of an out port's publishers, for everything that declares, creates, uses or counts them
  def microRosPublisherTopicNames(outPort: AadlPort, connectionMap: Map[ISZ[String], ISZ[ISZ[String]]],
                                  invertTopicBinding: B): ISZ[String] = {
    val derived: ISZ[String] =
      if (!invertTopicBinding && connectionMap.get(outPort.path).nonEmpty) getPortNames(connectionMap.get(outPort.path).get)
      else getPortNames(IS(outPort.path.toISZ))
    return publisherTopicNames(outPort, derived)
  }

  def genMicroRosPublisherStructFields(outPorts: ISZ[AadlPort], cppPkgName: String,
                                      datatypeMap: Map[AadlType, Ros2Datatype],
                                      connectionMap: Map[ISZ[String], ISZ[ISZ[String]]],
                                      invertTopicBinding: B, reporter: Reporter): ISZ[ST] = {
    var fields: ISZ[ST] = IS()
    for (p <- outPorts) {
      val portName = genPortName(p)
      val portDatatype = genPortDatatype(p, cppPkgName, datatypeMap, reporter)
      val numPubs: Z = microRosPublisherTopicNames(p, connectionMap, invertTopicBinding).size
      if (numPubs == 1) {
        fields = fields :+ st"rcl_publisher_t ${portName}_publisher;"
      } else {
        var i: Z = 1
        while (i <= numPubs) {
          fields = fields :+ st"rcl_publisher_t ${portName}_publisher_${i};"
          i = i + 1
        }
      }
      // Where put_<port> leaves a value until sendOutputs releases it at the end of the dispatch.
      if (isEventPort(portDatatype)) {
        fields = fields :+
          st"""// ${p.identifier}: an event port carries no payload, so the flag is the whole record
              |bool ${portName}_out_hasValue;"""
      } else {
        val cType = cppTypeToCStructName(portDatatype)
        fields = fields :+
          st"""// ${p.identifier}: the copy is required -- put_${p.identifier} is handed a pointer to a
              |// local in the entry point, and sendOutputs runs after that frame is gone
              |${cType} ${portName}_out;
              |bool ${portName}_out_hasValue;"""
      }
    }
    return fields
  }

  // Staged outputs start empty, for the same belt-and-braces reason the queue flags do.
  def genMicroRosOutputStagingInits(outPorts: ISZ[AadlPort]): ISZ[ST] = {
    var inits: ISZ[ST] = IS()
    for (p <- outPorts) {
      inits = inits :+ st"self->${genPortName(p)}_out_hasValue = false;"
    }
    return inits
  }

  def genMicroRosPutFunctionDecls(outPorts: ISZ[AadlPort], nodeName: String, cppPkgName: String,
                                  datatypeMap: Map[AadlType, Ros2Datatype],
                                  reporter: Reporter): ISZ[ST] = {
    var decls: ISZ[ST] = IS()
    for (p <- outPorts) {
      val portId = p.identifier
      val portDatatype = genPortDatatype(p, cppPkgName, datatypeMap, reporter)
      if (isEventPort(portDatatype)) {
        decls = decls :+ st"void put_${portId}(${nodeName}_base_t * self);"
      } else {
        val cType = cppTypeToCStructName(portDatatype)
        decls = decls :+ st"void put_${portId}(${nodeName}_base_t * self, ${cType} * msg);"
      }
    }
    return decls
  }

  def genMicroRosSubscriberStructFields(inPorts: ISZ[AadlPort], cppPkgName: String,
                                        datatypeMap: Map[AadlType, Ros2Datatype],
                                        reporter: Reporter): ISZ[ST] = {
    var fields: ISZ[ST] = IS()
    for (p <- inPorts) {
      val portName = genPortName(p)
      val portDatatype = genPortDatatype(p, cppPkgName, datatypeMap, reporter)
      val cType = cppTypeToCStructName(portDatatype)
      fields = fields :+ st"rcl_subscription_t ${portName}_subscription;"
      fields = fields :+ st"${cType} ${portName}_msg;"
    }
    return fields
  }

  def genMicroRosSubscriptionInits(inPorts: ISZ[AadlPort], cppPkgName: String,
                                    datatypeMap: Map[AadlType, Ros2Datatype],
                                    invertTopicBinding: B,
                                    connectionMap: Map[ISZ[String], ISZ[ISZ[String]]],
                                    reporter: Reporter): ISZ[ST] = {
    var inits: ISZ[ST] = IS()
    for (p <- inPorts) {
      val portName = genPortName(p)
      val portDatatype = genPortDatatype(p, cppPkgName, datatypeMap, reporter)
      val rosidlSupport = cppTypeToROSIDLSupport(portDatatype)
      val derivedTopicName: String =
        if (invertTopicBinding && connectionMap.get(p.path).nonEmpty)
          getPortNames(connectionMap.get(p.path).get)(0)
        else
          getPortNames(IS(p.path.toISZ))(0)
      val topicName: String = subscriptionTopicNames(p, ISZ(derivedTopicName))(0)
      inits = inits :+
        st"""RCL_CHECK(rclc_subscription_init_default(
            |    &self->${portName}_subscription,
            |    &self->node,
            |    ${rosidlSupport},
            |    "${topicName}"));
          """
    }
    return inits
  }

  def genMicroRosHandleForwardDecls(inPorts: ISZ[AadlPort], nodeName: String, cppPkgName: String,
                                     datatypeMap: Map[AadlType, Ros2Datatype],
                                     reporter: Reporter): ISZ[ST] = {
    val nodeNameBase = s"${nodeName}_base"
    var decls: ISZ[ST] = IS()
    for (p <- inPorts) {
      if (!p.isInstanceOf[AadlDataPort]) {
        val portId = p.identifier
        val portDatatype = genPortDatatype(p, cppPkgName, datatypeMap, reporter)
        val cType = cppTypeToCStructName(portDatatype)
        if (isEventPort(portDatatype)) {
          decls = decls :+ st"void ${nodeName}_handle_${portId}(${nodeNameBase}_t * self);"
        } else {
          decls = decls :+ st"void ${nodeName}_handle_${portId}(${nodeNameBase}_t * self, const ${cType} * msg);"
        }
      }
    }
    return decls
  }

  // On a sporadic node the arrival is the dispatch, so a handler invocation is followed by the
  // release of whatever it staged.  A data-port callback is not a dispatch and gets neither.
  // The statements are joined as a sequence rather than spliced into the call line: an ST holding
  // a newline picks up the indentation of the column it is interpolated at.
  def genMicroRosSubscriptionCallbacks(inPorts: ISZ[AadlPort], nodeName: String, cppPkgName: String,
                                        datatypeMap: Map[AadlType, Ros2Datatype],
                                        hasOutPorts: B,
                                        reporter: Reporter): ISZ[ST] = {
    @strictpure def dispatchStmts(handlerCall: ST): ISZ[ST] =
      if (hasOutPorts) ISZ(handlerCall, st"${nodeName}_sendOutputs(g_self);")
      else ISZ(handlerCall)

    var callbacks: ISZ[ST] = IS()
    for (p <- inPorts) {
      val portName = genPortName(p)
      val portId = p.identifier
      val portDatatype = genPortDatatype(p, cppPkgName, datatypeMap, reporter)
      val cType = cppTypeToCStructName(portDatatype)
      if (p.isInstanceOf[AadlDataPort]) {
        // An empty function body in generated code reads like an oversight, so the emitted comment
        // has to say why it is not one.  rclc rejects a NULL callback
        // (rclc_executor_add_subscription checks it), and the executor has already taken the
        // message into ${portName}_msg -- the buffer it was registered with, and the same storage
        // get_${p.identifier} returns -- so the latch is done before this runs.  Copying msgin into
        // it would assign the buffer to itself.
        callbacks = callbacks :+
          st"""static void ${portName}_subscription_callback(const void * msgin)
              |{
              |    // Intentionally does nothing.  A data port latches its newest value, and the
              |    // executor has already written that value into ${portName}_msg: it is the
              |    // buffer handed to rclc_executor_add_subscription, so rcl_take fills it before
              |    // this callback is invoked, and get_${p.identifier} returns that same storage.
              |    //
              |    // The function exists because rclc requires a non-NULL callback to register the
              |    // subscription, and the subscription is what makes the executor take at all.
              |    (void)msgin;
              |}
            """
      } else if (isEventPort(portDatatype)) {
        callbacks = callbacks :+
          st"""static void ${portName}_subscription_callback(const void * msgin)
              |{
              |    (void)msgin;
              |    if (g_self != NULL) {
              |        ${(dispatchStmts(st"${nodeName}_handle_${portId}(g_self);"), "\n")}
              |    }
              |}
            """
      } else {
        callbacks = callbacks :+
          st"""static void ${portName}_subscription_callback(const void * msgin)
              |{
              |    const ${cType} * msg = (const ${cType} *) msgin;
              |    if (g_self != NULL) {
              |        ${(dispatchStmts(st"${nodeName}_handle_${portId}(g_self, msg);"), "\n")}
              |    }
              |}
            """
      }
    }
    return callbacks
  }

  // Ring buffer state for the queued ports of a periodic node.  An event port carries no payload,
  // so only its pending count is kept -- the ring would hold nothing but copies of Empty.
  def genMicroRosEventQueueStructFields(queuedPorts: ISZ[AadlPort], cppPkgName: String,
                                        datatypeMap: Map[AadlType, Ros2Datatype],
                                        reporter: Reporter): ISZ[ST] = {
    var fields: ISZ[ST] = IS()
    for (p <- queuedPorts) {
      val portName = genPortName(p)
      val portDatatype = genPortDatatype(p, cppPkgName, datatypeMap, reporter)
      val payloadNote: ST =
        if (isEventPort(portDatatype)) st"// An event port carries no payload."
        else
          st"""// The payload stays in ${portName}_msg, which the executor
              |// writes before it invokes the callback."""
      fields = fields :+
        st"""// ${p.identifier}: only the AADL default Queue_Size of 1 is supported, so an
            |// arrival needs no ring -- just the two flags below.
            |${payloadNote}
            |bool ${portName}_pending;
            |bool ${portName}_hasEvent;"""
    }
    return fields
  }

  // Subscription callbacks for a periodic node.  A data port latches, exactly as on a sporadic
  // node; a queued port enqueues rather than invoking a handler, because on a periodic node the
  // entry point is driven by the timer and not by the arrival.
  def genMicroRosPeriodicSubscriptionCallbacks(inPorts: ISZ[AadlPort], cppPkgName: String,
                                               datatypeMap: Map[AadlType, Ros2Datatype],
                                               reporter: Reporter): ISZ[ST] = {
    var callbacks: ISZ[ST] = IS()
    for (p <- inPorts) {
      val portName = genPortName(p)
      val portDatatype = genPortDatatype(p, cppPkgName, datatypeMap, reporter)
      if (p.isInstanceOf[AadlDataPort]) {
        // An empty function body in generated code reads like an oversight, so the emitted comment
        // has to say why it is not one.  rclc rejects a NULL callback
        // (rclc_executor_add_subscription checks it), and the executor has already taken the
        // message into ${portName}_msg -- the buffer it was registered with, and the same storage
        // get_${p.identifier} returns -- so the latch is done before this runs.  Copying msgin into
        // it would assign the buffer to itself.
        callbacks = callbacks :+
          st"""static void ${portName}_subscription_callback(const void * msgin)
              |{
              |    // Intentionally does nothing.  A data port latches its newest value, and the
              |    // executor has already written that value into ${portName}_msg: it is the
              |    // buffer handed to rclc_executor_add_subscription, so rcl_take fills it before
              |    // this callback is invoked, and get_${p.identifier} returns that same storage.
              |    //
              |    // The function exists because rclc requires a non-NULL callback to register the
              |    // subscription, and the subscription is what makes the executor take at all.
              |    (void)msgin;
              |}
            """
      } else {
        // Queued arrival on a periodic node.  Registered ON_NEW_DATA, so rclc invokes this only
        // when it has taken a message, and msgin is the buffer registered with the executor --
        // ${portName}_msg for an event data port.  The payload is therefore already where
        // get_${p.identifier} will look for it, and recording the arrival is all that is left.
        callbacks = callbacks :+
          st"""static void ${portName}_subscription_callback(const void * msgin)
              |{
              |    (void)msgin;
              |    if (g_self != NULL) {
              |        if (g_self->${portName}_pending) {
              |            // An arrival is already waiting for the next dispatch.  Queue_Size is 1, so
              |            // this one replaces it, matching AADL's default DropOldest overflow handling.
              |            LOG_WARN("${p.identifier}: overwrote an arrival that no dispatch had consumed");
              |        }
              |        g_self->${portName}_pending = true;
              |    }
              |}
            """
      }
    }
    return callbacks
  }

  // Zeroing is belt-and-braces: the runner declares the node struct with static storage duration,
  // so this state already starts zeroed.  Stating it keeps the queues correct if a node is ever
  // re-initialized, and documents the starting state at the point it matters.
  def genMicroRosEventQueueInits(queuedPorts: ISZ[AadlPort], cppPkgName: String,
                                 datatypeMap: Map[AadlType, Ros2Datatype],
                                 reporter: Reporter): ISZ[ST] = {
    var inits: ISZ[ST] = IS()
    for (p <- queuedPorts) {
      val portName = genPortName(p)
      inits = inits :+
        st"""self->${portName}_pending = false;
            |self->${portName}_hasEvent = false;"""
    }
    return inits
  }

  // Enacts AADL's dispatch-time dequeue: each queued port yields at most one arrival per dispatch,
  // and yields it whether or not the entry point reads the port (Dequeue_Protocol defaults to
  // OneItem).  _hasEvent therefore means "what this dispatch received", not "what is pending now".
  //
  // Note what this does NOT do.  It does not freeze anything -- the rclc executor is
  // single-threaded, so no callback can run while the entry point does, and inputs are stable for
  // the dispatch whether or not this function exists.  The dequeue is the part that is load
  // bearing; without it a second get_<port> call in one dispatch would consume twice.
  def genMicroRosReceiveInputs(queuedPorts: ISZ[AadlPort], nodeName: String, cppPkgName: String,
                               datatypeMap: Map[AadlType, Ros2Datatype],
                               reporter: Reporter): ST = {
    val nodeNameBase = s"${nodeName}_base"
    var bodies: ISZ[ST] = IS()
    for (p <- queuedPorts) {
      val portName = genPortName(p)
      bodies = bodies :+
        st"""self->${portName}_hasEvent = self->${portName}_pending;
            |self->${portName}_pending = false;"""
    }
    return (
      st"""static void ${nodeName}_receiveInputs(${nodeNameBase}_t * self)
          |{
          |    ${(bodies, "\n")}
          |}""")
  }

  def genMicroRosEventGetDecls(queuedPorts: ISZ[AadlPort], nodeName: String, cppPkgName: String,
                               datatypeMap: Map[AadlType, Ros2Datatype],
                               reporter: Reporter): ISZ[ST] = {
    val nodeNameBase = s"${nodeName}_base"
    var decls: ISZ[ST] = IS()
    for (p <- queuedPorts) {
      val portId = p.identifier
      val portDatatype = genPortDatatype(p, cppPkgName, datatypeMap, reporter)
      val cType = cppTypeToCStructName(portDatatype)
      if (isEventPort(portDatatype)) {
        decls = decls :+ st"// true when an event was dequeued for this dispatch\nbool has_${portId}(${nodeNameBase}_t * self);"
      } else {
        decls = decls :+ st"// the message dequeued for this dispatch, or NULL if none arrived\n${cType} * get_${portId}(${nodeNameBase}_t * self);"
      }
    }
    return decls
  }

  def genMicroRosEventGetImpls(queuedPorts: ISZ[AadlPort], nodeName: String, cppPkgName: String,
                               datatypeMap: Map[AadlType, Ros2Datatype],
                               reporter: Reporter): ISZ[ST] = {
    val nodeNameBase = s"${nodeName}_base"
    var impls: ISZ[ST] = IS()
    for (p <- queuedPorts) {
      val portId = p.identifier
      val portName = genPortName(p)
      val portDatatype = genPortDatatype(p, cppPkgName, datatypeMap, reporter)
      val cType = cppTypeToCStructName(portDatatype)
      if (isEventPort(portDatatype)) {
        impls = impls :+
          st"""bool has_${portId}(${nodeNameBase}_t * self)
              |{
              |    return self->${portName}_hasEvent;
              |}
            """
      } else {
        impls = impls :+
          st"""${cType} * get_${portId}(${nodeNameBase}_t * self)
              |{
              |    return self->${portName}_hasEvent ? &self->${portName}_msg : NULL;
              |}
            """
      }
    }
    return impls
  }

  def genMicroRosSubscriptionExecutorAdds(inPorts: ISZ[AadlPort]): ISZ[ST] = {
    var adds: ISZ[ST] = IS()
    for (p <- inPorts) {
      val portName = genPortName(p)
      adds = adds :+
        st"RCL_CHECK(rclc_executor_add_subscription(&self->executor, &self->${portName}_subscription, &self->${portName}_msg, ${portName}_subscription_callback, ON_NEW_DATA));"
    }
    return adds
  }

  def genMicroRosGetFunctionDecls(dataInPorts: ISZ[AadlPort], nodeName: String, cppPkgName: String,
                                   datatypeMap: Map[AadlType, Ros2Datatype],
                                   reporter: Reporter): ISZ[ST] = {
    val nodeNameBase = s"${nodeName}_base"
    var decls: ISZ[ST] = IS()
    for (p <- dataInPorts) {
      val portId = p.identifier
      val portDatatype = genPortDatatype(p, cppPkgName, datatypeMap, reporter)
      val cType = cppTypeToCStructName(portDatatype)
      decls = decls :+ st"${cType} * get_${portId}(${nodeNameBase}_t * self);"
    }
    return decls
  }

  def genMicroRosGetFunctionImpls(dataInPorts: ISZ[AadlPort], nodeName: String, cppPkgName: String,
                                   datatypeMap: Map[AadlType, Ros2Datatype],
                                   reporter: Reporter): ISZ[ST] = {
    val nodeNameBase = s"${nodeName}_base"
    var impls: ISZ[ST] = IS()
    for (p <- dataInPorts) {
      val portId = p.identifier
      val portName = genPortName(p)
      val portDatatype = genPortDatatype(p, cppPkgName, datatypeMap, reporter)
      val cType = cppTypeToCStructName(portDatatype)
      impls = impls :+
        st"""${cType} * get_${portId}(${nodeNameBase}_t * self)
            |{
            |    return &self->${portName}_msg;
            |}
          """
    }
    return impls
  }

  def genMicroRosBaseNodeHeaderFile(microrosPkgName: String, cppPkgName: String, component: AadlThread,
                                    connectionMap: Map[ISZ[String], ISZ[ISZ[String]]],
                                    datatypeMap: Map[AadlType, Ros2Datatype],
                                    hasEnumConverter: B, invertTopicBinding: B,
                                    reporter: Reporter): (ISZ[String], ST, B, ISZ[Marker]) = {
    val nodeName = genNodeName(component)
    val nodeNameBase = s"${nodeName}_base"
    val fileName = s"${nodeNameBase}${c_src_node_header_name_suffix}"
    val guardName = ops.StringOps(s"${nodeNameBase}_h").toUpper

    val outPorts = ISZOps(generatedPorts(component)).filter(p => p.direction == Direction.Out)
    val inPorts = ISZOps(generatedPorts(component)).filter(p => p.direction == Direction.In)
    val dataInPorts = ISZOps(inPorts).filter(p => p.isInstanceOf[AadlDataPort])

    var msgTypes: ISZ[String] = IS()
    for (p <- generatedPorts(component)) {
      val portDatatype = genPortDatatype(p, cppPkgName, datatypeMap, reporter)
      if (!ISZOps(msgTypes).contains(portDatatype)) {
        msgTypes = msgTypes :+ portDatatype
      }
    }

    val msgIncludes = genCHeaderFileMsgTypeIncludes(msgTypes)
    val publisherFields = genMicroRosPublisherStructFields(outPorts, cppPkgName, datatypeMap, connectionMap, invertTopicBinding, reporter)
    val putDecls = genMicroRosPutFunctionDecls(outPorts, nodeName, cppPkgName, datatypeMap, reporter)
    val enumConverterInclude: ST = if (hasEnumConverter) st"""#include "${microrosPkgName}/base_headers/enum_converter.h"""" else st""
    val exampleTypesInclude: ST = st"""#include "${microrosPkgName}/base_headers/example_types.h""""
    val msgToStringBlockOpt = genCMsgToStringBlock(outPorts, cppPkgName, datatypeMap, hasEnumConverter, reporter)
    val msgToStringSection: ST = msgToStringBlockOpt match {
      case Some(block) => st"\n${block}\n"
      case _ => st""
    }

    val queuedInPorts = microRosQueuedInPorts(component)
    val subscriberFields = genMicroRosSubscriberStructFields(inPorts, cppPkgName, datatypeMap, reporter)
    val queueFields = genMicroRosEventQueueStructFields(queuedInPorts, cppPkgName, datatypeMap, reporter)
    val queueFieldSection: ST =
      if (queueFields.nonEmpty)
        st"""
            |
            |    // Arrivals wait here for the next dispatch -- see ${nodeName}_receiveInputs
            |    ${(queueFields, "\n")}"""
      else st""
    val subscriptionFieldSection: ST =
      if (subscriberFields.nonEmpty)
        st"""    //=================================================
            |    //  S u b s c r i p t i o n s
            |    //=================================================
            |    ${(subscriberFields, "\n")}${queueFieldSection}
            |
            |"""
      else st""

    val callbackAndTimerSection: ST =
      if (isSporadic(component)) {
        st"""${subscriptionFieldSection}    //=================================================
            |    //  E x e c u t o r
            |    //=================================================
            |    rclc_executor_t executor;"""
      } else {
        st"""${subscriptionFieldSection}    //=================================================
            |    //  C a l l b a c k   a n d   T i m e r
            |    //=================================================
            |    rcl_timer_t period_timer;
            |    rclc_executor_t executor;"""
      }

    val getDecls = genMicroRosGetFunctionDecls(dataInPorts, nodeName, cppPkgName, datatypeMap, reporter)
    val getSection: ST =
      if (getDecls.nonEmpty)
        st"""
            |//=================================================
            |//  D a t a   P o r t   A c c e s s
            |//=================================================
            |
            |${(getDecls, "\n")}
            |"""
      else st""

    val eventGetDecls = genMicroRosEventGetDecls(queuedInPorts, nodeName, cppPkgName, datatypeMap, reporter)
    val eventGetSection: ST =
      if (eventGetDecls.nonEmpty)
        st"""
            |//=================================================
            |//  Q u e u e d   P o r t   A c c e s s
            |//=================================================
            |
            |${(eventGetDecls, "\n")}
            |"""
      else st""

    // stdbool is pulled in only where the queue flags need it, so nodes without queued ports keep
    // byte-identical output.  These are joined as a sequence rather than spliced into the
    // #include <stdio.h> line: an ST holding a newline picks up the indentation of the column it
    // is interpolated at, which would push the conditional include out to stdio's end column.
    val systemIncludes: ISZ[ST] =
      if (queuedInPorts.nonEmpty) ISZ(st"#include <stdio.h>", st"#include <stdbool.h>")
      else ISZ(st"#include <stdio.h>")

    val fileBody =
      st"""#ifndef ${guardName}
          |#define ${guardName}
          |
          |${CommentTemplate.doNotEditComment_slash}
          |
          |${(systemIncludes, "\n")}
          |#include <rcl/rcl.h>
          |#include <rclc/rclc.h>
          |#include <rclc/executor.h>
          |#include <rcutils/logging_macros.h>
          |${(msgIncludes, "\n")}
          |${enumConverterInclude}
          |${exampleTypesInclude}
          |
          |// Logger name used by the LOG_* macros.  It defaults to the node name and is
          |// updated to the node's actual logger name (rcl_node_get_logger_name) during
          |// ${nodeNameBase}_init.
          |extern const char * ${nodeName}_logger_name;
          |
          |#define LOG_INFO(fmt, ...) RCUTILS_LOG_INFO_NAMED(${nodeName}_logger_name, fmt, ##__VA_ARGS__)
          |#define LOG_WARN(fmt, ...) RCUTILS_LOG_WARN_NAMED(${nodeName}_logger_name, fmt, ##__VA_ARGS__)
          |#define LOG_ERROR(fmt, ...) RCUTILS_LOG_ERROR_NAMED(${nodeName}_logger_name, fmt, ##__VA_ARGS__)
          |
          |// rcl/rclc report entity-creation failures by return code rather than by trapping,
          |// and on an MCU the usual causes -- an exhausted RMW_UXRCE_MAX_* pool, an
          |// unreachable agent -- are exactly the ones worth seeing.  Running on past one
          |// leaves a node that spins normally but silently never publishes or receives, so
          |// ${nodeNameBase}_init stops at the first failure and hands the status back.
          |// Expands to a return, so it is usable only in a function returning rcl_ret_t.
          |#define RCL_CHECK(fn) do { rcl_ret_t rc_ = (fn); if (rc_ != RCL_RET_OK) { LOG_ERROR("rcl call failed at %s:%d with status %d", __FILE__, __LINE__, (int) rc_); return rc_; } } while (0)
          |${msgToStringSection}
          |
          |//=================================================
          |//  N o d e   S t a t e
          |//=================================================
          |
          |typedef struct {
          |    rcl_node_t node;
          |    rclc_support_t support;
          |    rcl_allocator_t allocator;
          |
          |    //=================================================
          |    //  C o m m u n i c a t i o n
          |    //=================================================
          |    ${(publisherFields, "\n")}
          |
          |${callbackAndTimerSection}
          |} ${nodeNameBase}_t;
          |
          |// Returns RCL_RET_OK, or the status of the first rcl/rclc call that failed.
          |rcl_ret_t ${nodeNameBase}_init(${nodeNameBase}_t * self);
          |void ${nodeNameBase}_spin(${nodeNameBase}_t * self);
          |
          |//=================================================
          |//  C o m m u n i c a t i o n
          |//=================================================
          |
          |${(putDecls, "\n")}
          |${getSection}${eventGetSection}
          |#endif  // ${guardName}
        """

    val filePath: ISZ[String] = IS("microros_apps", microrosPkgName, "include", microrosPkgName, "base_headers", fileName)
    return (filePath, fileBody, T, IS())
  }

  //================================================
  //  M i c r o R O S   B a s e   S o u r c e
  //================================================

  def genMicroRosPublisherInits(outPorts: ISZ[AadlPort], nodeName: String, cppPkgName: String,
                                datatypeMap: Map[AadlType, Ros2Datatype],
                                connectionMap: Map[ISZ[String], ISZ[ISZ[String]]],
                                invertTopicBinding: B, reporter: Reporter): ISZ[ST] = {
    var inits: ISZ[ST] = IS()
    for (p <- outPorts) {
      val portName = genPortName(p)
      val portDatatype = genPortDatatype(p, cppPkgName, datatypeMap, reporter)
      val rosidlSupport = cppTypeToROSIDLSupport(portDatatype)

      val topicNames: ISZ[String] = microRosPublisherTopicNames(p, connectionMap, invertTopicBinding)

      if (topicNames.size == 1) {
        inits = inits :+
          st"""RCL_CHECK(rclc_publisher_init_default(
              |    &self->${portName}_publisher,
              |    &self->node,
              |    ${rosidlSupport},
              |    "${topicNames(0)}"));
            """
      } else {
        var i: Z = 1
        while (i <= topicNames.size) {
          val topic = topicNames(i - 1)
          inits = inits :+
            st"""RCL_CHECK(rclc_publisher_init_default(
                |    &self->${portName}_publisher_${i},
                |    &self->node,
                |    ${rosidlSupport},
                |    "${topic}"));
              """
          i = i + 1
        }
      }
    }
    return inits
  }

  // put_<port> no longer publishes.  AADL releases a dispatch's outputs at its completion rather
  // than as the entry point produces them, so each put stages into the node struct and
  // <node>_sendOutputs releases the staged set once the entry point has returned.  An observer
  // therefore never sees half of a dispatch's output.
  def genMicroRosPutFunctionImpls(outPorts: ISZ[AadlPort], nodeName: String, cppPkgName: String,
                                  datatypeMap: Map[AadlType, Ros2Datatype],
                                  reporter: Reporter): ISZ[ST] = {
    var impls: ISZ[ST] = IS()
    for (p <- outPorts) {
      val portId = p.identifier
      val portName = genPortName(p)
      val portDatatype = genPortDatatype(p, cppPkgName, datatypeMap, reporter)

      if (isEventPort(portDatatype)) {
        impls = impls :+
          st"""void put_${portId}(${nodeName}_base_t * self)
              |{
              |    self->${portName}_out_hasValue = true;
              |}
            """
      } else {
        val cType = cppTypeToCStructName(portDatatype)
        impls = impls :+
          st"""void put_${portId}(${nodeName}_base_t * self, ${cType} * msg)
              |{
              |    self->${portName}_out = *msg;
              |    self->${portName}_out_hasValue = true;
              |}
            """
      }
    }
    return impls
  }

  // Releases everything the dispatch staged, then clears the flags so the next dispatch starts
  // empty.  This is the only place generated micro-ROS code calls rcl_publish.
  def genMicroRosSendOutputs(outPorts: ISZ[AadlPort], nodeName: String, cppPkgName: String,
                             datatypeMap: Map[AadlType, Ros2Datatype],
                             connectionMap: Map[ISZ[String], ISZ[ISZ[String]]],
                             invertTopicBinding: B, reporter: Reporter): ST = {
    val nodeNameBase = s"${nodeName}_base"
    var bodies: ISZ[ST] = IS()
    for (p <- outPorts) {
      val portId = p.identifier
      val portName = genPortName(p)
      val portDatatype = genPortDatatype(p, cppPkgName, datatypeMap, reporter)
      val cType = cppTypeToCStructName(portDatatype)
      val numPubs: Z = microRosPublisherTopicNames(p, connectionMap, invertTopicBinding).size
      val msgArg: String = if (isEventPort(portDatatype)) "&msg" else s"&self->${portName}_out"

      var publishStmts: ISZ[ST] = IS()
      if (numPubs == 1) {
        publishStmts = IS(st"""rcl_ret_t ret = rcl_publish(&self->${portName}_publisher, ${msgArg}, NULL);
                              |if (ret != RCL_RET_OK) {
                              |    LOG_ERROR("Failed to publish ${portId}");
                              |}""")
      } else {
        var i: Z = 1
        while (i <= numPubs) {
          publishStmts = publishStmts :+
            st"""rcl_ret_t ret${i} = rcl_publish(&self->${portName}_publisher_${i}, ${msgArg}, NULL);
                |if (ret${i} != RCL_RET_OK) {
                |    LOG_ERROR("Failed to publish ${portId} (${i})");
                |}"""
          i = i + 1
        }
      }

      var inner: ISZ[ST] = IS()
      if (isEventPort(portDatatype)) {
        inner = inner :+ st"${cType} msg;" :+ st"${cType}__init(&msg);"
      }
      inner = inner ++ publishStmts
      inner = inner :+ st"self->${portName}_out_hasValue = false;"

      bodies = bodies :+
        st"""if (self->${portName}_out_hasValue) {
            |    ${(inner, "\n")}
            |}"""
    }
    return (
      st"""static void ${nodeName}_sendOutputs(${nodeNameBase}_t * self)
          |{
          |    ${(bodies, "\n")}
          |}""")
  }

  // The user-editable block holding this node's rcl arguments.  Its contents are preserved
  // across regeneration, so it is the deployment-time seam for remap rules, domain id,
  // enclave, log levels, etc.  Embedded micro-ROS targets have no command line, so this
  // array -- rather than argc/argv -- is how arguments reach rcl, identically on host-Linux
  // and on an MCU.
  val nodeOptionsMarker: BlockMarker = BlockMarker(
    id = "NODE OPTIONS - additions within these tags will be preserved when re-running Codegen",
    beginPrefix = "//",
    optBeginSuffix = None(),
    endPrefix = "//",
    optEndSuffix = None())

  // File-scope escape hatch for storage codegen cannot derive from the model.  Kept separate
  // from the node_options block so that block stays purely about rcl arguments -- the codegen
  // report treats an edited node_options as "this node carries remap rules the model-level
  // consistency checks cannot see", which stops being a meaningful signal if unrelated globals
  // live there too.
  val userDeclarationsMarker: BlockMarker = BlockMarker(
    id = "USER DECLARATIONS - additions within these tags will be preserved when re-running Codegen",
    beginPrefix = "//",
    optBeginSuffix = None(),
    endPrefix = "//",
    optEndSuffix = None())

  // Init-time counterpart, emitted after any model-derived buffer attachments so a user rule
  // overrides rather than races the generated one, and before the executor is initialized so
  // storage is in place before a message can be delivered.
  val userInitMarker: BlockMarker = BlockMarker(
    id = "USER INIT - additions within these tags will be preserved when re-running Codegen",
    beginPrefix = "//",
    optBeginSuffix = None(),
    endPrefix = "//",
    optEndSuffix = None())

  // Both are emitted unconditionally.  The generated buffer section renders to nothing when a
  // payload has no bounded mirror fields, which is precisely the case -- an opaque mirror, as in
  // the structure and naming mockups -- where the user has the most need of somewhere to write.
  def genMicroRosUserDeclarations(): ST = {
    return (
      st"""${userDeclarationsMarker.beginMarker}
          |// Storage for message fields codegen could not size from the model, e.g. a sequence
          |// or string field of a platform-provided type whose mirror declares no dimensions:
          |//     static float joy_axes_buf[8];
          |${userDeclarationsMarker.endMarker}""")
  }

  def genMicroRosUserInit(): ST = {
    return (
      st"""${userInitMarker.beginMarker}
          |// Attach storage declared above to the corresponding message fields, e.g.:
          |//     self->proc_ttj_joy_msg.axes.data = joy_axes_buf;
          |//     self->proc_ttj_joy_msg.axes.capacity = 8;
          |//     self->proc_ttj_joy_msg.axes.size = 0;
          |${userInitMarker.endMarker}""")
  }

  // The seed content is behaviorally inert: rcl accepts an empty "--ros-args" section, and
  // keeping the array non-empty makes the initializer valid ISO C (T a[] = {} is not).
  def genMicroRosNodeOptions(): ST = {
    return (
      st"""${nodeOptionsMarker.beginMarker}
          |// Add rcl arguments after "--ros-args", e.g. a remap rule binding one of this
          |// node's topics to a preexisting node's topic:
          |//     "-r", "some_port:=/some/other/topic"
          |// Write the match side of a remap rule relative (no leading '/') so that it keeps
          |// matching if the node is later placed in a namespace.
          |static const char * const node_options[] = {
          |    "--ros-args"
          |};
          |${nodeOptionsMarker.endMarker}""")
  }

  // rcl parses node_options only when rcl was built with RCL_COMMAND_LINE_ENABLED=ON, which is why
  // the generated colcon.meta sets it unconditionally.  It only ever bites on embedded targets:
  // the option defaults to ON, and micro_ros_setup disables it solely in its cross-compiled
  // configs (zephyr, generate_lib, ...) to save footprint -- its host config leaves the default
  // alone.  So on host the rules are parsed whether or not the meta file was applied.
  // Micro-ROS is static-memory: the rclc executor deserializes each received message into a
  // pre-allocated struct the node supplies, and a sequence field arrives as a {data, size,
  // capacity} triple whose storage the node must attach before the executor runs.  Capacities are
  // compile-time constants from the mirror, so the storage is a static array -- no heap, no added
  // dependency on micro_ros_utilities, and buffer sizes stay greppable back to the model.
  //
  // Undersizing is silent: ucdr sets an error flag and writes no elements, the typesupport
  // recovers by delivering the field with size 0 (or, if it is the final member, fails the whole
  // message so rmw_take reports "no data").  Neither reaches the application as a diagnostic.
  def genMicroRosSequenceBuffers(inPorts: ISZ[AadlPort]): ISZ[ST] = {
    var decls: ISZ[ST] = ISZ()
    for (p <- inPorts) {
      portAadlTypeOpt(p) match {
        case Some(aadlType) =>
          for (f <- mirrorSequenceFields(aadlType)) {
            val (fieldName, cType, capacity) = f
            decls = decls :+ st"static ${cType} ${genPortName(p)}_${fieldName}_buf[${capacity}];"
          }
        case _ =>
      }
    }
    return decls
  }

  // Both sections render to nothing when no port has a bounded sequence field, so nodes without
  // one keep byte-identical output.
  def genMicroRosSequenceBufferSection(inPorts: ISZ[AadlPort]): ST = {
    val decls = genMicroRosSequenceBuffers(inPorts)
    if (decls.isEmpty) {
      return st""
    }
    return (
      st"""
          |// Static receive buffers for the bounded sequence fields of subscription messages.
          |// Capacities come from the model's mirror dimensions -- see the design doc's
          |// Micro-ROS Memory Configuration.
          |${(decls, "\n")}
        """)
  }

  def genMicroRosSequenceInitSection(inPorts: ISZ[AadlPort]): ST = {
    val inits = genMicroRosSequenceInits(inPorts)
    if (inits.isEmpty) {
      return st""
    }
    return (
      st"""
          |
          |    // Attach the static receive buffers before the executor can deliver a message
          |    ${(inits, "\n")}""")
  }

  def genMicroRosSequenceInits(inPorts: ISZ[AadlPort]): ISZ[ST] = {
    var inits: ISZ[ST] = ISZ()
    for (p <- inPorts) {
      portAadlTypeOpt(p) match {
        case Some(aadlType) =>
          val portName = genPortName(p)
          for (f <- mirrorSequenceFields(aadlType)) {
            val (fieldName, _, capacity) = f
            inits = inits :+
              st"""self->${portName}_msg.${fieldName}.data = ${portName}_${fieldName}_buf;
                  |self->${portName}_msg.${fieldName}.capacity = ${capacity};
                  |self->${portName}_msg.${fieldName}.size = 0;"""
          }
        case _ =>
      }
    }
    return inits
  }

  // --strict-aadl-mode governs the generated ROS 2 nodes (rclcpp or rclpy) only.  Micro-ROS nodes
  // generate strict semantics
  // unconditionally, so a model built without the flag still gets frozen inputs and outputs
  // released at dispatch completion on its micro-ROS half.  That is deliberate rather than an
  // oversight -- lax's distinguishing behaviour is unreachable on rclc, whose executor is
  // single-threaded, so no callback can interleave with the entry point to be observed mid-dispatch.
  //
  // Reported rather than left implicit because it is the one place where a mixed system does not
  // do what the command line appears to say.  Info, not a warning: nothing here needs fixing.
  //
  // nodesLanguage is the language of the generated ROS 2 nodes, so the message names the client
  // library the user actually gets.
  def reportMicroRosDispatchSemantics(microRosThreads: ISZ[AadlThread], strictAadlMode: B,
                                      nodesLanguage: CodegenNodesCodeLanguage.Type, reporter: Reporter): Unit = {
    if (microRosThreads.isEmpty) {
      return
    }
    val names: ISZ[String] = for (t <- microRosThreads) yield t.identifier
    val clientLibrary: String = clientLibraryName(nodesLanguage)
    val flagNote: String =
      if (strictAadlMode) s"The flag was given, so the ${clientLibrary} nodes match them."
      else s"The flag was not given, so the ${clientLibrary} nodes are lax while these are not."
    reporter.info(None(), RosUtil.toolName,
      st"""micro-ROS nodes always generate AADL strict semantics, whatever --strict-aadl-mode says:
          |inputs are frozen for the dispatch and outputs are released together at its completion.
          |${flagNote}
          |Affected: ${(names, ", ")}.""".render)
  }

  // A micro-ROS subscription whose payload codegen cannot fully size is a latent silent-drop:
  // the native type may have unbounded fields the mirror says nothing about.  Codegen only knows
  // the model, so it cannot confirm which native fields are unbounded -- it reports what it could
  // not size and leaves the decision to the modeler.
  def validateMicroRosCapacities(microRosThreads: ISZ[AadlThread], reporter: Reporter): Unit = {
    for (thread <- microRosThreads;
         p <- generatedPorts(thread) if p.direction == Direction.In) {
      portAadlTypeOpt(p) match {
        case Some(aadlType) if RosUtil.isPlatformProvided(aadlType) =>
          val sized = mirrorSequenceFields(aadlType)
          val mirrored: B = aadlType match {
            case r: RecordType => r.fields.nonEmpty
            case _ => F
          }
          if (!mirrored) {
            reporter.warn(p.posOpt, RosUtil.toolName,
              st"""${thread.identifier}.${p.identifier} receives the opaque platform-provided type ${aadlType.name},
                  |so codegen cannot size its static receive buffer.  If the native type has unbounded fields
                  |(sequences or strings), mirror them with dimensions or attach storage in the preserved block --
                  |otherwise an oversized message is delivered with the field empty, or dropped without a diagnostic.""".render)
          } else if (sized.isEmpty) {
            reporter.warn(p.posOpt, RosUtil.toolName,
              st"""${thread.identifier}.${p.identifier} receives ${aadlType.name}, whose mirror declares no bounded
                  |sequence fields.  Any unbounded native field is unsized, and overflow of an unsized field is
                  |silent -- the field arrives empty or the message is dropped with no diagnostic.""".render)
          }
        case _ =>
      }
    }
  }

  // rcl_logging_configure is declared in rcl/logging.h, which is pulled in only when a rosout
  // out port makes the generated init call it
  @strictpure def genMicroRosBaseNodeIncludes(microrosPkgName: String, nodeNameBase: String, component: AadlThread): ST =
    if (RosUtil.producesRosout(component))
      st"""#include "${microrosPkgName}/base_headers/${nodeNameBase}${c_src_node_header_name_suffix}"
          |#include "rcl/logging.h""""
    else st"""#include "${microrosPkgName}/base_headers/${nodeNameBase}${c_src_node_header_name_suffix}""""

  def genMicroRosSupportInit(component: AadlThread): ST = {
    val supportInit: ST =
      st"""rcl_init_options_t init_options = rcl_get_zero_initialized_init_options();
          |RCL_CHECK(rcl_init_options_init(&init_options, self->allocator));
          |
          |RCL_CHECK(rclc_support_init_with_options(
          |    &self->support,
          |    (int) (sizeof(node_options) / sizeof(node_options[0])), node_options,
          |    &init_options, &self->allocator));"""

    if (!RosUtil.producesRosout(component)) {
      // no rosout out port: logging stays console-only (rcutils to stderr)
      return supportInit
    }

    // A rosout out port is the micro-ROS enablement trigger.  The /rosout publisher is created
    // and driven by rcl as a side effect of this call, never by application code -- which is why
    // no publisher or put_ API is generated for the port.
    return (
      st"""${supportInit}
          |
          |// Route this node's own log records to /rosout.  Requires the firmware to be built
          |// with RCL_LOGGING_ENABLED=ON plus a backend; see microros_apps/colcon.meta.
          |// Checked because the failure mode is invisible otherwise: the node runs, but its
          |// log records never reach /rosout and any node subscribed to them just sees silence.
          |RCL_CHECK(rcl_logging_configure(&self->support.context.global_arguments, &self->allocator));""")
  }

  def genMicroRosBaseNodeCFile(microrosPkgName: String, cppPkgName: String, component: AadlThread,
                               connectionMap: Map[ISZ[String], ISZ[ISZ[String]]],
                               datatypeMap: Map[AadlType, Ros2Datatype],
                               invertTopicBinding: B, reporter: Reporter): (ISZ[String], ST, B, ISZ[Marker]) = {
    val nodeName = genNodeName(component)
    val nodeNameBase = s"${nodeName}_base"
    val fileName = s"${nodeNameBase}${c_src_node_name_suffix}"

    val outPorts = ISZOps(generatedPorts(component)).filter(p => p.direction == Direction.Out)
    val inPorts = ISZOps(generatedPorts(component)).filter(p => p.direction == Direction.In)
    val dataInPorts = ISZOps(inPorts).filter(p => p.isInstanceOf[AadlDataPort])

    // The one definition backing the extern the base header declares.  Emitted only when that
    // header actually declares it, so the two stay in step.
    val msgToStringBufDef: ST =
      if (hasCMsgToString(outPorts))
        st"""
            |// Shared scratch buffer for MESSAGE_TO_STRING; declared extern in the base header so
            |// every translation unit including it uses this one rather than a copy of its own.
            |char ${msgToStringBufName}[${msgToStringBufSize}];
            |"""
      else st""

    val publisherInits = genMicroRosPublisherInits(outPorts, nodeName, cppPkgName, datatypeMap, connectionMap, invertTopicBinding, reporter)
    val putImpls = genMicroRosPutFunctionImpls(outPorts, nodeName, cppPkgName, datatypeMap, reporter)
    val sendOutputsSection: ST =
      if (outPorts.nonEmpty)
        st"""${genMicroRosSendOutputs(outPorts, nodeName, cppPkgName, datatypeMap, connectionMap, invertTopicBinding, reporter)}
            |
            |"""
      else st""
    // Every dispatch ends by releasing what it staged.  A node with no out ports has nothing to
    // release, so the call is omitted rather than emitted empty.
    val sendOutputsCall: ST = if (outPorts.nonEmpty) st"\n${nodeName}_sendOutputs(g_self);" else st""
    val stagingInits = genMicroRosOutputStagingInits(outPorts)
    val stagingInitSection: ST =
      if (stagingInits.nonEmpty)
        st"""
            |
            |    // Staged outputs start empty
            |    ${(stagingInits, "\n")}
            |"""
      else st""

    // Both dispatch protocols subscribe to every in port now; what differs is what the callback
    // does with the message.  A sporadic node's callback invokes the port's handler directly; a
    // periodic node's latches a data port or enqueues a queued one for the next dispatch.
    val queuedInPorts = microRosQueuedInPorts(component)
    val subscriptionCallbacks: ISZ[ST] =
      if (isSporadic(component)) genMicroRosSubscriptionCallbacks(inPorts, nodeName, cppPkgName, datatypeMap, outPorts.nonEmpty, reporter)
      else genMicroRosPeriodicSubscriptionCallbacks(inPorts, cppPkgName, datatypeMap, reporter)
    val subscriptionInits = genMicroRosSubscriptionInits(inPorts, cppPkgName, datatypeMap, invertTopicBinding, connectionMap, reporter)
    val executorAdds = genMicroRosSubscriptionExecutorAdds(inPorts)
    val getImpls = genMicroRosGetFunctionImpls(dataInPorts, nodeName, cppPkgName, datatypeMap, reporter)

    val subscriptionCallbackSection: ST =
      if (subscriptionCallbacks.nonEmpty)
        st"""//=================================================
            |//  S u b s c r i p t i o n   C a l l b a c k s
            |//=================================================
            |
            |${(subscriptionCallbacks, "\n")}"""
      else st""

    // The whole setup block, rather than a subscriptions fragment, so that a node with nothing to
    // subscribe to renders exactly the text it did before the periodic receive path existed --
    // an empty fragment on its own template line would leave a stray blank line behind.
    val connectionSetupSection: ST =
      if (subscriptionInits.nonEmpty)
        st"""    // Setting up connections
            |    ${(publisherInits, "\n")}
            |    // Setting up subscriptions
            |    ${(subscriptionInits, "\n")}${genMicroRosSequenceInitSection(inPorts)}"""
      else
        st"""    // Setting up connections
            |    ${(publisherInits, "\n")}"""

    val getSection: ST =
      if (getImpls.nonEmpty)
        st"""
            |//=================================================
            |//  D a t a   P o r t   A c c e s s
            |//=================================================
            |
            |${(getImpls, "\n")}"""
      else st""

    val fileBody: ST =
      if (isSporadic(component)) {
        val handleForwardDecls = genMicroRosHandleForwardDecls(inPorts, nodeName, cppPkgName, datatypeMap, reporter)
        val numHandles: Z = inPorts.size
        st"""${genMicroRosBaseNodeIncludes(microrosPkgName, nodeNameBase, component)}
            |
            |${CommentTemplate.invertedMarkerComment_slash}
            |
            |// Forward declarations of user compute entry points
            |${(handleForwardDecls, "\n")}
            |
            |// Static instance pointer for subscription callback context (heap-free, MCU-compatible)
            |static ${nodeNameBase}_t * g_self = NULL;
            |${msgToStringBufDef}
            |// Logger name used by the LOG_* macros; updated to the node's actual logger
            |// name once the node has been initialized
            |const char * ${nodeName}_logger_name = "${nodeName}";
            |
            |${genMicroRosNodeOptions()}
            |${genMicroRosSequenceBufferSection(inPorts)}
            |${genMicroRosUserDeclarations()}
            |
            |${sendOutputsSection}${subscriptionCallbackSection}
            |//=================================================
            |//  I n i t i a l i z a t i o n
            |//=================================================
            |
            |rcl_ret_t ${nodeNameBase}_init(${nodeNameBase}_t * self)
            |{
            |    g_self = self;
            |
            |    self->allocator = rcl_get_default_allocator();
            |
            |    ${genMicroRosSupportInit(component)}
            |
            |    RCL_CHECK(rclc_node_init_default(&self->node, "${nodeName}", "${RosUtil.getRosNamespace(component)}", &self->support));
            |
            |    // Retrieve the node's registered logger name for use by the LOG_* macros
            |    const char * logger_name = rcl_node_get_logger_name(&self->node);
            |    if (logger_name != NULL) {
            |        ${nodeName}_logger_name = logger_name;
            |    }
            |
            |${connectionSetupSection}${stagingInitSection}
            |
            |    ${genMicroRosUserInit()}
            |
            |    RCL_CHECK(rclc_executor_init(&self->executor, &self->support.context, ${numHandles}, &self->allocator));
            |    ${(executorAdds, "\n")}
            |
            |    return RCL_RET_OK;
            |}
            |
            |void ${nodeNameBase}_spin(${nodeNameBase}_t * self)
            |{
            |    rclc_executor_spin(&self->executor);
            |}
            |
            |//=================================================
            |//  C o m m u n i c a t i o n
            |//=================================================
            |
            |${(putImpls, "\n")}${getSection}
          """
      } else {
        val periodNs = RosUtil.periodNs(component, reporter)
        // One handle for the period timer, plus one per subscription.
        val numHandles: Z = inPorts.size + 1

        // Both sections render to nothing when the node subscribes to no port, so a periodic node
        // without in ports keeps byte-identical output.
        val contextComment: ST =
          if (subscriptionCallbacks.nonEmpty)
            st"""// Static instance pointer for timer and subscription callback context
                |// (heap-free, MCU-compatible)"""
          else st"// Static instance pointer for timer callback context (heap-free, MCU-compatible)"

        // Carries its own leading separator so that the empty case collapses to the single blank
        // line that preceded the timer section before subscriptions existed here.
        val periodicCallbackSection: ST =
          if (subscriptionCallbacks.nonEmpty) st"\n\n${subscriptionCallbackSection}"
          else st"\n"

        val queueInits = genMicroRosEventQueueInits(queuedInPorts, cppPkgName, datatypeMap, reporter)
        val queueInitSection: ST =
          if (queueInits.nonEmpty)
            st"""
                |
                |    // Queued ports start empty
                |    ${(queueInits, "\n")}
                |"""
          else st""
        val queueAndStagingInitSection: ST = st"${queueInitSection}${stagingInitSection}"

        val eventGetImpls = genMicroRosEventGetImpls(queuedInPorts, nodeName, cppPkgName, datatypeMap, reporter)
        val eventGetSection: ST =
          if (eventGetImpls.nonEmpty)
            st"""
                |//=================================================
                |//  Q u e u e d   P o r t   A c c e s s
                |//=================================================
                |
                |${(eventGetImpls, "\n")}"""
          else st""

        // The dequeue step runs before the entry point, so a dispatch sees a value frozen for its
        // duration rather than one the executor may replace mid-dispatch.
        val receiveInputsSection: ST =
          if (queuedInPorts.nonEmpty)
            st"""${genMicroRosReceiveInputs(queuedInPorts, nodeName, cppPkgName, datatypeMap, reporter)}
                |
                |"""
          else st""
        val timerBody: ST =
          if (queuedInPorts.nonEmpty)
            st"""${nodeName}_receiveInputs(g_self);
                |${nodeName}_timeTriggered(g_self);${sendOutputsCall}"""
          else st"${nodeName}_timeTriggered(g_self);${sendOutputsCall}"

        st"""${genMicroRosBaseNodeIncludes(microrosPkgName, nodeNameBase, component)}
            |
            |${CommentTemplate.invertedMarkerComment_slash}
            |
            |// Forward declaration of user compute entry point
            |void ${nodeName}_timeTriggered(${nodeNameBase}_t * self);
            |
            |${contextComment}
            |static ${nodeNameBase}_t * g_self = NULL;
            |${msgToStringBufDef}
            |// Logger name used by the LOG_* macros; updated to the node's actual logger
            |// name once the node has been initialized
            |const char * ${nodeName}_logger_name = "${nodeName}";
            |
            |${genMicroRosNodeOptions()}
            |${genMicroRosSequenceBufferSection(inPorts)}
            |${genMicroRosUserDeclarations()}${periodicCallbackSection}
            |//=================================================
            |//  C a l l b a c k   a n d   T i m e r
            |//=================================================
            |
            |${sendOutputsSection}${receiveInputsSection}static void period_timer_callback(rcl_timer_t * timer, int64_t last_call_time)
            |{
            |    (void)timer;
            |    (void)last_call_time;
            |    if (g_self != NULL) {
            |        ${timerBody}
            |    }
            |}
            |
            |//=================================================
            |//  I n i t i a l i z a t i o n
            |//=================================================
            |
            |rcl_ret_t ${nodeNameBase}_init(${nodeNameBase}_t * self)
            |{
            |    g_self = self;
            |
            |    self->allocator = rcl_get_default_allocator();
            |
            |    ${genMicroRosSupportInit(component)}
            |
            |    RCL_CHECK(rclc_node_init_default(&self->node, "${nodeName}", "${RosUtil.getRosNamespace(component)}", &self->support));
            |
            |    // Retrieve the node's registered logger name for use by the LOG_* macros
            |    const char * logger_name = rcl_node_get_logger_name(&self->node);
            |    if (logger_name != NULL) {
            |        ${nodeName}_logger_name = logger_name;
            |    }
            |
            |${connectionSetupSection}${queueAndStagingInitSection}
            |    // timeTriggered callback timer
            |    RCL_CHECK(rclc_timer_init_default(
            |        &self->period_timer,
            |        &self->support,
            |        ${periodNs}, // ns
            |        period_timer_callback));
            |
            |    ${genMicroRosUserInit()}
            |
            |    RCL_CHECK(rclc_executor_init(&self->executor, &self->support.context, ${numHandles}, &self->allocator));
            |    RCL_CHECK(rclc_executor_add_timer(&self->executor, &self->period_timer));
            |    ${(executorAdds, "\n")}
            |
            |    return RCL_RET_OK;
            |}
            |
            |void ${nodeNameBase}_spin(${nodeNameBase}_t * self)
            |{
            |    rclc_executor_spin(&self->executor);
            |}
            |
            |//=================================================
            |//  C o m m u n i c a t i o n
            |//=================================================
            |
            |${(putImpls, "\n")}${getSection}${eventGetSection}
          """
      }

    val filePath: ISZ[String] = IS("microros_apps", microrosPkgName, "src", "base_code", fileName)
    return (filePath, fileBody, T, IS(nodeOptionsMarker, userDeclarationsMarker, userInitMarker))
  }

  //================================================
  //  M i c r o R O S   R u n n e r
  //================================================

  def genMicroRosRunnerFile(microrosPkgName: String, component: AadlThread): (ISZ[String], ST, B, ISZ[Marker]) = {
    val nodeName = genNodeName(component)
    val nodeNameBase = s"${nodeName}_base"
    val fileName = s"${nodeName}${c_node_runner_name_suffix}"

    val fileBody =
      st"""#include "${microrosPkgName}/user_headers/${nodeName}${c_src_node_header_name_suffix}"
          |
          |${CommentTemplate.doNotEditComment_slash}
          |
          |static ${nodeNameBase}_t node;
          |
          |int main(int argc, char ** argv)
          |{
          |    (void)argc;
          |    (void)argv;
          |
          |    // A failure here means the node could not create the entities it needs, so
          |    // spinning would busy-wait forever on a node that can never publish or
          |    // receive.  Exiting non-zero instead lets the launching layer notice.
          |    rcl_ret_t init_status = ${nodeNameBase}_init(&node);
          |    if (init_status != RCL_RET_OK) {
          |        LOG_ERROR("${nodeName} initialization failed with status %d; aborting", (int) init_status);
          |        return 1;
          |    }
          |
          |    // Invoke initialize entry point
          |    ${nodeName}_initialize(&node);
          |
          |    LOG_INFO("${nodeName} infrastructure set up");
          |
          |    ${nodeNameBase}_spin(&node);
          |
          |    return 0;
          |}
        """

    val filePath: ISZ[String] = IS("microros_apps", microrosPkgName, "src", "base_code", fileName)
    return (filePath, fileBody, T, IS())
  }

  //================================================
  //  M i c r o R O S   U s e r   C o d e
  //================================================

  def genMicroRosUserNodeHeaderFile(microrosPkgName: String, cppPkgName: String, component: AadlThread,
                                     datatypeMap: Map[AadlType, Ros2Datatype],
                                     reporter: Reporter): (ISZ[String], ST, B, ISZ[Marker]) = {
    val nodeName = genNodeName(component)
    val nodeNameBase = s"${nodeName}_base"
    val fileName = s"${nodeName}${c_src_node_header_name_suffix}"
    val guardName = ops.StringOps(s"${nodeName}_src_h").toUpper

    val computeEntryPointDecls: ST =
      if (isSporadic(component)) {
        val inPorts = ISZOps(generatedPorts(component)).filter(p => p.direction == Direction.In)
        val handleDecls = genMicroRosHandleForwardDecls(inPorts, nodeName, cppPkgName, datatypeMap, reporter)
        st"${(handleDecls, "\n")}"
      } else {
        st"void ${nodeName}_timeTriggered(${nodeNameBase}_t * self);"
      }

    val fileBody =
      st"""#ifndef ${guardName}
          |#define ${guardName}
          |
          |${CommentTemplate.doNotEditComment_slash}
          |
          |#include "${microrosPkgName}/base_headers/${nodeNameBase}${c_src_node_header_name_suffix}"
          |
          |//=================================================
          |//  I n i t i a l i z e    E n t r y    P o i n t
          |//=================================================
          |void ${nodeName}_initialize(${nodeNameBase}_t * self);
          |
          |//=================================================
          |//  C o m p u t e    E n t r y    P o i n t
          |//=================================================
          |${computeEntryPointDecls}
          |
          |#endif  // ${guardName}
        """

    val filePath: ISZ[String] = IS("microros_apps", microrosPkgName, "include", microrosPkgName, "user_headers", fileName)
    return (filePath, fileBody, T, IS())
  }

  def genMicroRosUserNodeCFile(microrosPkgName: String, cppPkgName: String, component: AadlThread,
                               datatypeMap: Map[AadlType, Ros2Datatype],
                               hasEnumConverter: B, reporter: Reporter): (ISZ[String], ST, B, ISZ[Marker]) = {
    val nodeName = genNodeName(component)
    val nodeNameBase = s"${nodeName}_base"
    val fileName = s"${nodeName}${c_src_node_name_suffix}"

    val outPorts = ISZOps(generatedPorts(component)).filter(p => p.direction == Direction.Out)
    val enumConverterInclude: ST = if (hasEnumConverter) st"""#include "${microrosPkgName}/base_headers/enum_converter.h"""" else st""

    val computeSection: ST =
      if (isSporadic(component)) {
        val inPorts = ISZOps(generatedPorts(component)).filter(p => p.direction == Direction.In)
        val dataInPorts = ISZOps(inPorts).filter(p => p.isInstanceOf[AadlDataPort])
        val eventInPorts = ISZOps(inPorts).filter(p => !p.isInstanceOf[AadlDataPort])

        var dataPortExamples: ISZ[ST] = IS()
        for (dp <- dataInPorts) {
          val dpId = dp.identifier
          val dpDatatype = genPortDatatype(dp, cppPkgName, datatypeMap, reporter)
          val dpCType = cppTypeToCStructName(dpDatatype)
          dataPortExamples = dataPortExamples :+
            st"""${dpCType} * ${dpId} = get_${dpId}(self);"""
        }

        var examplePublishes: ISZ[ST] = IS()
        for (p <- outPorts) {
          val portId = p.identifier
          val portDatatype = genPortDatatype(p, cppPkgName, datatypeMap, reporter)
          if (isEventPort(portDatatype)) {
            examplePublishes = examplePublishes :+ st"put_${portId}(self);"
          } else {
            val cType = cppTypeToCStructName(portDatatype)
            val initExpr = portExampleInit(p, "{0}", datatypeMap)
            examplePublishes = examplePublishes :+
              st"""${cType} ${portId} = ${initExpr};
                  |put_${portId}(self, &${portId});
                  |${genCSentLog(p)}"""
          }
        }

        var handlers: ISZ[ST] = IS()
        var isFirstHandler: B = T
        for (p <- eventInPorts) {
          val portId = p.identifier
          val portDatatype = genPortDatatype(p, cppPkgName, datatypeMap, reporter)
          val cType = cppTypeToCStructName(portDatatype)

          var extraBodyLines: ISZ[ST] = IS()
          if (isFirstHandler) {
            isFirstHandler = F
            if (dataPortExamples.nonEmpty) {
              extraBodyLines = extraBodyLines :+ st""
              extraBodyLines = extraBodyLines :+ st"    // example receiving messages on data ports"
              for (ex <- dataPortExamples) {
                extraBodyLines = extraBodyLines :+ st"    ${ex}"
              }
            }
            if (examplePublishes.nonEmpty) {
              extraBodyLines = extraBodyLines :+ st""
              extraBodyLines = extraBodyLines :+ st"    // example publishing messages"
              for (ex <- examplePublishes) {
                extraBodyLines = extraBodyLines :+ st"    ${ex}"
              }
            }
          }

          if (isEventPort(portDatatype)) {
            var bodyLines: ISZ[ST] = IS(st"    // Handle ${portId} event")
            bodyLines = bodyLines :+ st"""    LOG_INFO("Received ${portId}");"""
            for (l <- extraBodyLines) {
              bodyLines = bodyLines :+ l
            }
            handlers = handlers :+
              st"""void ${nodeName}_handle_${portId}(${nodeNameBase}_t * self)
                  |{
                  |${(bodyLines, "\n")}
                  |}
                """
          } else {
            var bodyLines: ISZ[ST] = IS(st"    // Handle ${portId} msg")
            bodyLines = bodyLines :+ st"    ${genCppReceivedLogC(p, portId)}"
            for (l <- extraBodyLines) {
              bodyLines = bodyLines :+ l
            }
            handlers = handlers :+
              st"""void ${nodeName}_handle_${portId}(${nodeNameBase}_t * self, const ${cType} * msg)
                  |{
                  |${(bodyLines, "\n")}
                  |}
                """
          }
        }

        st"""//=================================================
            |//  C o m p u t e    E n t r y    P o i n t
            |//=================================================
            |${(handlers, "\n")}"""
      } else {
        // A periodic node samples its data ports at the top of each dispatch: the subscription
        // callback has latched the newest value, and get_<port>() hands back a pointer to it.
        val inPorts = ISZOps(generatedPorts(component)).filter(p => p.direction == Direction.In)
        val dataInPorts = ISZOps(inPorts).filter(p => p.isInstanceOf[AadlDataPort])
        var dataPortExamples: ISZ[ST] = IS()
        for (dp <- dataInPorts) {
          val dpId = dp.identifier
          val dpDatatype = genPortDatatype(dp, cppPkgName, datatypeMap, reporter)
          val dpCType = cppTypeToCStructName(dpDatatype)
          dataPortExamples = dataPortExamples :+
            st"""${dpCType} * ${dpId} = get_${dpId}(self);"""
        }

        // A queued port yields at most one arrival per dispatch, and may yield none, so each
        // example is written as the presence test the entry point has to make.
        var queuedPortExamples: ISZ[ST] = IS()
        for (qp <- microRosQueuedInPorts(component)) {
          val qpId = qp.identifier
          val qpDatatype = genPortDatatype(qp, cppPkgName, datatypeMap, reporter)
          val qpCType = cppTypeToCStructName(qpDatatype)
          if (isEventPort(qpDatatype)) {
            queuedPortExamples = queuedPortExamples :+
              st"""if (has_${qpId}(self)) {
                  |    LOG_INFO("Received ${qpId}");
                  |}"""
          } else {
            queuedPortExamples = queuedPortExamples :+
              st"""${qpCType} * ${qpId} = get_${qpId}(self);
                  |if (${qpId} != NULL) {
                  |    ${genCppReceivedLogC(qp, qpId)}
                  |}"""
          }
        }

        var examplePublishes: ISZ[ST] = IS()
        for (p <- outPorts) {
          val portId = p.identifier
          val portDatatype = genPortDatatype(p, cppPkgName, datatypeMap, reporter)
          if (isEventPort(portDatatype)) {
            examplePublishes = examplePublishes :+ st"put_${portId}(self);"
          } else {
            val cType = cppTypeToCStructName(portDatatype)
            val initExpr = portExampleInit(p, "{0}", datatypeMap)
            examplePublishes = examplePublishes :+
              st"""${cType} ${portId} = ${initExpr};
                  |put_${portId}(self, &${portId});
                  |${genCSentLog(p)}"""
          }
        }

        val receiveSection: ST =
          if (dataPortExamples.nonEmpty)
            st"""
                |    // example receiving messages on data ports
                |    ${(dataPortExamples, "\n")}
                |"""
          else st""

        val queuedSection: ST =
          if (queuedPortExamples.nonEmpty)
            st"""
                |    // example receiving queued arrivals -- at most one per port per dispatch
                |    ${(queuedPortExamples, "\n")}
                |"""
          else st""

        st"""//=================================================
            |//  C o m p u t e    E n t r y    P o i n t
            |//=================================================
            |void ${nodeName}_timeTriggered(${nodeNameBase}_t * self)
            |{
            |    // Handle communication
            |${receiveSection}${queuedSection}
            |    // Example publishing messages
            |    ${(examplePublishes, "\n")}
            |}"""
      }

    val fileBody =
      st"""#include "${microrosPkgName}/user_headers/${nodeName}${c_src_node_header_name_suffix}"
          |${enumConverterInclude}
          |
          |${CommentTemplate.safeToEditComment_slash}
          |
          |//=================================================
          |//  I n i t i a l i z e    E n t r y    P o i n t
          |//=================================================
          |void ${nodeName}_initialize(${nodeNameBase}_t * self)
          |{
          |    LOG_INFO("Initialize Entry Point invoked");
          |
          |    // Initialize the node
          |}
          |
          |${computeSection}
        """

    val filePath: ISZ[String] = IS("microros_apps", microrosPkgName, "src", "user_code", fileName)
    return (filePath, fileBody, F, IS())
  }

  //================================================
  //  M i c r o R O S   E n u m   C o n v e r t e r
  //================================================

  def genMicroRosEnumConverterHeaderFile(microrosPkgName: String, cppPkgName: String,
                                         enumTypes: ISZ[(String, AadlType)]): (ISZ[String], ST, B, ISZ[Marker]) = {
    var includes: ISZ[ST] = IS()
    var converterHeaders: ISZ[ST] = IS()

    for (enum <- enumTypes) {
      val enumName: String = ops.StringOps(enum._2.classifier.apply(enum._2.classifier.size - 1)).replaceAllLiterally("_", "")
      val msgTypeCpp: String = s"${cppPkgName}_interfaces::msg::${enumName}"
      val headerPath: String = cppTypeToCHeaderPath(msgTypeCpp)

      includes = includes :+ st"""#include "${headerPath}""""
      converterHeaders = converterHeaders :+
        st"const char* enumToString_${enumName}(uint8_t value);"
    }

    val fileBody =
      st"""#ifndef ENUM_CONVERTER_H
          |#define ENUM_CONVERTER_H
          |
          |${CommentTemplate.doNotEditComment_slash}
          |
          |#include <stdint.h>
          |${(includes, "\n")}
          |
          |// C does not support function overloading; enum types are encoded in the name
          |${(converterHeaders, "\n")}
          |
          |#endif  // ENUM_CONVERTER_H
        """

    val filePath: ISZ[String] = IS("microros_apps", microrosPkgName, "include", microrosPkgName, "base_headers", "enum_converter.h")
    return (filePath, fileBody, T, IS())
  }

  def genMicroRosEnumConverterCFile(microrosPkgName: String, cppPkgName: String,
                                    enumTypes: ISZ[(String, AadlType)]): (ISZ[String], ST, B, ISZ[Marker]) = {
    var converters: ISZ[ST] = IS()

    for (enum <- enumTypes) {
      val enumName: String = ops.StringOps(enum._2.classifier.apply(enum._2.classifier.size - 1)).replaceAllLiterally("_", "")
      val cPkgPrefix: String = ops.StringOps(s"${cppPkgName}_interfaces").replaceAllLiterally("::", "__")
      val enumValues: ISZ[String] = enum._2.asInstanceOf[EnumType].values
      val fieldUpper: String = ops.StringOps(enum._1).toUpper

      var cases: ISZ[ST] = IS()
      for (value <- enumValues) {
        val cConst = s"${cPkgPrefix}__msg__${enumName}__${fieldUpper}_${ops.StringOps(value).toUpper}"
        cases = cases :+ st"""case ${cConst}: return "${value}";"""
      }

      converters = converters :+
        st"""const char* enumToString_${enumName}(uint8_t value)
            |{
            |    switch (value) {
            |        ${(cases, "\n")}
            |        default: return "Unknown";
            |    }
            |}
          """
    }

    val fileBody =
      st"""#include "${microrosPkgName}/base_headers/enum_converter.h"
          |
          |${CommentTemplate.doNotEditComment_slash}
          |
          |${(converters, "\n")}
        """

    val filePath: ISZ[String] = IS("microros_apps", microrosPkgName, "src", "base_code", "enum_converter.c")
    return (filePath, fileBody, T, IS())
  }

  def genMicroRosEnumConverterFiles(modelName: String, cppPkgName: String,
                                    datatypeMap: Map[AadlType, Ros2Datatype]): ISZ[(ISZ[String], ST, B, ISZ[Marker])] = {
    var enumTypes: ISZ[(String, AadlType)] = IS()

    for (key <- datatypeMap.keys if !datatypeMap.get(key).get.isPlatformProvided) {
      key match {
        case _: EnumType =>
          val datatype: String = datatypeMap.get(key).get.content.apply(0)
          val datatypeName: String = StringOps(datatype).substring(StringOps(datatype).indexOf(' ') + 1, datatype.size)
          enumTypes = enumTypes :+ (datatypeName, key)
        case _ =>
      }
    }

    if (enumTypes.size == 0) {
      return IS()
    }

    val microrosPkgName: String = genMicroRosPackageName(modelName)

    var files: ISZ[(ISZ[String], ST, B, ISZ[Marker])] = IS()
    files = files :+ genMicroRosEnumConverterHeaderFile(microrosPkgName, cppPkgName, enumTypes)
    files = files :+ genMicroRosEnumConverterCFile(microrosPkgName, cppPkgName, enumTypes)
    return files
  }

  //================================================
  //  M i c r o R O S   B u i l d   F i l e s
  //================================================

  def genMicroRosCMakeListsFile(modelName: String, cppPkgName: String, microRosThreads: ISZ[AadlThread],
                                hasEnumConverter: B, nativePackages: ISZ[String]): (ISZ[String], ST, B, ISZ[Marker]) = {
    val microrosPkgName: String = genMicroRosPackageName(modelName)
    val interfacesPkg: String = s"${cppPkgName}_interfaces"
    val fileName: String = "CMakeLists.txt"

    var entryPointDecls: ISZ[ST] = IS()
    var entryPointExecutables: ISZ[String] = IS()

    val packages: ISZ[String] = ISZ[String]("rclc", "rcutils", interfacesPkg) ++ nativePackages
    val pkgRequirements: ISZ[ST] = genCMakeListsPkgRequirements(packages)
    // note: the sequence-with-separator form is an ST feature, so this must be st"..." rather
    // than s"..." -- the latter would render the tuple's string representation
    val nativePackagesSuffix: String = if (nativePackages.isEmpty) "" else st" ${(nativePackages, " ")}".render

    for (comp <- microRosThreads) {
      val nodeName = genNodeName(comp)
      var srcFiles: ISZ[String] = IS(
        s"src/base_code/${nodeName}${c_node_runner_name_suffix}",
        s"src/user_code/${nodeName}${c_src_node_name_suffix}",
        s"src/base_code/${nodeName}_base${c_src_node_name_suffix}"
      )
      if (hasEnumConverter) {
        srcFiles = srcFiles :+ s"src/base_code/enum_converter.c"
      }
      val execName = genExecutableFileName(nodeName)
      entryPointDecls = entryPointDecls :+
        st"""add_executable(${execName} ${(srcFiles, " ")})
            |ament_target_dependencies(${execName} rclc rcutils ${interfacesPkg}${nativePackagesSuffix})"""
      entryPointExecutables = entryPointExecutables :+ execName
    }

    val marker = BlockMarker(
      id = "Additions within these tags will be preserved when re-running Codegen",
      beginPrefix = "#",
      optBeginSuffix = None(),
      endPrefix = "#",
      optEndSuffix = None())

    val fileBody =
      st"""cmake_minimum_required(VERSION 3.8)
          |project(${microrosPkgName})
          |
          |${CommentTemplate.invertedMarkerComment_hash}
          |
          |if(CMAKE_COMPILER_IS_GNUCXX OR CMAKE_CXX_COMPILER_ID MATCHES "Clang")
          |    add_compile_options(-Wall -Wextra -Wpedantic)
          |endif()
          |
          |find_package(ament_cmake REQUIRED)
          |${(pkgRequirements, "\n")}
          |
          |${marker.beginMarker}
          |
          |${marker.endMarker}
          |
          |include_directories(include)
          |
          |${(entryPointDecls, "\n\n")}
          |
          |install(TARGETS
          |    ${(entryPointExecutables, "\n")}
          |    DESTINATION lib/$${PROJECT_NAME}
          |)
          |
          |ament_package()
        """

    val filePath: ISZ[String] = IS("microros_apps", microrosPkgName, fileName)
    return (filePath, fileBody, T, IS(marker))
  }

  // The per-process entity counts the micro-ROS rmw layer's static pools must be sized for.
  //
  // Each generated node is its own executable, so the pools compiled into rmw_microxrcedds
  // must hold the LARGEST node's entities rather than the sum over nodes.  The counts mirror
  // what genMicroRosPublisherInits and genMicroRosSubscriptionInits actually emit: one
  // publisher per topic of an out port (microRosPublisherTopicNames), and one subscription
  // per in port -- but only for sporadic nodes, since periodic nodes generate none.
  def getMicroRosEntityCounts(microRosThreads: ISZ[AadlThread],
                              connectionMap: Map[ISZ[String], ISZ[ISZ[String]]],
                              invertTopicBinding: B): (Z, Z) = {
    var maxPublishers: Z = 0
    var maxSubscriptions: Z = 0

    for (comp <- microRosThreads) {
      var publishers: Z = 0
      for (outPort <- ISZOps(generatedPorts(comp)).filter(port => port.direction == Direction.Out)) {
        publishers = publishers + microRosPublisherTopicNames(outPort, connectionMap, invertTopicBinding).size
      }

      // A periodic node subscribes too -- to its data ports for latching and its event ports for
      // queueing -- so every in port costs a subscription regardless of dispatch protocol.
      val subscriptions: Z = ISZOps(generatedPorts(comp)).filter(port => port.direction == Direction.In).size

      if (publishers > maxPublishers) {
        maxPublishers = publishers
      }
      if (subscriptions > maxSubscriptions) {
        maxSubscriptions = subscriptions
      }
    }

    return (maxPublishers, maxSubscriptions)
  }

  // The micro-ROS firmware build's configuration.
  //
  // Entries outside the marked blocks are derived from the model and are regenerated on every
  // run; the marked blocks hold deployment configuration and are preserved.  A derived value
  // can be overridden by restating its -D flag inside a marked block: colcon passes cmake-args
  // through in order and CMake takes the last occurrence of a flag.
  def genMicroRosColconMetaFile(maxPublishers: Z, maxSubscriptions: Z, hasRosoutProducer: B): (ISZ[String], ST, B, ISZ[Marker]) = {
    // The knobs are emitted either way so they stay discoverable; a rosout out port is what
    // decides whether rcl logging is built in, and rcl_logging_spdlog is the host-side backend
    // (embedded targets generally want rcl_logging_noop).
    val loggingEnabled: String = if (hasRosoutProducer) "ON" else "OFF"
    val loggingImpl: String = if (hasRosoutProducer) "rcl_logging_spdlog" else "rcl_logging_noop"

    // rcl_node_init creates a /rosout publisher of its own for every node when rcl is built
    // with RCL_LOGGING_ENABLED=ON, so with logging on a node draws one more publisher from the
    // pool than the model accounts for.  That publisher is taken during rclc_node_init_default,
    // which leaves the first model publisher to be the one that fails -- reported as
    // "Error in rcl_publisher_init: error not set", since the rmw returns NULL without
    // setting an error.
    val rosoutPublishers: Z = if (hasRosoutProducer) 1 else 0
    val publisherPool: Z = maxPublishers + rosoutPublishers
    val buildProfileMarker = BlockMarker(
      id = "BUILD PROFILE - additions within these tags will be preserved when re-running Codegen",
      beginPrefix = "#",
      optBeginSuffix = None(),
      endPrefix = "#",
      optEndSuffix = None())

    val transportMarker = BlockMarker(
      id = "TRANSPORT AND TUNING - additions within these tags will be preserved when re-running Codegen",
      beginPrefix = "#",
      optBeginSuffix = None(),
      endPrefix = "#",
      optEndSuffix = None())

    // colcon.meta is YAML (the JSON-looking content is YAML flow style), so it can carry comments
    val fileBody =
      st"""${CommentTemplate.invertedMarkerComment_hash}
          |#
          |# Firmware configuration for the micro-ROS packages in this directory.
          |{
          |    "names": {
          |        ${buildProfileMarker.beginMarker}
          |        # Build profile -- seeded for a host-Linux micro-ROS build.  Embedded
          |        # targets generally want -DBUILD_SHARED_LIBS=OFF throughout.
          |        #
          |        # The UCLIENT_PROFILE_* transport enabled here must agree with
          |        # RMW_UXRCE_TRANSPORT below.
          |        #
          |        # MULTITHREAD adds internal locking to the XRCE session so that several
          |        # threads may drive it concurrently.  Generated micro-ROS nodes never do:
          |        # every node runs one rclc executor on one thread, and all port traffic is
          |        # released through sendOutputs at dispatch completion.  micro_ros_setup's
          |        # stock host profile turns this ON; it is off here because nothing in a
          |        # generated node needs it and it is not free.
          |        "microxrcedds_client": {
          |            "cmake-args": [
          |                "-DBUILD_SHARED_LIBS=ON",
          |                "-DUCLIENT_PROFILE_UDP=ON",
          |                "-DUCLIENT_PROFILE_MULTITHREAD=OFF"
          |            ]
          |        },
          |        "microcdr": {
          |            "cmake-args": [
          |                "-DBUILD_SHARED_LIBS=ON"
          |            ]
          |        },
          |        "rosidl_typesupport_microxrcedds_c": {
          |            "cmake-args": [
          |                "-DBUILD_SHARED_LIBS=ON"
          |            ]
          |        },
          |        "rosidl_typesupport_microxrcedds_cpp": {
          |            "cmake-args": [
          |                "-DBUILD_SHARED_LIBS=ON"
          |            ]
          |        },
          |        ${buildProfileMarker.endMarker}
          |        "rcl": {
          |            "cmake-args": [
          |                "-DBUILD_TESTING=OFF",
          |                # NOTE: this rcl block is only ever load-bearing on cross-compiled
          |                # embedded targets, where micro_ros_setup overrides these defaults.  Its
          |                # host config does not, so on host these restate values already in
          |                # effect -- and if rcl is not rebuilt in the firmware workspace at all,
          |                # the nodes just link the ROS distribution's librcl.
          |                #
          |                # Required for the rcl arguments in each node's node_options block
          |                # (topic remap rules in particular) to be parsed.  rcl defaults this
          |                # ON; micro_ros_setup turns it OFF in its embedded configs to save
          |                # footprint, and this puts it back.
          |                "-DRCL_COMMAND_LINE_ENABLED=ON",
          |                # Generated nodes log through rcutils, which reaches stderr without
          |                # rcl logging.  Routing a node's own records to /rosout additionally
          |                # needs RCL_LOGGING_ENABLED=ON plus a backend -- rcl_logging_spdlog
          |                # on host, rcl_logging_noop on embedded.  These follow the model:
          |                # they are ON when some node declares a rosout out port.
          |                "-DRCL_LOGGING_ENABLED=${loggingEnabled}",
          |                "-DRCL_LOGGING_IMPLEMENTATION=${loggingImpl}"
          |            ]
          |        },
          |        "rcutils": {
          |            "cmake-args": [
          |                "-DENABLE_TESTING=OFF"
          |            ]
          |        },
          |        "rmw_microxrcedds": {
          |            "cmake-args": [
          |                # Static entity pools, sized from the model.  Each generated node is
          |                # its own executable, so these hold the largest node's entities
          |                # rather than the sum over nodes.  Generated nodes create no services
          |                # or clients.  Undersizing them makes entity creation fail silently.
          |                #
          |                # The publisher count is the model's ${maxPublishers} plus ${rosoutPublishers} for the /rosout
          |                # publisher rcl_node_init creates per node when RCL_LOGGING_ENABLED is ON.
          |                "-DRMW_UXRCE_MAX_NODES=1",
          |                "-DRMW_UXRCE_MAX_PUBLISHERS=${publisherPool}",
          |                "-DRMW_UXRCE_MAX_SUBSCRIPTIONS=${maxSubscriptions}",
          |                "-DRMW_UXRCE_MAX_SERVICES=0",
          |                "-DRMW_UXRCE_MAX_CLIENTS=0",
          |                ${transportMarker.beginMarker}
          |                # Transport -- deployment configuration, seeded for a micro-ROS agent
          |                # reachable over udp4 at 127.0.0.1:8888.
          |                "-DRMW_UXRCE_TRANSPORT=udp",
          |                "-DRMW_UXRCE_DEFAULT_UDP_IP=127.0.0.1",
          |                "-DRMW_UXRCE_DEFAULT_UDP_PORT=8888",
          |                # Stream and history depth bound how large a serialized message may be
          |                # and how many may be in flight.  A message that does not fit is
          |                # dropped without a diagnostic, so raise these if messages go missing.
          |                "-DRMW_UXRCE_STREAM_HISTORY=32",
          |                "-DRMW_UXRCE_MAX_HISTORY=10"
          |                ${transportMarker.endMarker}
          |            ]
          |        }
          |    }
          |}"""

    val filePath: ISZ[String] = IS("microros_apps", "colcon.meta")
    return (filePath, fileBody, T, IS(buildProfileMarker, transportMarker))
  }

  def genMicroRosPackageFile(modelName: String, cppPkgName: String, nativePackages: ISZ[String]): (ISZ[String], ST, B, ISZ[Marker]) = {
    val microrosPkgName: String = genMicroRosPackageName(modelName)
    val interfacesPkg: String = s"${cppPkgName}_interfaces"
    val fileName: String = "package.xml"

    val packages: ISZ[String] = ISZ[String]("rclc", "rcutils", interfacesPkg) ++ nativePackages
    val pkgDependencies: ISZ[ST] = genPackageFilePkgDependencies(packages)

    val marker = BlockMarker(
      id = "Additions within these tags will be preserved when re-running Codegen",
      beginPrefix = "<!--",
      optBeginSuffix = Some("-->"),
      endPrefix = "<!--",
      optEndSuffix = Some("-->"))

    val fileBody =
      st"""<?xml version="1.0"?>
          |<?xml-model href="http://download.ros.org/schema/package_format3.xsd" schematypens="http://www.w3.org/2001/XMLSchema"?>
          |
          |${CommentTemplate.invertedMarkerComment_xml}
          |
          |<package format="3">
          |    <name>${microrosPkgName}</name>
          |    <version>0.0.0</version>
          |    <description>TODO: Package description</description>
          |    <maintainer email="sireum@todo.todo">sireum</maintainer>
          |    <license>TODO: License declaration</license>
          |
          |    <buildtool_depend>ament_cmake</buildtool_depend>
          |
          |    ${(pkgDependencies, "\n")}
          |
          |    ${marker.beginMarker}
          |
          |    ${marker.endMarker}
          |
          |    <test_depend>ament_lint_auto</test_depend>
          |    <test_depend>ament_lint_common</test_depend>
          |
          |    <export>
          |        <build_type>ament_cmake</build_type>
          |    </export>
          |</package>
        """

    val filePath: ISZ[String] = IS("microros_apps", microrosPkgName, fileName)
    return (filePath, fileBody, T, IS(marker))
  }

  //================================================
  //  M i c r o R O S   N o d e   F i l e s
  //================================================

  def genMicroRosNodeFiles(modelName: String, microRosThreads: ISZ[AadlThread],
                           connectionMap: Map[ISZ[String], ISZ[ISZ[String]]],
                           datatypeMap: Map[AadlType, Ros2Datatype],
                           hasEnumConverter: B, invertTopicBinding: B,
                           reporter: Reporter): ISZ[(ISZ[String], ST, B, ISZ[Marker])] = {
    val microrosPkgName: String = genMicroRosPackageName(modelName)
    val cppPkgName: String = genCppPackageName(modelName)

    var files: ISZ[(ISZ[String], ST, B, ISZ[Marker])] = IS()

    for (comp <- microRosThreads) {
      files = files :+ genMicroRosBaseNodeHeaderFile(microrosPkgName, cppPkgName, comp, connectionMap, datatypeMap, hasEnumConverter, invertTopicBinding, reporter)
      files = files :+ genMicroRosBaseNodeCFile(microrosPkgName, cppPkgName, comp, connectionMap, datatypeMap, invertTopicBinding, reporter)
      files = files :+ genMicroRosRunnerFile(microrosPkgName, comp)
      files = files :+ genMicroRosUserNodeHeaderFile(microrosPkgName, cppPkgName, comp, datatypeMap, reporter)
      files = files :+ genMicroRosUserNodeCFile(microrosPkgName, cppPkgName, comp, datatypeMap, hasEnumConverter, reporter)
    }

    return files
  }

  def genMicroRosNodePkg(modelName: String, microRosThreads: ISZ[AadlThread],
                         connectionMap: Map[ISZ[String], ISZ[ISZ[String]]],
                         datatypeMap: Map[AadlType, Ros2Datatype],
                         invertTopicBinding: B, reporter: Reporter): ISZ[(ISZ[String], ST, B, ISZ[Marker])] = {
    val cppPkgName: String = genCppPackageName(modelName)

    val converterFiles = genMicroRosEnumConverterFiles(modelName, cppPkgName, datatypeMap)
    val hasEnumConverter: B = converterFiles.size > 0

    var files: ISZ[(ISZ[String], ST, B, ISZ[Marker])] = IS()
    files = files ++ genMicroRosNodeFiles(modelName, microRosThreads, connectionMap, datatypeMap, hasEnumConverter, invertTopicBinding, reporter)
    files = files ++ converterFiles
    files = files :+ genMicroRosExampleTypesFile(modelName, cppPkgName, datatypeMap)

    // the packages supplying the platform-provided payload types the nodes use
    val nativePackages: ISZ[String] = getNativePackages(microRosThreads, datatypeMap)
    files = files :+ genMicroRosCMakeListsFile(modelName, cppPkgName, microRosThreads, hasEnumConverter, nativePackages)
    files = files :+ genMicroRosPackageFile(modelName, cppPkgName, nativePackages)
    val (maxPublishers, maxSubscriptions) = getMicroRosEntityCounts(microRosThreads, connectionMap, invertTopicBinding)
    // rcl logging is needed only if some node routes its own records to /rosout
    val anyRosoutProducer: B = ISZOps(microRosThreads).exists(t => RosUtil.producesRosout(t))
    files = files :+ genMicroRosColconMetaFile(maxPublishers, maxSubscriptions, anyRosoutProducer)
    return files
  }

  // The same datatype package will work regardless of other packages' types
  // ROS2 data/message types are defined in a "{package_name}_interfaces" package according to convention
  def genInterfacesPkg(modelName: String, datatypeMap: Map[AadlType, Ros2Datatype]): ISZ[(ISZ[String], ST, B, ISZ[Marker])] = {
    var files: ISZ[(ISZ[String], ST, B, ISZ[Marker])] = IS()

    files = files ++ genMsgFiles(modelName, datatypeMap)
    files = files :+ genInterfacesCMakeListsFile(modelName, datatypeMap)
    files = files :+ genInterfacesPackageFile(modelName)

    return files
  }

  //================================================
  //  R E A D M E
  //================================================

  // The middleware lax Python nodes run on.  On Jazzy's default Fast DDS (rmw_fastrtps 8.4.5) the
  // multi-threaded executor of a lax rclpy node busy-loops while a sample is untaken
  // (ros2/rmw_fastrtps#929; the Jazzy backport, #972, is pending) and the node drops most of its
  // inputs, so the generated Makefile runs such workspaces on Cyclone DDS and the readme says why.
  val laxPythonRmw: String = "rmw_cyclonedds_cpp"

  @strictpure def isLaxPython(nodesLanguage: CodegenNodesCodeLanguage.Type, strictMode: B, ros2Threads: ISZ[AadlThread]): B =
    nodesLanguage == CodegenNodesCodeLanguage.Python && !strictMode && ros2Threads.nonEmpty

  // The readme's Application Code section: where each node's user code goes, what regeneration
  // keeps, and for Python the package's linters and (lax) the middleware note.
  def genReadmeApplicationCode(modelName: String, nodesLanguage: CodegenNodesCodeLanguage.Type, strictMode: B,
                               ros2Threads: ISZ[AadlThread], microRosThreads: ISZ[AadlThread]): ST = {
    val ros2PkgName: String = genNodePackageName(modelName, nodesLanguage)
    val microrosPkgName: String = genMicroRosPackageName(modelName)
    val isPython: B = nodesLanguage == CodegenNodesCodeLanguage.Python
    val userDir: String = if (isPython) s"src/${ros2PkgName}/${ros2PkgName}/user_code" else s"src/${ros2PkgName}/src/user_code"
    val userExt: String = if (isPython) "py" else "cpp"
    val rows: ISZ[ST] =
      (for (t <- ros2Threads) yield st"| `${genNodeName(t)}` | `${userDir}/${genNodeName(t)}_src.${userExt}` |") ++
      (for (t <- microRosThreads) yield
        st"| `${genNodeName(t)}` | `microros_apps/${microrosPkgName}/src/user_code/${genNodeName(t)}_src.c` |")
    // which packages the workspace has: the generated ROS 2 node package (C++ or Python) only when
    // there are ROS 2 threads, the micro-ROS package only when there are micro-ROS threads
    val hasPyPkg: B = isPython && ros2Threads.nonEmpty
    val hasCppPkg: B = !isPython && ros2Threads.nonEmpty
    val hasMicroRos: B = microRosThreads.nonEmpty
    val hybridNodes: ISZ[ST] = for (t <- ros2Threads if t.isHybrid()) yield st"`${genNodeName(t)}`"
    var notes = ISZ[ST]()
    if (hasCppPkg) {
      notes = notes :+
        st"""- Each rclcpp node's class is declared in
            |  `src/${ros2PkgName}/include/${ros2PkgName}/user_headers/<node>_src.hpp`.  Regenerating
            |  rewrites that header except the block between its markers, where your own declarations
            |  (fields, helper methods) go."""
      notes = notes :+
        st"""- Editors find the include paths, including those of the generated message headers under
            |  `install/`, in the compile commands that the package exports by default and colcon
            |  collects in `build/compile_commands.json` (with colcon's default build folder; build
            |  once before opening the code).  clangd finds that file by itself.  For the VS Code
            |  C/C++ extension, with this folder open, set
            |  `"C_Cpp.default.compileCommands": "$${workspaceFolder}/build/compile_commands.json"`
            |  in `.vscode/settings.json` (a folder above it opened instead: adjust the path).  To turn
            |  the export off, build with `--cmake-args -DCMAKE_EXPORT_COMPILE_COMMANDS=OFF`."""
    }
    if (hybridNodes.nonEmpty) {
      notes = notes :+
        st"""- Hybrid nodes (${(hybridNodes, ", ")}) run `handle_<port>` for each message on an event
            |  or event data port and `timeTriggered` every period, one at a time and in no promised order.
            |  `timeTriggered` cannot read events; let the handler save what it needs in a member variable.
            |  A message that arrives while one is already waiting on the same topic replaces it.  After a
            |  method that runs past one or more periods, `timeTriggered` runs once, not once per missed
            |  period.  Keep the methods short: if together they need more time than there is, messages
            |  are lost, one port may be served far less often than another, and if `timeTriggered`
            |  alone takes a whole period, messages may never be handled."""
      notes = notes :+
        st"""- When a thread of an existing workspace becomes Hybrid, or gains an event port, regenerating
            |  declares the new methods in the node's header but does not add them to your user file: the
            |  build fails until you define them there.  A periodic thread that becomes Hybrid also loses
            |  `get_<port>` for its event and event data ports: move the code that used it to
            |  `handle_<port>`."""
    }
    if (hasMicroRos) {
      notes = notes :+
        st"""- A micro-ROS node's header, `microros_apps/${microrosPkgName}/include/${microrosPkgName}/user_headers/<node>_src.h`,
            |  is regenerated whole: keep your own declarations in the `.c` file."""
    }
    val baseDirs: String = if (hasCppPkg || hasMicroRos) "`base_code/` and `base_headers/`" else "`base_code/`"
    notes = notes :+ (
      if (hasCppPkg)
        st"""- Everything under $baseDirs -- the base classes, which hold the ports and
            |  the dispatch, the C++ nodes' constructors (`<node>_ctor.cpp`), the shared support and
            |  message-printing headers, and the runners -- is regenerated on every run, and so are the
            |  test APIs under `include/${ros2PkgName}/test/`: do not edit them."""
      else
        st"""- Everything under $baseDirs -- the base classes, which hold the ports and
            |  the dispatch, and the runners -- is regenerated on every run: do not edit it.""")
    if (hasCppPkg) {
      notes = notes :+
        st"""- Each C++ node is built as a library, `<node>_lib` (the base class, the constructor and your
            |  code), and an executable, `<node>_exe`, with only the runner's `main`.
            |- A node's unit test is a GoogleTest file you write,
            |  `src/${ros2PkgName}/test/<node>_test.cpp`.  When the file exists, the generated
            |  `CMakeLists.txt` builds it as the target `<node>_test` (do not define that target
            |  yourself), linking the node's library, and runs it in an isolated ROS domain.  It
            |  includes the node's test API, `${ros2PkgName}/test/<node>_test_api.hpp`, whose class
            |  `<node>_test_access` constructs the node in test mode under the test's own context
            |  (`hamr::TestContext`): outputs are captured instead of published, and no executor, timer or
            |  dispatch thread runs the node.  The test puts inputs as arrivals (`put_<port>`,
            |  `put_concrete_inputs`), calls entry points, which run the production dispatch (`call_<port>`,
            |  `dispatch_<port>`, `call_timeTriggered`), and reads the outputs (`get_<port>`, `captured_<port>`)
            |  and each call's `hamr::TestResult`.  `set(<node>_TEST_LIBRARIES ...)` in the `CMakeLists.txt`
            |  block links more, such as another node's library for a test of two node types.  `make test`
            |  builds and runs the tests."""
    }
    if (hasMicroRos) {
      notes = notes :+
        st"""- The exceptions are the marked blocks in a micro-ROS node's `base_code/<node>_base_src.c`,
            |  which codegen preserves: NODE OPTIONS (rcl arguments, such as remap rules), and USER
            |  DECLARATIONS and USER INIT (storage for message fields codegen cannot size from the
            |  model, and attaching it)."""
    }
    if (hasPyPkg) {
      notes = notes :+ (
        if (hasMicroRos)
          st"""- What the Python package needs beyond the generated code goes between the markers of
              |  its `package.xml` (`<depend>`, `<exec_depend>`) and `setup.py` (`extra_data_files`,
              |  `extra_install_requires`, `extra_console_scripts`, which the generated `setup()` call
              |  appends to its own), and what the micro-ROS package needs between those of its
              |  `package.xml` and `CMakeLists.txt`; codegen preserves those blocks."""
        else
          st"""- What the package needs beyond the generated code goes between the markers of its
              |  `package.xml` (`<depend>`, `<exec_depend>`) and `setup.py` (`extra_data_files`,
              |  `extra_install_requires`, `extra_console_scripts`, which the generated `setup()` call
              |  appends to its own); codegen preserves those blocks.""")
    } else {
      notes = notes :+
        st"""- What a node package needs beyond the generated code goes between the markers of its
            |  `package.xml` (`<depend>`) and `CMakeLists.txt`; codegen preserves those blocks.  The
            |  `CMakeLists.txt` block comes before the node targets: there go `find_package` calls, a
            |  node's extra sources and libraries as `set(<node>_EXTRA_SOURCES src/user_code/helper.cpp)`
            |  and `set(<node>_EXTRA_LIBRARIES ...)` (the generated targets add them to the node's
            |  library), and a node test's `set(<node>_TEST_LIBRARIES ...)`."""
    }
    if (hasPyPkg) {
      notes = notes :+
        st"""- `colcon test --packages-select ${ros2PkgName}` runs the package's flake8 and pep257
            |  tests, and `colcon test-result --verbose` lists what failed.  The generated code passes
            |  them; keep your code passing them too."""
    }
    val middleware: ST =
      if (isLaxPython(nodesLanguage, strictMode, ros2Threads))
        st"""
            |
            |## Middleware
            |
            |The nodes are lax Python nodes, which run on rclpy's multi-threaded executor.  On Jazzy's
            |default middleware, Fast DDS, that executor busy-loops while a message waits to be taken
            |([ros2/rmw_fastrtps#929](https://github.com/ros2/rmw_fastrtps/issues/929); the fix's Jazzy
            |backport is pending), and a busy node drops most of its inputs.  The Makefile therefore runs
            |the ROS 2 nodes on Cyclone DDS (`RMW_IMPLEMENTATION ?= ${laxPythonRmw}`), which needs
            |`ros-jazzy-rmw-cyclonedds-cpp`.  When starting them by hand, export it in each terminal:
            |
            |```bash
            |export RMW_IMPLEMENTATION=${laxPythonRmw}
            |```
            |
            |Strict Python nodes, whose subscriptions only hand an arrival to the node's dispatch
            |thread, do not show the problem, and their workspaces keep the default.  Once the backport
            |is released, `make launch RMW_IMPLEMENTATION=rmw_fastrtps_cpp` (or deleting the line from
            |the Makefile) returns to the default here too."""
      else st""
    return (
      st"""## Application Code
          |
          |Each node's behavior goes in its user file, which codegen creates once and never
          |overwrites:
          |
          || Node | User code |
          ||---|---|
          |${(rows, "\n")}
          |
          |${(notes, "\n")}$middleware""")
  }

  // The readme's Property Tests section (milestone 3 of doc/CppPythonTestingAndMonitoring-design.md): the
  // C GUMBOX property tests of `propertyNodes` (the strict C++ nodes Ros2GumboxC gave a C GUMBOX), their
  // files, configurations, profiles, reports, replay tests, the crash supervisor and the build options.
  def genReadmePropertyTests(ros2PkgName: String, propertyNodes: ISZ[String]): ST = {
    val nodes: ISZ[ST] = for (n <- propertyNodes) yield st"`$n`"
    val test: String = s"src/${ros2PkgName}/test"
    return (
      st"""## Property Tests
          |
          |Property tests check the GUMBO contracts of these nodes:
          |${(nodes, ", ")}.
          |`make test` builds and runs them with the other tests.  For each entry point (`initialize`, each
          |`compute_<port>` of a sporadic node, `compute_timeTriggered` of a periodic one), a node's property
          |test generates input vectors with RapidCheck, runs the entry point on a fresh node in test mode,
          |and checks the node's contracts with the C GUMBOX, a translation of them into C with Slang's
          |semantics.  A failing vector is shrunk to a minimal one and reported with a replay test.
          |
          || File | Regenerated | What it holds |
          ||---|---|---|
          || `src/${ros2PkgName}/include/${ros2PkgName}/gumbox/`, `src/${ros2PkgName}/src/gumbox/` | yes | the C GUMBOX and its runtime, built as the library `${ros2PkgName}_gumbox` |
          || `src/${ros2PkgName}/include/${ros2PkgName}/test/<node>_gumbox_harness.hpp` | yes | the harness: one entry point on a fresh node, its pre-state and post-state checked |
          || `src/${ros2PkgName}/include/${ros2PkgName}/test/<node>_gumbox_properties.hpp`, `hamr_gumbox_generators.hpp` | yes | the generators, `DefaultProfile`, the properties and their reports |
          || `${test}/<node>_gumbox_test.cpp` | yes | the property test, built as `<node>_gumbox_test`: one GoogleTest per entry point |
          || `${test}/<node>_gumbox_configs.hpp` | no: yours | the configurations each property runs, and `test_reset()` |
          || `${test}/<node>_gumbox_profiles.hpp` | no: yours | your profiles, the generators the configurations use |
          || `${test}/<node>_test.cpp` | no: yours | the node's unit test; codegen writes an example once when there is none |
          |
          |- **Configurations.**  Every configuration that `configurations()` returns runs every
          |  property.  `numTests` is the number of passing trials wanted.  A vector that does not meet
          |  the entry point's assumptions (assume clauses, integration constraints, invariants) is
          |  discarded, within a budget of `numTestVectorGenRetries` discards per wanted trial; when
          |  RapidCheck gives up, `failOnUnsatPreconditions` says whether that fails the test or only
          |  warns (giving up without any passing trial always fails).  The `seed` is fixed, so a run is
          |  reproducible: change it to search elsewhere.  `form` `"PS"` (the default) generates the
          |  GUMBO state variables with the inputs and installs them before the call; `"P"` keeps the
          |  state the node's `initialize()` left.  An invalid configuration fails the test with its
          |  message.
          |- **Profiles.**  The default generators cover each value's type, narrowed where an integration
          |  constraint or an assume bounds a port or state variable.  A profile derives from
          |  `<node>_gumbox::DefaultProfile` and replaces the generators it narrows (`api_<port>` for an
          |  input, `In_<state variable>` for a state variable's pre-state) with RapidCheck generators;
          |  `hamr::gumbox::gen::inclusive(lo, hi)` includes both ends.  A property that reaches no vector
          |  of a compute case passes with a warning: a profile that reaches the case tests its
          |  guarantees.
          |- **Isolation.**  Every trial constructs a fresh node.  What your code keeps outside the node
          |  (globals, files, threads) is yours to reset, in `test_reset()`, which runs before each
          |  construction.  Every call starts from the outputs `initialize()` left: a data output the
          |  entry point does not write keeps that value (the vector holds no output state).  A contract
          |  over it can then fail spuriously, and a fault that only a sequence of calls shows (a call
          |  that should write the output and does not) can go unnoticed; system tests cover sequences.
          |- **Failures and replay.**  A property prints its report when it fails, gives up or misses a
          |  compute case, and always when the configuration sets `verbose`: trials, discards, case
          |  coverage, and for a failure the clause, the minimal pre-state, the seed and a replay test,
          |  `TEST(Replay, ...)`.  Paste the replay test at the end of `<node>_test.cpp` to keep the case:
          |  it runs the recorded vector through the same harness, after the configuration's
          |  `test_reset()`, and asserts the same failure, so it passes while the failure reproduces;
          |  once the bug is fixed, change its expectation (to `EXPECT_TRUE(t.outcome.passed())`) to keep
          |  the case as a regression test.  A failing initialization prints one too.
          |  The record names the model, the contracts (with the library functions and invariants they
          |  use), the codec and the configuration, and a replay against changed contracts is refused.
          |  A changed implementation only warns, and it is detected only in the node's user source and
          |  header, not in `<node>_EXTRA_SOURCES` or libraries.
          |- **Crashes.**  A property test runs its tests in a child process of itself.  When the child
          |  dies by a signal, exits during an entry point or stops before its tests finish, the parent
          |  reports the test, the property, the trial (or the shrink candidate), the phase
          |  (construction, call, post-check, teardown) and the vector, unminimized, prints a replay test
          |  of the crash, which (unlike a failure's) fails while the crash reproduces and passes once
          |  the vector runs and meets its contract, writes the JUnit result CTest reads, and fails.  Set `HAMR_GUMBOX_NO_SUPERVISOR` (to anything) to run the tests in one process,
          |  under a debugger for instance.
          |- **Building.**  The property tests fetch RapidCheck (a pinned commit, hash-checked) when CMake
          |  configures the package with tests.  To build them offline, pass
          |  `-DFETCHCONTENT_SOURCE_DIR_RAPIDCHECK=<an unpacked copy of that commit>`; to leave them out,
          |  `-DHAMR_PROPERTY_TESTS=OFF`.  `make build` builds without tests and fetches nothing.
          |- **Which nodes.**  Only strict C++ nodes get property tests for now, and not one with a
          |  contract the C GUMBOX cannot translate yet (codegen warns about it).""")
  }

  // The readme's prerequisites for the generated ROS 2 nodes: Python nodes target Jazzy (and lax
  // ones Cyclone DDS, see laxPythonRmw); the C++ nodes' readme, and one with no ROS 2 nodes to
  // generate, keeps naming Humble.
  def genReadmeRos2Prerequisites(nodesLanguage: CodegenNodesCodeLanguage.Type, strictMode: B,
                                 ros2Threads: ISZ[AadlThread]): ST = {
    if (nodesLanguage == CodegenNodesCodeLanguage.Cpp || ros2Threads.isEmpty) {
      return st"- [ROS2 Humble](https://docs.ros.org/en/humble/Installation.html)"
    }
    val jazzy: ST = st"- [ROS2 Jazzy](https://docs.ros.org/en/jazzy/Installation.html) (the Python nodes target its Python 3.12)"
    if (isLaxPython(nodesLanguage, strictMode, ros2Threads)) {
      return (
        st"""$jazzy
            |- Cyclone DDS for the lax Python nodes (`sudo apt install ros-jazzy-rmw-cyclonedds-cpp`; see
            |  [Middleware](#middleware))""")
    }
    return jazzy
  }

  // nodesLanguage is the language of the generated ROS 2 nodes, whose package (genNodePackageName)
  // the run instructions name; strictMode (--strict-aadl-mode) decides, for Python nodes, the
  // middleware the readme and Makefile name (laxPythonRmw).
  def genReadme(modelName: String, nodesLanguage: CodegenNodesCodeLanguage.Type, strictMode: B,
                ros2Threads: ISZ[AadlThread],
                microRosThreads: ISZ[AadlThread],
                systemComponents: ISZ[AadlSystem],
                propertyNodes: ISZ[String]): (ISZ[String], ST, B, ISZ[Marker]) = {
    val ros2PkgName: String = genNodePackageName(modelName, nodesLanguage)
    val interfacesPkgName: String = genInterfacesPackageName(modelName)
    val microrosPkgName: String = genMicroRosPackageName(modelName)
    val launchStem: String = defaultLaunchStem(systemComponents)
    val dollar: String = "$"
    val appCode0: ST = genReadmeApplicationCode(modelName, nodesLanguage, strictMode, ros2Threads, microRosThreads)
    // the Property Tests section follows Application Code (and Middleware, which C++ workspaces never have)
    val appCode: ST =
      if (propertyNodes.isEmpty) appCode0
      else st"""$appCode0
                |
                |${genReadmePropertyTests(ros2PkgName, propertyNodes)}"""
    val laxPython: B = isLaxPython(nodesLanguage, strictMode, ros2Threads)
    // optional lines are joined into whole-line blocks, each placed at the start of a template
    // line: ST indents an argument's later lines to the column the argument starts at
    val appCodeToc: ST =
      if (laxPython) st"""- [Application Code](#application-code)
                         |- [Middleware](#middleware)"""
      else if (propertyNodes.nonEmpty) st"""- [Application Code](#application-code)
                                           |- [Property Tests](#property-tests)"""
      else st"- [Application Code](#application-code)"
    @strictpure def sourceBlock(sourceLine: String): ST =
      if (laxPython) st"""$sourceLine
                         |export RMW_IMPLEMENTATION=${laxPythonRmw}"""
      else st"$sourceLine"

    val nodeTableRows: ISZ[ST] =
      (for (t <- ros2Threads) yield
        st"| `${genExecutableFileName(genNodeName(t))}` | `${ros2PkgName}` | ROS2 (${clientLibraryName(nodesLanguage)}) | ${t.dispatchProtocol.name} |") ++
      (for (t <- microRosThreads) yield
        st"| `${genExecutableFileName(genNodeName(t))}` | `${microrosPkgName}` | microROS (rclc + rmw_microxrcedds) | ${if (isSporadic(t)) "Sporadic" else "Periodic"} |")

    val safeToEdit: String = CommentTemplate.safeToEditComment_xml

    val content: ST =
      if (microRosThreads.nonEmpty) {
        val microRosRunEntries: ISZ[ST] = for (t <- microRosThreads) yield
          st"""# ${genNodeName(t)} — microROS node
              |RMW_IMPLEMENTATION=rmw_microxrcedds ros2 run ${microrosPkgName} ${genExecutableFileName(genNodeName(t))}
              |"""
        val ros2RunEntries: ISZ[ST] = for (t <- ros2Threads) yield
          st"""# ${genNodeName(t)} — ROS2 node
              |ros2 run ${ros2PkgName} ${genExecutableFileName(genNodeName(t))}
              |"""
        st"""${safeToEdit}
            |
            |# ${modelName} — Mixed ROS2 / microROS Workspace
            |
            |- [Prerequisites](#prerequisites)
            |- [Quick Start](#quick-start)
            |$appCodeToc
            |- [Manual Steps](#manual-steps)
            |  - [Build](#build)
            |  - [Run](#run)
            |
            || Node | Package | Type | Dispatch |
            ||---|---|---|---|
            |${(nodeTableRows, "\n")}
            |
            |The microROS node(s) communicate via a micro-XRCE-DDS agent that bridges them to the ROS2 DDS bus.
            |
            |## Prerequisites
            |
            |${genReadmeRos2Prerequisites(nodesLanguage, strictMode, ros2Threads)}
            |- micro-ROS Firmware Workspace (one-time setup)
            |
            |  microROS nodes require a firmware workspace containing the micro-ROS client stack and agent.
            |  This workspace is built once and shared across all your microROS projects — set `MICROROS_WS`
            |  to a stable location outside any individual project and reuse it everywhere.
            |
            |  **Step 1 — choose a location** (edit this, then add it to your shell profile):
            |
            |  ```bash
            |  export MICROROS_WS=/path/to/microros_ws
            |  ```
            |
            |  **Step 2 — build the firmware workspace** (copy-paste as-is once `MICROROS_WS` is set):
            |
            |  ```bash
            |  mkdir -p "${dollar}MICROROS_WS" && cd "${dollar}MICROROS_WS"
            |  source /opt/ros/${dollar}ROS_DISTRO/setup.bash
            |
            |  # 1. Add micro_ros_setup and build it
            |  git clone -b ${dollar}ROS_DISTRO https://github.com/micro-ROS/micro_ros_setup.git src/micro_ros_setup
            |  colcon build --packages-select micro_ros_setup
            |  source install/setup.bash
            |
            |  # 2. Download the micro-ROS client stack
            |  ros2 run micro_ros_setup create_firmware_ws.sh host
            |
            |  # 3. Ignore packages with known build failures that are not needed
            |  touch src/ros2/example_interfaces/COLCON_IGNORE
            |  touch src/uros/micro-ROS-demos/COLCON_IGNORE
            |
            |  # 4. Build the full micro-ROS stack (takes a while, but only done once)
            |  ros2 run micro_ros_setup build_firmware.sh
            |  source install/setup.bash
            |
            |  # 5. Build the micro-XRCE-DDS agent
            |  ros2 run micro_ros_setup create_agent_ws.sh
            |  ros2 run micro_ros_setup build_agent.sh
            |  source install/setup.bash
            |  ```
            |
            |## Quick Start
            |
            |Run from this directory with `MICROROS_WS` set.
            |
            || Target | Description |
            ||---|---|
            || `make build` | Build the micro-ROS app in `MICROROS_WS` and the ROS2 packages here (without their tests) |
            || `make` | Same as `make build` |
            || `make test` | After `make build`: build the ROS2 packages here with their tests, run them (`colcon test`) and report each result (`colcon test-result --verbose`); fails if a test fails or none ran.  The micro-ROS app is not tested |
            || `make launch` | Build, then bring the system up with `ros2 launch` (Python launch file) in this terminal |
            || `make launch-xml` | Same as `make launch`, using the XML launch file |
            || `make launch-terminals` | Build, then start the agent and each node in a terminal window of its own |
            || `make stop` | Send SIGTERM to processes whose command line matches the micro-ROS agent (`micro_ros_agent udp4`) or the nodes' `ros2 run` commands; the match is not limited to this workspace or ROS domain |
            || `make clean` | Remove local build artifacts and copied packages from `MICROROS_WS` |
            || `make microros-config` | Apply `microros_apps/colcon.meta` to `MICROROS_WS` and rebuild the micro-ROS stack (see below) |
            |
            |`make launch` and `make launch-terminals` both bring up the whole system.  `launch` runs
            |one launch file in the foreground, with every node's output in this terminal; Ctrl-C
            |stops it.  `launch-terminals` opens a window per node in `NODE_TERMINAL`
            |(`gnome-terminal`, the default, or `terminator`); `make stop` sends SIGTERM to
            |processes whose command line matches the agent or the nodes (see the table), and child
            |processes whose own command line does not match can keep running.  `make run`, its
            |former name, still works.  Set launch arguments with `LAUNCH_ARGS`, and pick a different
            |launch file with `LAUNCH_FILE`:
            |
            |```bash
            |make launch LAUNCH_ARGS="log_file:=run1.txt"
            |make launch LAUNCH_FILE=${launchStem}_ros2
            |make launch-terminals NODE_TERMINAL=terminator
            |```
            |
            |## Firmware Configuration
            |
            |`microros_apps/colcon.meta` holds the build configuration the generated nodes need
            |from the micro-ROS middleware -- `rmw_microxrcedds`, `microxrcedds_client` and the
            |typesupport packages.  Those live in the firmware workspace and were built by step 4
            |above, not by `make build`, which builds only the application packages.
            |
            |To have any effect it must be installed into that workspace, as
            |`$$MICROROS_WS/src/colcon.meta` -- the path `micro_ros_setup`'s host `build.sh` reads,
            |via `colcon build --metas src`.  Sitting in `microros_apps/` it does nothing.
            |Installing it is therefore a separate step:
            |
            |```bash
            |make microros-config
            |```
            |
            |Run it once after generating, and again whenever `colcon.meta` changes.  Settings that
            |fail quietly if it is never applied:
            |
            |- `RMW_UXRCE_MAX_PUBLISHERS` / `RMW_UXRCE_MAX_SUBSCRIPTIONS` -- these are derived from
            |  the model's port counts and regenerated on every codegen run.  The publisher count
            |  carries one extra beyond the model's ports when rcl logging is on, for the `/rosout`
            |  publisher `rcl_node_init` creates per node.  If the firmware's pools are smaller than
            |  the nodes need, entity creation fails: `rcl_publisher_init` reports `error not set`,
            |  because the rmw returns NULL without setting an error.  Re-apply after adding ports.
            |  `RMW_UXRCE_TRANSPORT` and the agent address are in the same package, so they apply on
            |  every target, host included.
            |- `RCL_COMMAND_LINE_ENABLED=ON` -- **embedded targets only.**  It restores the rcl
            |  argument parsing that `micro_ros_setup` disables in its cross-compiled configs;
            |  without it the rcl arguments in each node's `node_options` block (topic remap rules
            |  in particular) are parsed by nothing.  The option defaults to ON and the host config
            |  does not touch it, so on host the rules are parsed regardless -- and if `rcl` is not
            |  rebuilt in the firmware workspace at all, the nodes simply link the ROS
            |  distribution's `librcl`.  The same reasoning covers `RCL_LOGGING_ENABLED` and
            |  `RCL_LOGGING_IMPLEMENTATION`.
            |
            |Entries outside the marked blocks in `colcon.meta` are derived from the model and are
            |overwritten on each run; the marked blocks (build profile, transport and tuning) are
            |preserved.  To override a derived value, restate its `-D` flag inside a marked block --
            |colcon passes `cmake-args` through in order and CMake takes the last occurrence.
            |
            |`create_firmware_ws.sh` seeds that same path with micro-ROS's stock profile, and
            |`MICROROS_WS` is shared across projects, so when a different `colcon.meta` is already
            |there, `make microros-config` first copies it to `colcon.meta.bak` (and stops if that
            |copy fails), then replaces it.  The stock profile it displaces sizes the
            |`RMW_UXRCE_MAX_*` pools generously and enables `UCLIENT_PROFILE_MULTITHREAD`; the
            |generated one sizes the pools from your model and turns multithreading off, since a
            |generated node drives its XRCE session from a single thread.  If you maintain your own
            |firmware configuration, merge the two rather than letting one replace the other.
            |
            |### On a host workspace the `rcl` entry is inert
            |
            |A firmware workspace created for the **host** platform
            |(`create_firmware_ws.sh host generic`) does not check out `rcl` at all -- on host,
            |micro-ROS is `rmw_microxrcedds` and `rclc` layered over the ROS 2 distribution's own
            |`rcl`, so there is no micro-ROS `rcl` to configure.  The `rcl` entry below therefore
            |matches no package and is silently inert on host; `find_package(rcl)` keeps resolving
            |to `/opt/ros/$$ROS_DISTRO`.  The other entries -- `microxrcedds_client`,
            |`rmw_microxrcedds`, and the typesupport packages -- do apply, since those are checked
            |out and built there.
            |
            |This is usually invisible, because the distribution's `rcl` is built with both
            |argument parsing and logging enabled -- the very things the flags above turn on.  So
            |remap rules and `/rosout` routing work on host whether or not this step is ever run.
            |They stop working the moment the same model is deployed to an embedded target, where
            |the micro-ROS `rcl` fork is used and ships with both features off.  Applying the
            |configuration matters there, and an embedded workspace
            |(`create_firmware_ws.sh <rtos> <board>`) does check `rcl` out, under
            |`firmware/mcu_ws`.
            |
            |One setting to revisit when moving off host: `RCL_LOGGING_IMPLEMENTATION` is emitted
            |as `rcl_logging_spdlog`, which suits a host build.  Embedded targets generally want
            |`rcl_logging_noop`.
            |
            |$appCode
            |
            |## Manual Steps
            |
            |The Makefile targets automate the following steps.
            |
            |### Build
            |
            |Run from this directory. Requires `MICROROS_WS` to be set to the firmware workspace above.
            |
            |```bash
            |source /opt/ros/${dollar}ROS_DISTRO/setup.bash && source "${dollar}MICROROS_WS/install/setup.bash"
            |
            |# Copy the interfaces and microROS app into the firmware workspace and build them
            |cp -r src/${interfacesPkgName} "${dollar}MICROROS_WS/src/"
            |cp -r microros_apps/${microrosPkgName} "${dollar}MICROROS_WS/src/"
            |cd "${dollar}MICROROS_WS" && colcon build --packages-select ${interfacesPkgName} ${microrosPkgName}
            |
            |# Build the ROS2 packages from this workspace
            |cd - && colcon build
            |source install/setup.bash
            |```
            |
            |### Run
            |
            |Each terminal requires:
            |
            |```bash
            |source /opt/ros/${dollar}ROS_DISTRO/setup.bash && source "${dollar}MICROROS_WS/install/setup.bash"
            |```
            |
            |Terminals running ROS2 nodes also need:
            |
            |```bash
            |${sourceBlock("source \"<path-to-this-workspace>/install/setup.bash\"")}
            |```
            |
            |Start the agent before the microROS node(s).
            |
            |```bash
            |# Terminal 1 — micro-XRCE-DDS agent (must start first)
            |ros2 run micro_ros_agent micro_ros_agent udp4 --port 8888
            |
            |${(microRosRunEntries, "\n")}
            |${(ros2RunEntries, "\n")}```
            """
      } else {
        val ros2RunEntries: ISZ[ST] = for (t <- ros2Threads) yield
          st"""# ${genNodeName(t)}
              |ros2 run ${ros2PkgName} ${genExecutableFileName(genNodeName(t))}
              |"""
        // a Prerequisites section for Python nodes only: the C++ readme has never had one
        val isPython: B = nodesLanguage == CodegenNodesCodeLanguage.Python
        val quickStartToc: ST =
          if (isPython) st"""- [Prerequisites](#prerequisites)
                             |- [Quick Start](#quick-start)"""
          else st"- [Quick Start](#quick-start)"
        val prereqSection: ST =
          if (isPython)
            st"""## Prerequisites
                |
                |${genReadmeRos2Prerequisites(nodesLanguage, strictMode, ros2Threads)}
                |
                |## Quick Start"""
          else st"## Quick Start"
        st"""${safeToEdit}
            |
            |# ${modelName} — ROS2 Workspace
            |
            |## Table of Contents
            |
            |$quickStartToc
            |$appCodeToc
            |- [Manual Steps](#manual-steps)
            |  - [Build](#build)
            |  - [Run](#run)
            |
            || Node | Package | Dispatch |
            ||---|---|---|
            |${(for (t <- ros2Threads) yield st"| `${genExecutableFileName(genNodeName(t))}` | `${ros2PkgName}` | ${t.dispatchProtocol.name} |", "\n")}
            |
            |$prereqSection
            |
            || Target | Description |
            ||---|---|
            || `make build` | Build the ROS2 packages (without their tests) |
            || `make` | Same as `make build` |
            || `make test` | Build the ROS2 packages with their tests, run them (`colcon test`) and report each result (`colcon test-result --verbose`); fails if a test fails or none ran |
            || `make launch` | Build, then bring the system up with `ros2 launch` (Python launch file) in this terminal |
            || `make launch-xml` | Same as `make launch`, using the XML launch file |
            || `make launch-terminals` | Build, then start each node in a terminal window of its own |
            || `make stop` | Send SIGTERM to processes whose command line matches the nodes' `ros2 run` commands; the match is not limited to this workspace or ROS domain |
            || `make clean` | Remove build artifacts |
            |
            |`make launch` and `make launch-terminals` both bring up the whole system.  `launch` runs
            |one launch file in the foreground, with every node's output in this terminal; Ctrl-C
            |stops it.  `launch-terminals` opens a window per node in `NODE_TERMINAL`
            |(`gnome-terminal`, the default, or `terminator`); `make stop` sends SIGTERM to
            |processes whose command line matches the nodes (see the table), and child processes
            |whose own command line does not match can keep running.  `make run`, its former name,
            |still works.  Set launch arguments with `LAUNCH_ARGS`:
            |
            |```bash
            |make launch LAUNCH_ARGS="log_file:=run1.txt"
            |make launch-terminals NODE_TERMINAL=terminator
            |```
            |
            |$appCode
            |
            |## Manual Steps
            |
            |The Makefile targets automate the following steps.
            |
            |### Build
            |
            |```bash
            |source /opt/ros/${dollar}ROS_DISTRO/setup.bash
            |colcon build --cmake-args -DBUILD_TESTING=OFF
            |source install/setup.bash
            |```
            |
            |### Test
            |
            |```bash
            |source /opt/ros/${dollar}ROS_DISTRO/setup.bash
            |colcon build --cmake-args -DBUILD_TESTING=ON
            |colcon test-result --delete-yes
            |colcon test
            |colcon test-result --verbose
            |```
            |
            |### Run
            |
            |Each terminal requires:
            |
            |```bash
            |${sourceBlock(s"source /opt/ros/${dollar}ROS_DISTRO/setup.bash && source install/setup.bash")}
            |```
            |
            |```bash
            |${(ros2RunEntries, "\n")}```
            """
      }

    return (IS("readme.md"), content, F, IS())
  }

  //================================================
  //  M A K E F I L E
  //================================================

  // The launch-file stem the launch targets default to.  A model may declare several systems and
  // therefore several entry launch files, so the first is the default and LAUNCH_FILE overrides it.
  @strictpure def defaultLaunchStem(systemComponents: ISZ[AadlSystem]): String =
    if (systemComponents.isEmpty) "" else systemComponents(0).identifier

  // launch and launch-xml run the same system through the two generated formats; `launch` is the
  // one to reach for, and picks Python.  launch-py is kept as an alias of launch for scripts that
  // name it.  Both take LAUNCH_ARGS so parameters and remappings can
  // be set without editing the launch file, and LAUNCH_FILE so the ROS2-only half (or another
  // system) can be started instead of the whole thing.
  //
  // BRINGUP_PKG is written as $(ROS2_PKG)_bringup when that is what it is (C++ nodes), and as the
  // bringup package's own name otherwise: the bringup name does not follow the node package's
  // (genNodePackageName), so for Python nodes the suffix form would name a package that does not
  // exist.
  def genMakefileLaunchTargets(launchStem: String, ros2PkgName: String, bringupPkgName: String,
                               sourceLine: String, tab: String): ST = {
    val bringupPkgRef: String =
      if (bringupPkgName == s"${ros2PkgName}_bringup") "$(ROS2_PKG)_bringup" else bringupPkgName
    if (launchStem == "") {
      return st""
    }
    return (
      st"""
          |# Arguments passed to `ros2 launch`, e.g.
          |#   make launch LAUNCH_ARGS="log_file:=run1.txt joystick_dev:=/dev/input/by-id/<pad>-joystick"
          |# `ros2 launch --show-args $$(BRINGUP_PKG) $$(LAUNCH_FILE).launch.py` lists what the file
          |# accepts.  Unlike ROS_ARGS above these are launch arguments, not rcl arguments: they are
          |# declared by the launch file and reach a node through its parameters.
          |#
          |# Device arguments take a by-id path rather than /dev/input/jsN, which is assigned in
          |# connection order and moves across replugs; `ls /dev/input/by-id` lists them.  Every
          |# argument also needs a non-empty value -- `name:=` is rejected as malformed -- so an
          |# argument whose value should be empty has to be changed in the launch file instead.
          |LAUNCH_ARGS ?=
          |
          |# Which launch file to run.  ${launchStem} brings up the whole system on this host;
          |# ${launchStem}_ros2 brings up only the ROS2 half, for when the micro-ROS nodes run on
          |# hardware and the agent is reachable elsewhere.
          |LAUNCH_FILE ?= ${launchStem}
          |
          |BRINGUP_PKG := ${bringupPkgRef}
          |
          |# Both formats are generated from the same model and launch the same system; pick
          |# whichever you prefer to hand-edit.  Either runs every node from one launch file in
          |# this terminal, with all nodes' output here; Ctrl-C stops them.
          |launch: build
          |${tab}bash -c "${sourceLine} && ros2 launch $$(BRINGUP_PKG) $$(LAUNCH_FILE).launch.py $$(LAUNCH_ARGS)"
          |
          |# Alias of launch
          |launch-py: launch
          |
          |launch-xml: build
          |${tab}bash -c "${sourceLine} && ros2 launch $$(BRINGUP_PKG) $$(LAUNCH_FILE).launch.xml $$(LAUNCH_ARGS)"
          |""")
  }

  // The terminal program launch-terminals opens one window per node in.  NODE_TERMINAL rather than
  // TERMINAL, which some desktop setups already export for their own use.  The supported programs
  // take --title alike but differ in the flag before the command (gnome-terminal --, terminator
  // -x).  terminator gets --no-dbus: with D-Bus, a terminator already running receives the -x
  // arguments joined into one string and runs that through a shell, which loses the quoting around
  // the bash -c command.  A terminator without D-Bus stays in the foreground, so it is put in the
  // background.  check-terminal
  // reports an unsupported or missing program instead of letting every node fail to start.
  def genMakefileTerminalVars(): ST = {
    return (
      st"""# The terminal program `make launch-terminals` opens one window per node in:
          |# gnome-terminal (the default) or terminator, e.g.
          |#   make launch-terminals NODE_TERMINAL=terminator
          |# `make launch` needs no terminal program.
          |NODE_TERMINAL ?= gnome-terminal
          |TERMINAL_EXEC_gnome-terminal := --
          |TERMINAL_EXEC_terminator     := --no-dbus -x
          |TERMINAL_BG_terminator       := &
          |TERMINAL_EXEC = $$(TERMINAL_EXEC_$$(NODE_TERMINAL))
          |TERMINAL_BG   = $$(TERMINAL_BG_$$(NODE_TERMINAL))""")
  }

  def genMakefileCheckTerminal(tab: String): ST = {
    return (
      st"""check-terminal:
          |${tab}@test -n "$$(TERMINAL_EXEC)" || { echo "ERROR: NODE_TERMINAL=$$(NODE_TERMINAL) is not supported; use gnome-terminal or terminator, or run 'make launch', which needs no terminal program."; exit 1; }
          |${tab}@command -v $$(NODE_TERMINAL) >/dev/null 2>&1 || { echo "ERROR: $$(NODE_TERMINAL) is not installed.  Run 'make launch', which starts all nodes in this terminal, or set NODE_TERMINAL to gnome-terminal or terminator."; exit 1; }""")
  }

  // One node's window in launch-terminals
  @strictpure def genMakefileTerminalLine(tab: String, title: String, command: String): ST =
    st"""${tab}$$(NODE_TERMINAL) --title="$title" $$(TERMINAL_EXEC) bash -c "$command; exec bash" $$(TERMINAL_BG)"""

  // nodesLanguage and strictMode as for genReadme: a workspace of lax Python nodes runs on
  // laxPythonRmw unless the environment or the make command line names another middleware.
  //
  // Targets: `make` only builds.  launch (ros2 launch, one terminal) and launch-terminals (one
  // window per node) are the two ways to bring the system up; run is a deprecated alias of
  // launch-terminals, the name it had before.
  def genMakefile(modelName: String, nodesLanguage: CodegenNodesCodeLanguage.Type, strictMode: B,
                  ros2Threads: ISZ[AadlThread],
                  microRosThreads: ISZ[AadlThread],
                  systemComponents: ISZ[AadlSystem]): (ISZ[String], ST, B, ISZ[Marker]) = {
    val ros2PkgName: String = genNodePackageName(modelName, nodesLanguage)
    val bringupPkgName: String = genBringupPackageName(modelName)
    val microrosPkgName: String = genMicroRosPackageName(modelName)
    val safeToEdit: String = CommentTemplate.safeToEditComment_hash
    val launchStem: String = defaultLaunchStem(systemComponents)

    val tab: String = "\t"
    // make test's error when no test ran: Python node packages always have their linters' tests, so it names
    // where a C++ node's test goes
    val noTestRan: String =
      if (nodesLanguage == CodegenNodesCodeLanguage.Cpp && ros2Threads.nonEmpty)
        "ERROR: no test ran: no package here defines a test (a C++ node's test is src/$(ROS2_PKG)/test/<node>_test.cpp)."
      else "ERROR: no test ran: no package here defines a test."

    // ROS_ARGS's line, followed for lax Python nodes by the middleware they run on; one block, so
    // ST does not indent its later lines (see genReadme)
    val rosArgsBlock: ST =
      if (isLaxPython(nodesLanguage, strictMode, ros2Threads)) {
        val precedence: ST =
          if (microRosThreads.nonEmpty)
            st"""# command line takes precedence.  The micro-ROS nodes keep rmw_microxrcedds, set on their
                |# own command lines."""
          else st"# command line takes precedence."
        st"""ROS_ARGS ?=
            |
            |# Lax Python nodes run on rclpy's multi-threaded executor, which busy-loops on Jazzy's
            |# default Fast DDS (ros2/rmw_fastrtps#929; the fix's Jazzy backport is pending) and then
            |# drops most of their inputs, so the nodes here run on Cyclone DDS
            |# (ros-jazzy-rmw-cyclonedds-cpp).  An RMW_IMPLEMENTATION in the environment or on the make
            |$precedence
            |export RMW_IMPLEMENTATION ?= ${laxPythonRmw}"""
      } else {
        st"ROS_ARGS ?="
      }

    val content: ST =
      if (microRosThreads.nonEmpty) {
        val runLines: ISZ[ST] =
          ISZ[ST](
            genMakefileTerminalLine(tab, "[agent] micro-XRCE-DDS",
              "$(SOURCE_BASE) && ros2 run micro_ros_agent micro_ros_agent udp4 --port 8888"),
            st"${tab}sleep 2"
          ) ++
          (for (t <- microRosThreads) yield
            genMakefileTerminalLine(tab, s"[microROS] ${genExecutableFileName(genNodeName(t))}",
              s"$$(SOURCE_BASE) && RMW_IMPLEMENTATION=rmw_microxrcedds ros2 run $$(MICROROS_PKG) ${genExecutableFileName(genNodeName(t))} $$(ROS_ARGS)")) ++
          (for (t <- ros2Threads) yield
            genMakefileTerminalLine(tab, s"[ROS2] ${genExecutableFileName(genNodeName(t))}",
              s"$$(SOURCE_BASE) && $$(SOURCE_LOCAL) && ros2 run $$(ROS2_PKG) ${genExecutableFileName(genNodeName(t))} $$(ROS_ARGS)"))

        val stopLines: ISZ[ST] =
          ISZ[ST](st"${tab}-pkill -f 'micro_ros_agent udp4' 2>/dev/null || true") ++
          (for (t <- microRosThreads) yield
            st"${tab}-pkill -f 'ros2 run $$(MICROROS_PKG) ${genExecutableFileName(genNodeName(t))}' 2>/dev/null || true") ++
          (for (t <- ros2Threads) yield
            st"${tab}-pkill -f 'ros2 run $$(ROS2_PKG) ${genExecutableFileName(genNodeName(t))}' 2>/dev/null || true")

        st"""${safeToEdit}
            |
            |MICROROS_WS ?= $$(error MICROROS_WS is not set. Export it to the path of your micro-ROS firmware workspace.)
            |ROS2_PKG       := ${ros2PkgName}
            |INTERFACES_PKG := ${genInterfacesPackageName(modelName)}
            |MICROROS_PKG   := ${microrosPkgName}
            |
            |# Extra rcl arguments appended to every `ros2 run` of launch-terminals, e.g.
            |#   make launch-terminals ROS_ARGS="--ros-args -p log_file_name:=uros-demo.txt"
            |# Node parameters must be declared by the node before a value here takes effect.
            |$rosArgsBlock
            |
            |# The workspace paths are single-quoted, since these lines run inside bash -c "...": a path
            |# with spaces must reach the inner shell as one word.
            |SOURCE_BASE  := source /opt/ros/$$$${ROS_DISTRO}/setup.bash && source '$$(MICROROS_WS)/install/setup.bash'
            |SOURCE_LOCAL := source '$$(CURDIR)/install/setup.bash'
            |
            |${genMakefileTerminalVars()}
            |
            |.PHONY: all build build-microros build-ros2 microros-config test launch launch-py launch-xml launch-terminals run stop clean check-ros2 check-terminal
            |
            |# `make` only builds; `make launch` or `make launch-terminals` brings the system up
            |all: build
            |
            |build: check-ros2 build-microros build-ros2
            |
            |# Applies microros_apps/colcon.meta to the firmware workspace and rebuilds the
            |# micro-ROS stack with it.  This is NOT part of `make build`: colcon.meta configures
            |# the micro-ROS middleware (rcl, rmw_microxrcedds, ...), which lives in MICROROS_WS
            |# and is built once, not the application packages built from here.
            |#
            |# Run this once after generating, and again whenever colcon.meta changes -- notably
            |# after adding ports, since the RMW_UXRCE_MAX_* pool sizes are derived from the model
            |# and undersized pools fail entity creation without a diagnostic.  On embedded targets
            |# it additionally restores RCL_COMMAND_LINE_ENABLED, which micro_ros_setup disables
            |# there; until then the rcl arguments in each node's node_options block are silently
            |# ignored.  The host config does not disable it, so that part is moot on host.
            |#
            |# It goes to $$(MICROROS_WS)/src/colcon.meta, which is where the host firmware build
            |# reads it from: micro_ros_setup's host build.sh runs `colcon build --metas src`, and
            |# its create.sh seeds that same path with the stock profile.  A colcon.meta placed at
            |# the workspace root is read by nothing.
            |#
            |# MICROROS_WS is shared across projects and the stock profile is already at that path,
            |# so any existing colcon.meta is backed up to colcon.meta.bak rather than discarded.
            |# The backup is only taken when what is there is not already our own copy, otherwise
            |# a second run of this target would overwrite the stock backup with the project profile.
            |#
            |# --cmake-force-configure is forwarded to colcon (build_firmware.sh shifts past -- and
            |# the host config passes the remaining "$$$$@" to each colcon build).  Without it a changed
            |# colcon.meta can leave the existing CMake caches in place, so the target reports success
            |# while the new settings never take effect -- the same silent-failure shape as an ignored
            |# remap rule.  Note the doubled --: `ros2 run` parses its own command line with argparse,
            |# which swallows the first --, so a single one never reaches build_firmware.sh and its
            |# getopts rejects --cmake-force-configure as an illegal option.
            |microros-config: check-ros2
            |	@if [ -f "$$(MICROROS_WS)/src/colcon.meta" ] && ! cmp -s "$$(MICROROS_WS)/src/colcon.meta" microros_apps/colcon.meta; then \
            |	  cp "$$(MICROROS_WS)/src/colcon.meta" "$$(MICROROS_WS)/src/colcon.meta.bak" && \
            |	  echo "Backed up existing src/colcon.meta to src/colcon.meta.bak"; \
            |	fi
            |	cp microros_apps/colcon.meta "$$(MICROROS_WS)/src/colcon.meta"
            |	cd "$$(MICROROS_WS)" && bash -c "$$(SOURCE_BASE) && ros2 run micro_ros_setup build_firmware.sh -- -- --cmake-force-configure"
            |	@echo "Firmware rebuilt with microros_apps/colcon.meta. Re-run 'make build' to rebuild the app packages against it."
            |
            |check-ros2:
            |	@test -n "$$$${ROS_DISTRO}" || { echo "ERROR: ROS_DISTRO is not set. Source a ROS2 installation first (e.g., source /opt/ros/jazzy/setup.bash)."; exit 1; }
            |	@test -f "/opt/ros/$$$${ROS_DISTRO}/setup.bash" || { echo "ERROR: /opt/ros/$$$${ROS_DISTRO}/setup.bash not found."; exit 1; }
            |
            |# Run under `env -i` so only the ROS2 distribution and MICROROS_WS are on the
            |# environment.  colcon writes whatever is on AMENT_PREFIX_PATH/COLCON_PREFIX_PATH at
            |# build time into the generated setup scripts as a prefix chain, and MICROROS_WS is
            |# shared across projects -- so building into it with another workspace sourced leaves
            |# that workspace chained into MICROROS_WS permanently, for every project that uses it
            |# afterwards.  Clearing just one of the two variables is not enough; both seed the chain.
            |build-microros:
            |	cp -r src/$$(INTERFACES_PKG) "$$(MICROROS_WS)/src/"
            |	cp -r microros_apps/$$(MICROROS_PKG) "$$(MICROROS_WS)/src/"
            |	cd "$$(MICROROS_WS)" && env -i HOME="$$$$HOME" PATH="$$$$PATH" ROS_DISTRO="$$$${ROS_DISTRO}" \
            |	  bash --noprofile --norc -c "$$(SOURCE_BASE) && colcon build --packages-select $$(INTERFACES_PKG) $$(MICROROS_PKG)"
            |
            |# `make build` leaves the tests out (BUILD_TESTING=OFF); `make test` builds them (BUILD_TESTING=ON), deletes the
            |# results of earlier runs, runs the tests (colcon test) and fails if any failed (colcon test-result) or if none
            |# ran.  Run it after `make build`: it needs the micro-ROS packages built in MICROROS_WS.
            |build-ros2:
            |	bash -c "$$(SOURCE_BASE) && colcon build --cmake-args -DBUILD_TESTING=OFF && $$(SOURCE_LOCAL)"
            |
            |test: check-ros2
            |	bash -c "$$(SOURCE_BASE) && colcon build --cmake-args -DBUILD_TESTING=ON && colcon test-result --delete-yes > /dev/null && colcon test && colcon test-result --verbose"
            |	@bash -c "$$(SOURCE_BASE) && colcon test-result" | grep -q '^Summary: [1-9]' || { echo "${noTestRan}"; exit 1; }
            |
            |${genMakefileCheckTerminal(tab)}
            |
            |# Starts the agent and every node in a terminal window of its own; `make stop` sends SIGTERM to
            |# processes matching their command lines (see the readme)
            |launch-terminals: check-terminal build
            |${(runLines, "\n")}
            |	@echo "Nodes launched. 'make stop' sends SIGTERM to processes matching their command lines."
            |
            |# Deprecated: the former name of launch-terminals
            |run: launch-terminals
            |	@echo "Note: 'make run' is deprecated; use 'make launch-terminals'."
            |${genMakefileLaunchTargets(launchStem, ros2PkgName, bringupPkgName, "$(SOURCE_BASE) && $(SOURCE_LOCAL)", tab)}
            |stop:
            |${(stopLines, "\n")}
            |
            |clean:
            |	rm -rf build install log
            |	rm -rf "$$(MICROROS_WS)/src/$$(INTERFACES_PKG)" "$$(MICROROS_WS)/src/$$(MICROROS_PKG)"
            |	rm -rf "$$(MICROROS_WS)/build/$$(INTERFACES_PKG)" "$$(MICROROS_WS)/build/$$(MICROROS_PKG)"
            |	rm -rf "$$(MICROROS_WS)/install/$$(INTERFACES_PKG)" "$$(MICROROS_WS)/install/$$(MICROROS_PKG)"
            """
      } else {
        val runLines: ISZ[ST] = for (t <- ros2Threads) yield
          genMakefileTerminalLine(tab, s"[ROS2] ${genExecutableFileName(genNodeName(t))}",
            s"$$(SOURCE_ROS) && $$(SOURCE_LOCAL) && ros2 run $$(ROS2_PKG) ${genExecutableFileName(genNodeName(t))} $$(ROS_ARGS)")

        val stopLines: ISZ[ST] = for (t <- ros2Threads) yield
          st"${tab}-pkill -f 'ros2 run $$(ROS2_PKG) ${genExecutableFileName(genNodeName(t))}' 2>/dev/null || true"

        st"""${safeToEdit}
            |
            |ROS2_PKG     := ${ros2PkgName}
            |SOURCE_ROS   := source /opt/ros/$$$${ROS_DISTRO}/setup.bash
            |# The workspace path is single-quoted, since this line runs inside bash -c "...": a path with
            |# spaces must reach the inner shell as one word.
            |SOURCE_LOCAL := source '$$(CURDIR)/install/setup.bash'
            |
            |# Extra rcl arguments appended to every `ros2 run` of launch-terminals, e.g.
            |#   make launch-terminals ROS_ARGS="--ros-args -p log_file_name:=uros-demo.txt"
            |# Node parameters must be declared by the node before a value here takes effect.
            |$rosArgsBlock
            |
            |${genMakefileTerminalVars()}
            |
            |.PHONY: all build test launch launch-py launch-xml launch-terminals run stop clean check-ros2 check-terminal
            |
            |# `make` only builds; `make launch` or `make launch-terminals` brings the system up
            |all: build
            |
            |check-ros2:
            |	@test -n "$$$${ROS_DISTRO}" || { echo "ERROR: ROS_DISTRO is not set. Source a ROS2 installation first (e.g., source /opt/ros/jazzy/setup.bash)."; exit 1; }
            |	@test -f "/opt/ros/$$$${ROS_DISTRO}/setup.bash" || { echo "ERROR: /opt/ros/$$$${ROS_DISTRO}/setup.bash not found."; exit 1; }
            |
            |# `make build` leaves the tests out (BUILD_TESTING=OFF); `make test` builds them (BUILD_TESTING=ON), deletes the
            |# results of earlier runs, runs the tests (colcon test) and fails if any failed (colcon test-result) or if none
            |# ran.
            |build: check-ros2
            |	bash -c "$$(SOURCE_ROS) && colcon build --cmake-args -DBUILD_TESTING=OFF && $$(SOURCE_LOCAL)"
            |
            |test: check-ros2
            |	bash -c "$$(SOURCE_ROS) && colcon build --cmake-args -DBUILD_TESTING=ON && colcon test-result --delete-yes > /dev/null && colcon test && colcon test-result --verbose"
            |	@bash -c "$$(SOURCE_ROS) && colcon test-result" | grep -q '^Summary: [1-9]' || { echo "${noTestRan}"; exit 1; }
            |
            |${genMakefileCheckTerminal(tab)}
            |
            |# Starts every node in a terminal window of its own; `make stop` sends SIGTERM to processes
            |# matching their command lines (see the readme)
            |launch-terminals: check-terminal build
            |${(runLines, "\n")}
            |	@echo "Nodes launched. 'make stop' sends SIGTERM to processes matching their command lines."
            |
            |# Deprecated: the former name of launch-terminals
            |run: launch-terminals
            |	@echo "Note: 'make run' is deprecated; use 'make launch-terminals'."
            |${genMakefileLaunchTargets(launchStem, ros2PkgName, bringupPkgName, "$(SOURCE_ROS) && $(SOURCE_LOCAL)", tab)}
            |stop:
            |${(stopLines, "\n")}
            |
            |clean:
            |	rm -rf build install log
            """
      }

    return (IS("Makefile"), content, F, IS())
  }
}
