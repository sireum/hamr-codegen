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
      members = members ++ ISZ(("lock_", "the dispatch lock"), ("inDataPortTupleVector", "the input vector"),
        ("outPortTupleVector", "the output vector"), ("receiveInputs", "receiveInputs"), ("enqueue", "enqueue"),
        ("sendOutputs", "sendOutputs"))
      if (periodic) {
        members = members ++ ISZ(("inEventPortTupleVector", "the event input vector"),
          ("timeTriggeredCaller", "the dispatch caller"))
      }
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
        members = members ++ (for (a <- pyEndpointAttributes(genPortName(p), "subscription", topics)) yield (a, of))
        if (strictAADLMode) {
          members = members ++ ISZ((s"accept_${id}", of), (s"infrastructureIn_${id}", of), (s"applicationIn_${id}", of))
          if (isData) {
            members = members :+ ((s"init_${id}", of))
          }
          if (periodic || isData) {
            members = members :+ ((s"get_${id}", of))
          } else {
            members = members ++ ISZ((s"${id}_thread", of), (s"handle_${id}", of), (s"handle_${id}_base", of))
          }
        } else {
          if (isData) {
            members = members :+ ((s"init_${id}", of))
          }
          if (isEvent) {
            members = members :+ ((s"event_handle_${id}", of))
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
        members = members ++ (for (a <- pyEndpointAttributes(genPortName(p), "publisher", topics)) yield (a, of))
        members = members :+ ((s"put_${id}", of))
        if (strictAADLMode) {
          members = members ++ ISZ((s"sendOut_${id}", of), (s"infrastructureOut_${id}", of), (s"applicationOut_${id}", of))
        }
      }
    }
    return members
  }

  // The arguments to the rclpy Node constructor: the node name, plus the namespace when the model
  // assigns one (Generator.genCppNodeCtorArgs is the C++ counterpart).
  def genPyNodeCtorArgs(component: AadlThread): ST = {
    val nodeName = genNodeName(component)
    RosUtil.getRosNamespace(component) match {
      case string"" => return st""""${nodeName}""""
      case ns => return st""""${nodeName}", namespace="${ns}""""
    }
  }

  //================================================
  //  M e s s a g e   T y p e s
  //================================================

  // How Python code refers to a message type: the name it is bound to, and the import that binds
  // it.  C++ qualifies every type by namespace and needs none of this.
  @datatype class PyMsgType(val name: String,
                            val importDecl: String)

  // The module-level names the generated Python imports, which a message type must not shadow: a
  // native rosgraph_msgs/Clock imported as Clock would replace rclpy's Clock in the timer, and a
  // generated record named Node would replace the nodes' base class.
  val pyReservedNames: ISZ[String] = ISZ("rclpy", "Node", "deque", "Union", "threading",
    callback_group_type, "Clock", "ClockType", "MultiThreadedExecutor", "message_to_yaml")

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
      return PyMsgType(dtype.name, s"from ${packageName}.msg import ${dtype.name}")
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
    return PyMsgType(alias, s"from ${packageName}.msg import ${dtype.name} as ${alias}")
  }

  @strictpure def emptyMsgType(interfacesPackageName: String): PyMsgType =
    PyMsgType(emptyMsgTypeName, s"from ${interfacesPackageName}.msg import ${emptyMsgTypeName}")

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
                         datatypeMap: Map[AadlType, Ros2Datatype], reporter: Reporter): ISZ[String] = {
    var imports: ISZ[String] = ISZ()
    for (p <- ports) {
      val importDecl: String = genPortMsgType(p, interfacesPackageName, datatypeMap, reporter).importDecl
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
    else st"""self.get_logger().info(f"Received ${port.identifier}: {self.message_to_string(${msgExpr})}")"""

  //================================================
  //  Setup file for node source package (Python)
  //    Example: https://github.com/santoslab/ros-examples/blob/main/tempControl_ws/src/tc_py_pkg/setup.py
  //================================================

  // genPySetupEntryPointDecl - generates entry point declaration
  //   (console scripts entry) in setup file

  //  Example:
  //   "ts_exe = tc_py_pkg.ts_src:main"
  def genPySetupEntryPointDecl(modelName: String,
                               componentName: String): ST = {
    val node_source_file_nameT = st"${componentName}_runner"
    val py_package_nameT = genPyPackageName(modelName)
    val node_executable_file_nameT = genExecutableFileName(componentName)
    val entryPointDecl: ST
    = st"\"${node_executable_file_nameT} = ${py_package_nameT}.base_code.${node_source_file_nameT}:${py_src_node_entry_point_name}\""
    return entryPointDecl
  }

  //  Setup file for node source package
  //    Example: https://github.com/santoslab/ros-examples/blob/main/tempControl_ws/src/tc_py_pkg/setup.py
  def genPySetupFile(modelName: String, threadComponents: ISZ[AadlThread]): (ISZ[String], ST, B, ISZ[Marker]) = {
    val top_level_package_nameT: String = genPyPackageName(modelName)
    val fileName: String = "setup.py"

    // build entry point declarations
    var entry_point_decls: ISZ[ST] = IS()
    for (comp <- threadComponents) {
      entry_point_decls =
        entry_point_decls :+ genPySetupEntryPointDecl(modelName, genNodeName(comp))
    }

    val setupFileBody =
      st"""# ${fileName}   in  src/${top_level_package_nameT}
          |
          |${CommentTemplate.doNotEditComment_hash}
          |
          |from setuptools import find_packages, setup
          |
          |package_name = '${top_level_package_nameT}'
          |
          |setup(
          |    name=package_name,
          |    version='0.0.0',
          |    packages=find_packages(exclude=['test']),
          |    data_files=[
          |        ('share/ament_index/resource_index/packages',
          |            ['resource/' + package_name]),
          |        ('share/' + package_name, ['package.xml']),
          |    ],
          |    install_requires=['setuptools'],
          |    zip_safe=True,
          |    maintainer='sireum',
          |    maintainer_email='sireum@todo.todo',
          |    description='TODO: Package description',
          |    license='TODO: License declaration',
          |    tests_require=['pytest'],
          |    entry_points={
          |        'console_scripts': [
          |            ${(entry_point_decls, ",\n")}
          |        ],
          |    },
          |)
        """

    val filePath: ISZ[String] = IS("src", top_level_package_nameT, fileName)

    return (filePath, setupFileBody, true, IS())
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
          |    self.enqueue(self.infrastructureIn_${portName}, val)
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
    val portName = genPortName(inPort)
    val handlerName = inPort.identifier
    val outPortNames: ISZ[String] = Generator.subscriptionTopicNames(inPort, derivedTopicNames)

    val handler: ST = st"self.accept_${handlerName}"

    if (outPortNames.size == 1) {
      val topicName = outPortNames.apply(0)

      val portCode: ST =
        st"""self.${portName}_subscription_ = self.create_subscription(
            |    ${portType},
            |    "${topicName}",
            |    ${handler},
            |    1,
            |    callback_group=self.${callback_group_name})
        """
      return portCode
    }

    // If the port is a fan in port
    var inputInstances: ISZ[ST] = IS()
    var counter = 1

    for (outPortName <- outPortNames) {
      inputInstances = inputInstances :+
        st"""self.${portName}_subscription_${counter} = self.create_subscription(
            |    ${portType},
            |    "${outPortName}",
            |    ${handler},
            |    1,
            |    callback_group=self.${callback_group_name})
        """
      counter = counter + 1
    }

    val fanPortCode: ST =
      st"${(inputInstances, "\n")}"

    return fanPortCode
  }

  def genPyThread(inPort: AadlPort, portType: String): ST = {
    val handlerName = inPort.identifier

    val thread: ST =
      st"""def ${handlerName}_thread(self):
        |    with self.lock_:
        |        self.receiveInputs(self.infrastructureIn_${handlerName}, self.applicationIn_${handlerName})
        |        if len(self.applicationIn_${handlerName}) == 0: return
        |        self.handle_${handlerName}_base(self.applicationIn_${handlerName}[0])
        |        self.applicationIn_${handlerName}.pop()
        |        self.sendOutputs()
      """

    return thread
  }

  def genPyMessageAcceptor(inPort: AadlPort, isSporadic: B, portType: String): ST = {
    val handlerName = inPort.identifier

    val handler: ST =
      if (!isSporadic || inPort.isInstanceOf[AadlDataPort]) st"self.enqueue(self.infrastructureIn_${handlerName}, msg)"
      else
        st"""self.enqueue(self.infrastructureIn_${handlerName}, msg)
            |thread = threading.Thread(target=self.${handlerName}_thread)
            |thread.daemon = True
            |thread.start()
         """

    val method: ST =
      st"""def accept_${handlerName}(self, msg):
          |    ${handler}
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

  def genPyGetApplicationInValue(inPort: AadlPort, portType: String): ST = {
    val portName = inPort.identifier

    val subscriptionMessageHeader: ST =
      st"""def get_${portName}(self):
         |    msg = self.applicationIn_${portName}[0]
         |    return msg
       """
    return subscriptionMessageHeader
  }

  def genPySubscriptionHandlerVirtualStrict(inPort: AadlPort, portType: String): ST = {
    val handlerName = inPort.identifier

    var handlerCode: ST = st""
    if (isEventPort(portType)) {
      handlerCode =
        st"""def handle_${handlerName}(self):
           |    raise NotImplementedError("Subclasses must implement this method")
         """
    } else {
      handlerCode =
        st"""def handle_${handlerName}(self, msg):
            |    raise NotImplementedError("Subclasses must implement this method")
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
          |        self.get_logger.error("Receiving wrong type of variable on port ${handlerName}.\nThis shouldn't be possible.  If you are seeing this message, please notify this tool's current maintainer.")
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
    val portName = genPortName(outPort)
    val inPortNames: ISZ[String] = Generator.publisherTopicNames(outPort, derivedTopicNames)

    if (inPortNames.size == 1) {
      val inPortName = inPortNames.apply(0)

      val portCode: ST =
        st"""self.${portName}_publisher_ = self.create_publisher(
           |    ${portType},
           |    "${inPortName}",
           |    1)
         """
      return portCode
    }

    // If the port is a fan out port
    var outputInstances: ISZ[ST] = IS()
    var counter = 1

    for (inPortName <- inPortNames) {
      outputInstances = outputInstances :+
        st"""self.${portName}_publisher_${counter} = self.create_publisher(
           |    ${portType},
           |    "${inPortName}",
           |    1)
         """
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
    val portName = genPortName(outPort)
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
         |        self.get_logger().error("Sending out wrong type of variable on port ${handlerName}.\nThis shouldn't be possible.  If you are seeing this message, please notify this tool's current maintainer.")
       """
    return publisherCode
  }

  def genPyPutMsgMethodStrict(outPort: AadlPort, portType: String): ST = {
    val handlerName = outPort.identifier

    var putMsgCode: ST = st""

    if (isEventPort(portType)) {
      putMsgCode =
        st"""def put_${handlerName}(self):
          |    self.enqueue(self.applicationOut_${handlerName}, ${portType}())
        """
    }
    else {
      putMsgCode =
        st"""def put_${handlerName}(self, msg):
          |    self.enqueue(self.applicationOut_${handlerName}, msg)
        """
    }
    return putMsgCode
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
  def genPyTopicSubscription(inPort: AadlPort, portType: String, derivedTopicNames: ISZ[String]): ST = {
    val portName = genPortName(inPort)
    val handlerName = inPort.identifier
    val outPortNames: ISZ[String] = Generator.subscriptionTopicNames(inPort, derivedTopicNames)

    var handler: ST = st""

    if(isEventPort(portType)) {
      handler = st"self.event_handle_${handlerName}"
    }
    else {
      handler = st"self.handle_${handlerName}"
    }

    if (outPortNames.size == 1) {
      val topicName = outPortNames.apply(0)
      val portCode: ST =
        st"""self.${portName}_subscription_ = self.create_subscription(
          |    ${portType},
          |    "${topicName}",
          |    ${handler},
          |    1,
          |    callback_group=self.${callback_group_name})
        """
      return portCode
    }

    // If the port is a fan in port
    var inputInstances: ISZ[ST] = IS()
    var counter = 1

    for (outPortName <- outPortNames) {
      inputInstances = inputInstances :+
        st"""self.${portName}_subscription_${counter} = self.create_subscription(
            |    ${portType},
            |    "${outPortName}",
            |    ${handler},
            |    1,
            |    callback_group=self.${callback_group_name})
          """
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
              |self.get_logger().info(f"Received ${inDataPort.identifier}: {self.message_to_string(${pyLocalName(inDataPort.identifier)})}")
            """
      }
    }


    var subscriptionHandlerHeader: ST = st""
    if (isEventPort(portType)) {
      subscriptionHandlerHeader = st"""def handle_${handlerName}(self):
                                      |    # Handle ${handlerName} event
                                      |    self.get_logger().info("Received ${handlerName}")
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
            |    raise NotImplementedError("Subclasses must implement this method")
          """
    } else {
      handlerCode =
        st"""def handle_${handlerName}(self, msg):
            |    raise NotImplementedError("Subclasses must implement this method")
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
    val portName = genPortName(outPort)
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
          |    raise NotImplementedError("Subclasses must implement this method")
        """
    return timeTriggered
  }

  def genPyTimeTriggeredStrict(component: AadlThread, reporter: Reporter): ST = {
    return genPyTimer(component, "timeTriggeredCaller", reporter)
  }

  def genPyTimeTriggeredTimer(component: AadlThread, reporter: Reporter): ST = {
    return genPyTimer(component, "timeTriggered", reporter)
  }

  def genPyInDataPortTupleVector(portNames: ISZ[String]): ST = {
    var tuples: ISZ[String] = IS()

    for (name <- portNames) {
      tuples = tuples :+ s"[self.infrastructureIn_${name}, self.applicationIn_${name}]"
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
      tuples = tuples :+ s"[self.infrastructureIn_${name}, self.applicationIn_${name}]"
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
      tuples = tuples :+ s"[self.applicationOut_${name}, self.infrastructureOut_${name}, self.sendOut_${name}]"
    }

    val vector: ST =
      st"""self.outPortTupleVector = [
        |    ${(tuples, ",\n")}
        |]
      """
    return vector
  }

  def genPyTimeTriggeredCaller(): ST = {
    val timeTriggered: ST =
      st"""def timeTriggeredCaller(self):
        |    self.receiveInputs()
        |    self.timeTriggered()
        |    self.sendOutputs()
      """
    return timeTriggered
  }

  def genPyReceiveInputsSporadic(): ST = {
    val method: ST =
      st"""def receiveInputs(self, infrastructureQueue, applicationQueue):
        |    if not(len(infrastructureQueue) == 0):
        |        eventMsg = infrastructureQueue[0]
        |        infrastructureQueue.pop()
        |        self.enqueue(applicationQueue, eventMsg)
        |
        |    for port in self.inDataPortTupleVector:
        |        infrastructureQueue = port[0]
        |        if not(len(infrastructureQueue) == 0):
        |            msg = infrastructureQueue[0]
        |            self.enqueue(port[1], msg)
      """
    return method
  }

  def genPyReceiveInputsPeriodic(): ST = {
    val method: ST =
      st"""def receiveInputs(self):
        |    for port in self.inDataPortTupleVector:
        |        infrastructureQueue = port[0]
        |        if not(len(infrastructureQueue) == 0):
        |            msg = infrastructureQueue[0]
        |            self.enqueue(port[1], msg)
        |
        |    for port in self.inEventPortTupleVector:
        |        infrastructureQueue = port[0]
        |        if not(len(infrastructureQueue) == 0):
        |            msg = infrastructureQueue[0]
        |            infrastructureQueue.pop()
        |            self.enqueue(port[1], msg)
      """
    return method
  }

  def genPyEnqueue(): ST = {
    val method: ST =
      st"""def enqueue(self, queue, val):
          |    if len(queue) >= 1:
          |        queue.pop()
          |    queue.append(val)
        """
    return method
  }

  def genPySendOutputs(): ST = {
    val method: ST =
      st"""def sendOutputs(self):
          |    for port in self.outPortTupleVector:
          |        applicationQueue = port[0]
          |        if len(applicationQueue) != 0:
          |            msg = applicationQueue[0]
          |            applicationQueue.pop()
          |            self.enqueue(port[1], msg)
          |
          |    for port in self.outPortTupleVector:
          |        infrastructureQueue = port[1]
          |        if len(infrastructureQueue) != 0:
          |            msg = infrastructureQueue[0]
          |            infrastructureQueue.pop()
          |            (port[2])(msg)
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
    var strictPutMsgMethods: ISZ[ST] = IS()
    var strictSubscriptionMessageAcceptorMethods: ISZ[ST] = IS()
    var subscriptionHandlerMethods: ISZ[ST] = IS()

    var inMsgVars: ISZ[ST] = IS()
    var outMsgVars: ISZ[ST] = IS()

    // Infrastructure-realized ports (an out rosout) get no data-plane code, as in C++
    val ports: ISZ[AadlPort] = Generator.generatedPorts(component)

    var hasInPorts = F
    for (p <- ports) {
      val portDatatype: String = genPortDatatype(p, interfacesPackageName, datatypeMap, reporter)
      if (strictAADLMode) {
        if (p.direction == Direction.In) {
          if (p.isInstanceOf[AadlDataPort]) {
            dataPortInitializers = dataPortInitializers :+ genPyDataPortInitializerStrict(p, nodeName, portDatatype)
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

          if (isSporadic(component) && !p.isInstanceOf[AadlDataPort]) {
            strictSubscriptionMessageAcceptorMethods = strictSubscriptionMessageAcceptorMethods :+ genPyThread(p, portDatatype)
          }

          strictSubscriptionMessageAcceptorMethods = strictSubscriptionMessageAcceptorMethods :+ genPyMessageAcceptor(p, isSporadic(component), portDatatype)

          inMsgVars = inMsgVars :+ genPyInfrastructureInQueue(p)
          inMsgVars = inMsgVars :+ genPyApplicationInQueue(p)

          if (!isSporadic(component) || p.isInstanceOf[AadlDataPort]) {
            inPortNames = inPortNames :+ p.identifier
            subscriptionMessageGetters = subscriptionMessageGetters :+ genPyGetApplicationInValue(p, portDatatype)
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
          }

          if (invertTopicBinding) {
            if (connectionMap.get(p.path).nonEmpty) {
              val outputPorts = connectionMap.get(p.path).get
              val outputPortNames = getPortNames(outputPorts)
              subscribers = subscribers :+ genPyTopicSubscription(p, portDatatype, outputPortNames)
            }
            else {
              // In ports with no connections should still subscribe to a topic
              subscribers = subscribers :+
                genPyTopicSubscription(p, portDatatype, getPortNames(IS(p.path.toISZ)))
            }
          }
          else {
            subscribers = subscribers :+
              genPyTopicSubscription(p, portDatatype, getPortNames(IS(p.path.toISZ)))
          }
          // Specifically for event ports, not eventdata ports (no data to be handled)
          if (isEventPort(portDatatype)) {
            eventPortHandlers = eventPortHandlers :+ genPyEventPortHandler(p, portDatatype)
          }
          if (!isSporadic(component) || p.isInstanceOf[AadlDataPort]) {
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

    val typeIncludes: ISZ[String] = genPortTypeImports(ports, interfacesPackageName, datatypeMap, reporter)
    var stdIncludes: ST =
      st"""from collections import deque"""

    if (!isSporadic(component)) {
      stdIncludes =
        st"""${stdIncludes}
            |from rclpy.clock import Clock, ClockType"""
    }

    if (strictAADLMode) {
      stdIncludes =
        st"""${stdIncludes}
            |from typing import Union
            |import threading"""
    }

    // The base never imports its user module: the handlers it dispatches to are methods the user
    // subclass overrides, reached through self, and importing the subclass's module from the base
    // would make the two modules import each other.

    var fileBody =
      st"""#!/usr/bin/env python3
        |import rclpy
        |from rclpy.node import Node
        |${(stdIncludes, "\n")}
        |from rclpy.callback_groups import ${callback_group_type}
        |${(typeIncludes, "\n")}
        |
        |${CommentTemplate.doNotEditComment_hash}
        |
        |class ${nodeName}(Node):
        |    def __init__(self):
        |        super().__init__(${genPyNodeCtorArgs(component)})
        |
        |        ${genPyCallbackGroupVar()}
      """

    if (strictAADLMode) {
      fileBody =
        st"""${fileBody}
            |        self.lock_ = threading.Lock()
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
              |        ${genPyInEventPortTupleVector(inPortNames)}"""
      }

      fileBody =
        st"""${fileBody}
           |        # Used by sendOutputs
           |        ${genPyOutPortTupleVector(outPortNames)}"""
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
            |    #=================================================
            |    #  C o m m u n i c a t i o n
            |    #=================================================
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
           |    #=================================================
           |    #  C o m p u t e    E n t r y    P o i n t
           |    #=================================================
           |    ${(subscriptionHandlerMethods, "\n")}
         """
    }

    if (strictAADLMode) {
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
    }

    val filePath: ISZ[String] = IS("src", packageName, packageName, "base_code", fileName)

    return (filePath, fileBody, T, IS())
  }

  def genPySubscriptionHandlerSporadicStrict(inPort: AadlPort, portType: String): ST = {
    val handlerName = inPort.identifier

    var subscriptionHandlerHeader: ST = st""
    if (isEventPort(portType)) {
      subscriptionHandlerHeader =
        st"""def handle_${handlerName}(self):
            |    # Handle ${handlerName} event
            |    self.get_logger().info("Received ${handlerName}")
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
            |    self.get_logger().info("Received ${handlerName}")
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
              |self.get_logger().info(f"Received ${inDataPort.identifier}: {self.message_to_string(${pyLocalName(inDataPort.identifier)})}")
            """
      }
    }

    var subscriptionHandlerHeader: ST = st""
    if (isEventPort(portType)) {
      subscriptionHandlerHeader = st"""def handle_${handlerName}(self):
                                      |    # Handle ${handlerName} event
                                      |    self.get_logger().info("Received ${handlerName}")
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

  def genPyTimeTriggeredMethod(inDataPorts: ISZ[AadlPort], examplePublishers: ISZ[ST],
                               strictAADLMode: B): ST = {
    var exampleUsage: ST = st""
    if (inDataPorts.size > 0) {
      exampleUsage = st"# Example receiving messages on data ports"
      for (inDataPort <- inDataPorts) {

        if (strictAADLMode) {
          exampleUsage =
            st"""${exampleUsage}
                |${pyLocalName(inDataPort.identifier)} = self.get_${inDataPort.identifier}()
                |self.get_logger().info(f"Received ${inDataPort.identifier}: {self.message_to_string(${pyLocalName(inDataPort.identifier)})}")
              """
        }
        else {
          exampleUsage =
            st"""${exampleUsage}
                |${pyLocalName(inDataPort.identifier)} = self.get_${inDataPort.identifier}()
                |self.get_logger().info(f"Received ${inDataPort.identifier}: {self.message_to_string(${pyLocalName(inDataPort.identifier)})}")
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

    if (examplePublishers.nonEmpty) {
      timeTriggered =
        st"""${timeTriggered}
            |    # Example publishing messages
            |    ${(examplePublishers, "\n")}"""
    }

    // a comment alone is not a Python function body
    if (inDataPorts.isEmpty && examplePublishers.isEmpty) {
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

    val ports: ISZ[AadlPort] = Generator.generatedPorts(component)

    for (p <- ports) {
      if (p.direction == Direction.Out) {
        examplePublishers = examplePublishers :+ genPyExamplePublisher(p, interfacesPackageName, datatypeMap, reporter)
      }
      else if (p.direction == Direction.In && p.isInstanceOf[AadlDataPort]) {
        inDataPorts = inDataPorts :+ p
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
      subscriptionHandlers = subscriptionHandlers :+ genPyTimeTriggeredMethod(inDataPorts, examplePublishers, strictAADLMode)
    }

    val inDataPortInitializers: ISZ[ST] = genPyUserDataPortInitializers(inDataPorts, interfacesPackageName, datatypeMap, reporter)

    val typeIncludes: ISZ[String] = genPortTypeImports(ports, interfacesPackageName, datatypeMap, reporter)

    var includeFiles: ST =
      st"""#!/usr/bin/env python3
          |import rclpy
          |from rclpy.node import Node
          |from rosidl_runtime_py.convert import message_to_yaml
          |from ${packageName}.base_code.${nodeName}_base_src import ${nodeName}_base"""

    if (typeIncludes.size != 0) {
      includeFiles =
        st"""${includeFiles}
            |${(typeIncludes, "\n")}"""
    }

    if (hasConverterFiles) {
      includeFiles =
        st"""${includeFiles}
          |from ${packageName}.base_code.enum_converter import *"""
    }

    var fileBody =
      st"""${includeFiles}
          |
          |${CommentTemplate.safeToEditComment_hash}
          |
          |class ${nodeName}(${nodeName}_base):
          |    def __init__(self):
          |        super().__init__()
          |        # invoke initialize entry point
          |        self.initialize()
          |
          |        self.get_logger().info("${nodeName} infrastructure set up")
          |
          |#=================================================
          |#  I n i t i a l i z e    E n t r y    P o i n t
          |#=================================================
          |    def initialize(self):
          |        self.get_logger().info("Initialize Entry Point invoked")
          |
          |        # Initialize the node
          |
          |        # Initialize the node's incoming data port values here
        """

    if (inDataPortInitializers.size != 0) {
      fileBody =
        st"""${fileBody}
          |        # Initialize the node's incoming data port values here
          |        ${(inDataPortInitializers, "\n")}"""
    }

    fileBody =
      st"""${fileBody}
         |
         |#=================================================
         |#  C o m p u t e    E n t r y    P o i n t
         |#=================================================
         |    ${genPyMessageToString()}
         |    ${(subscriptionHandlers, "\n")}
       """

    val filePath: ISZ[String] = IS("src", packageName, packageName, "user_code", fileName)

    return (filePath, fileBody, F, IS())
  }

  def genPyNodeRunnerName(compNameS: String): String = {
    // create runner file name
    val nodeNameT: String = s"${compNameS}${py_node_runner_name_suffix}"
    return nodeNameT
  }

  def genPyNodeRunnerFile(packageName: String, component: AadlThread): (ISZ[String], ST, B, ISZ[Marker]) = {
    val nodeName = genNodeName(component)
    val fileName = genPyNodeRunnerName(nodeName)

    val fileBody =
      st"""#!/usr/bin/env python3
          |import rclpy
          |from rclpy.node import Node
          |from rclpy.executors import MultiThreadedExecutor
          |from ${packageName}.user_code.${nodeName}_src import ${nodeName}
          |
          |${CommentTemplate.doNotEditComment_hash}
          |
          |def main(args=None):
          |    rclpy.init(args=args)
          |    node = ${nodeName}()
          |    executor = MultiThreadedExecutor()
          |    executor.add_node(node)
          |    executor.spin()
          |    rclpy.shutdown()
          |
          |if __name__ == "__main__":
          |    main()
        """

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
        py_files :+ genPyNodeRunnerFile(top_level_package_nameT, comp)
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
              |    return "${enumName} ${value}""""

      branches = branches :+
        st"""if isinstance(value, ${pyName}):
            |    match value.${field}:
            |        ${(cases, "\n")}
            |        case _:
            |            return "Unknown value for ${enumName}""""
    }

    return (
      st"""def enumToString(value):
          |    ${(branches, "\n")}
          |    raise TypeError(f"enumToString: {type(value).__name__} is not an enum message")""")
  }

  def genPyEnumConverterFile(packageName: String, enumTypes: ISZ[(String, AadlType, PyMsgType)]): (ISZ[String], ST, B, ISZ[Marker]) = {
    val includes: ISZ[String] = for (enum <- enumTypes) yield enum._3.importDecl

    val fileBody =
      st"""#!/usr/bin/env python3
          |${(includes, "\n")}
          |
          |${CommentTemplate.doNotEditComment_hash}
          |
          |
          |${genPyEnumConverter(enumTypes)}
          |"""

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
