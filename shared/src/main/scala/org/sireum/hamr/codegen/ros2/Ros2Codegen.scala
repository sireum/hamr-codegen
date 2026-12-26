// #Sireum

package org.sireum.hamr.codegen.ros2

import org.sireum._
import org.sireum.hamr.codegen.common.CommonUtil
import org.sireum.hamr.codegen.common.CommonUtil.Store
import org.sireum.hamr.codegen.common.containers.{Marker, Resource}
import org.sireum.hamr.codegen.common.plugin.Plugin
import org.sireum.hamr.codegen.common.symbols.{AadlComponent, AadlSystem, AadlThread, GclAnnexClauseInfo, SymbolTable}
import org.sireum.hamr.codegen.common.types.{AadlType, AadlTypes, ArrayType, BaseType, EnumType, RecordType}
import org.sireum.hamr.codegen.common.util.HamrCli.{CodegenNodesCodeLanguage, CodegenOption}
import org.sireum.hamr.codegen.common.util.ResourceUtil
import org.sireum.hamr.ir
import org.sireum.hamr.ir.{Aadl, Component, ConnectionInstance}
import org.sireum.message.Reporter
import org.sireum.ops.ISZOps
import org.sireum.hamr.codegen.ros2.Ros2Codegen.toolName

@datatype class Ros2Results(val resources: ISZ[Resource])

object Ros2Codegen {
  val toolName: String = "Ros2Codegen"
}

@record class Ros2Codegen {

  var resources: ISZ[Resource] = ISZ()
  var threadComponents: ISZ[AadlThread] = ISZ()
  var systemComponents: ISZ[AadlSystem] = ISZ()
  var connectionMap: Map[ISZ[String], ISZ[ISZ[String]]] = Map.empty
  var datatypeMap: Map[AadlType, Ros2Datatype] = Map.empty

  def run(model: Aadl, options: CodegenOption, aadlTypes: AadlTypes, symbolTable: SymbolTable, plugins: ISZ[Plugin], store: Store, reporter: Reporter): (Ros2Results, Store) = {
    assert(model.components.size == 1)

    if (!RosLinter.lint(model, options, aadlTypes, symbolTable, plugins, store, reporter)) {
      return (Ros2Results(ISZ()), store)
    }

    val modelName = getModelName(symbolTable)

    mapConnections(symbolTable.rootSystem, symbolTable, options.invertTopicBinding, reporter)

    // the nodes that get their GUMBO state variables as members: strict C++ (milestone 3, M3-d; lax with
    // milestone 4), so their state variables' types are messages too
    val stateThreads: ISZ[AadlThread] =
      if (options.strictAadlMode && options.ros2NodesLanguage == CodegenNodesCodeLanguage.Cpp)
        for (t <- threadComponents if !RosUtil.isPlatformProvidedComponent(t) && !RosUtil.isMicroRos(t)) yield t
      else ISZ()
    var svs: Map[ISZ[String], ISZ[RosUtil.StateVar]] = Map.empty
    for (t <- stateThreads) {
      val vs = RosUtil.getStateVars(t, symbolTable, aadlTypes)
      if (vs.nonEmpty) {
        svs = svs + t.path ~> vs
      }
    }
    Generator.stateVariables = svs

    if (!mapDatatypes(aadlTypes, symbolTable, stateThreads, reporter)) {
      // the datatypes the remaining checks run against could not be determined
      return (Ros2Results(ISZ()), store)
    }

    // the reserved `rosout` port name must agree with the platform built-in it denotes
    RosUtil.validateRosoutPorts(threadComponents, reporter)
    // Native_Name on a platform-provided node's port, and the remap rules it gives rise to; topic
    // bindings read it, so it is checked before they are resolved
    RosUtil.validatePortNativeNames(threadComponents, reporter)
    RosUtil.validateRosNamespaces(threadComponents, reporter)
    // the interfaces package is built for every node language, so its messages are checked for all
    RosUtil.validateGeneratedMessages(datatypeMap, reporter)

    // topic names are resolved per edge, so this must happen before any node code is generated
    Generator.topicBindings =
      Generator.resolveTopicBindings(threadComponents, connectionMap, options.invertTopicBinding, reporter)

    // the graph the resolved names induce is what ROS actually wires up, so check it before
    // generating against it
    Generator.validateTopicConsistency(threadComponents, connectionMap, options.invertTopicBinding,
                                       datatypeMap, reporter)
    RosUtil.validatePlatformProvidedComponents(threadComponents, reporter)
    if (reporter.hasError) {
      return (Ros2Results(ISZ()), store)
    }

    // A platform-provided component is realized by a stock executable, so it contributes a launch
    // entry and an exec_depend but no code.  It stays in threadComponents, which is what the
    // topic graph and the consistency checks above are computed over.
    val generatedThreads: ISZ[AadlThread] = ISZOps(threadComponents).filter(t => !RosUtil.isPlatformProvidedComponent(t))
    val microRosThreads: ISZ[AadlThread] = ISZOps(generatedThreads).filter(t => RosUtil.isMicroRos(t))
    val ros2Threads: ISZ[AadlThread] = ISZOps(generatedThreads).filter(t => !RosUtil.isMicroRos(t))

    // micro-ROS receive buffers are statically sized from the model, so report what could not be
    // sized -- overflow of an unsized field is silent at runtime
    Generator.validateMicroRosCapacities(microRosThreads, reporter)

    // --strict-aadl-mode does not reach the micro-ROS nodes; say so rather than let a mixed
    // system quietly disagree with the command line
    Generator.reportMicroRosDispatchSemantics(microRosThreads, options.strictAadlMode, options.ros2NodesLanguage, reporter)

    var files: ISZ[(ISZ[String], ST, B, ISZ[Marker])] = IS()
    // the nodes Ros2GumboxC gave a C GUMBOX and property tests (the readme describes them)
    var propertyNodes: ISZ[String] = IS()

    // --ros2-nodes-language selects the language of the generated ROS 2 nodes only.  micro-ROS
    // nodes are C whatever it says, and platform-provided components are stock executables, so
    // neither depends on it (doc/Ros2PythonNodes-design.md, design decision 2).
    if (ros2Threads.nonEmpty) {
      options.ros2NodesLanguage match {
        case CodegenNodesCodeLanguage.Cpp =>
          // the C GUMBOX and property tests of the strict nodes with contracts (milestone 3; not lax: M3-c)
          val gumbox: Ros2GumboxC.Pkg =
            if (options.strictAadlMode)
              Ros2GumboxC.generate(pkgName = Generator.genCppPackageName(modelName), threads = ros2Threads,
                symbolTable = symbolTable, aadlTypes = aadlTypes, datatypeMap = datatypeMap, store = store,
                maxStringSize = options.maxStringSize,
                reporter = reporter)
            else Ros2GumboxC.empty
          propertyNodes = for (n <- gumbox.nodes) yield n.nodeName
          if (!options.strictAadlMode) {
            reportLaxContracts(ros2Threads, symbolTable, reporter)
          }
          files = Generator.genCppNodePkg(modelName = modelName, threadComponents = ros2Threads,
            connectionMap = connectionMap, datatypeMap = datatypeMap, strictAADLMode = options.strictAadlMode,
            invertTopicBinding = options.invertTopicBinding, gumbox = gumbox, reporter = reporter)
        case CodegenNodesCodeLanguage.Python =>
          files = GeneratorPy.genPyNodePkg(modelName, ros2Threads, connectionMap, datatypeMap, options.strictAadlMode,
                                           options.invertTopicBinding, reporter)
      }
    }
    if (microRosThreads.nonEmpty) {
      files = files ++ Generator.genMicroRosNodePkg(modelName, microRosThreads, connectionMap, datatypeMap,
                                                    options.invertTopicBinding, reporter)
    }

    val ros2PkgName: String = Generator.genNodePackageName(modelName, options.ros2NodesLanguage)

    // ros2LaunchLanguage is ignored: both launch formats are emitted for every model.  See
    // Generator.genLaunchPkg.  All threads are passed so platform-provided components get their
    // launch entries and exec_depends.
    files = files ++ Generator.genLaunchPkg(modelName, ros2PkgName, threadComponents, systemComponents, microRosThreads, reporter)

    files = files ++ Generator.genInterfacesPkg(modelName, datatypeMap)

    files = files :+ Generator.genReadme(modelName, options.ros2NodesLanguage, options.strictAadlMode, ros2Threads,
                                         microRosThreads, systemComponents, propertyNodes)
    files = files :+ Generator.genMakefile(modelName, options.ros2NodesLanguage, options.strictAadlMode, ros2Threads,
                                           microRosThreads, systemComponents)

    for (file <- files) {
      var filePath: String = ""
      for (s <- file._1) {
        filePath = s"$filePath$s/"
      }
      filePath = ops.StringOps(filePath).substring(0, filePath.size - 1)

      val absPath: String = options.ros2OutputWorkspaceDir match {
        case Some(p) => s"${p}/$filePath"
        case _ => filePath
      }

      resources = resources :+ ResourceUtil.createResourceWithMarkers(
        path = absPath,
        content = file._2,
        markers = file._4,
        invertMarkers = file._4.nonEmpty,
        overwrite = file._3
      )
    }

    return (Ros2Results(resources), store)
  }

  /** An info message for each lax C++ node with a GUMBO subclause: lax nodes get no C GUMBOX property tests yet
    * (milestone 3 of doc/CppPythonTestingAndMonitoring-design.md, decision M3-c; they come with lax system testing). */
  def reportLaxContracts(threads: ISZ[AadlThread], symbolTable: SymbolTable, reporter: Reporter): Unit = {
    for (t <- threads) {
      var hasGumbo: B = F
      symbolTable.annexClauseInfos.get(t.path) match {
        case Some(infos) =>
          for (info <- infos) {
            info match {
              case _: GclAnnexClauseInfo => hasGumbo = T
              case _ =>
            }
          }
        case _ =>
      }
      if (hasGumbo) {
        reporter.info(t.component.identifier.pos, toolName,
          st"${Generator.genNodeName(t)} is a lax node: its GUMBO contracts get no property tests (only strict C++ nodes do for now)".render)
      }
    }
  }

  // Also adds threads to threadComponents
  def mapConnections(c: AadlComponent, symbolTable: SymbolTable, invertTopicBinding: B, reporter: Reporter): Unit = {
    for(ci <- c.connectionInstances) {
      processConnection(ci, c.component, symbolTable, invertTopicBinding, reporter)
    }

    c match {
      case thread: AadlThread =>
        threadComponents = threadComponents :+ thread
      case system: AadlSystem =>
        systemComponents = systemComponents :+ system
      case _ =>
    }

    for (sc <- c.subComponents) {
      mapConnections(sc, symbolTable, invertTopicBinding, reporter)
    }
  }

  // Checks if a connection is allowed, and if so, processes it
  def processConnection(c: ConnectionInstance, srcComponent: Component, symbolTable: SymbolTable, invertTopicBinding: B,
                        reporter: Reporter): B = {
    val str = s"${CommonUtil.getName(c.name)}  from  ${CommonUtil.getName(srcComponent.identifier)}"

    if (c.src.component == c.dst.component) {
      reporter.info(None(), toolName, s"Skipping: Port connected to itself. $str")
      return F
    }
    if (c.kind != ir.ConnectionKind.Port) {
      reporter.info(None(), toolName, s"Skipping: ${c.kind} connection.  $str")
      return F
    }

    val allowedComponents: ISZ[ir.ComponentCategory.Type] = {
      //if (options.devicesAsThreads) ISZ(ir.ComponentCategory.Device, ir.ComponentCategory.Thread)
      //else ISZ(ir.ComponentCategory.Thread)
      ISZ(ir.ComponentCategory.Thread)
    }

    val catSrc = symbolTable.airComponentMap.get(c.src.component.name).get.category
    val catDest = symbolTable.airComponentMap.get(c.dst.component.name).get.category

    if (!ISZOps(allowedComponents).contains(catSrc) || !ISZOps(allowedComponents).contains(catDest)) {
      reporter.info(None(), toolName, s"Skipping: connection between ${catSrc} to ${catDest}.  $str")
      return F
    }

    val srcName = c.src.feature.get.name
    val dstName = c.dst.feature.get.name

    if (invertTopicBinding) {
      if (connectionMap.contains(dstName) && ISZOps(connectionMap.get(dstName).get).contains(srcName)) {
        reporter.info(None(), toolName, s"Skipping: already handled connection: ${srcName} to ${dstName}")
        return F
      }
    }
    else {
      if (connectionMap.contains(srcName) && ISZOps(connectionMap.get(srcName).get).contains(dstName)) {
        reporter.info(None(), toolName, s"Skipping: already handled connection: ${srcName} to ${dstName}")
        return F
      }
    }

    if (invertTopicBinding) {
      val seq: ISZ[ISZ[String]] =
        if (!connectionMap.contains(dstName)) ISZ(srcName)
        else connectionMap.get(dstName).get :+ srcName

      connectionMap = connectionMap + (dstName ~> seq)
    }
    else {
      val seq: ISZ[ISZ[String]] =
        if (!connectionMap.contains(srcName)) ISZ(dstName)
        else connectionMap.get(srcName).get :+ dstName

      connectionMap = connectionMap + (srcName ~> seq)
    }

    return T
  }

  // Returns F, after reporting an error, when the touched types cannot be determined
  def mapDatatypes(aadlTypes: AadlTypes, symbolTable: SymbolTable, stateThreads: ISZ[AadlThread], reporter: Reporter): B = {
    RosUtil.getTouchedTypes(aadlTypes, symbolTable, stateThreads, reporter) match {
      case Some(touchedTypes) =>
        for (t <- touchedTypes) {
          resolveDatatype(t, reporter)
        }
        return T
      case _ =>
        return F
    }
  }

  // Generates datatype name and msg file content
  def resolveDatatype(t: AadlType, reporter: Reporter): B = {
    // Check if t is in keys of datatypemap
    for (dtype <- datatypeMap.keys) {
      if (dtype.name == t.name) {
        return true
      }
    }

    if (RosUtil.isPlatformProvided(t)) {
      return platformProvidedType(t, reporter)
    }

    t match {
      case _: BaseType => return aadlToRosBaseType(t, reporter)
      case _: EnumType => return aadlToRosEnumType(t)
      case _: ArrayType => return aadlToRosArrayType(t, reporter)
      case _: RecordType => return aadlToRosRecordType(t, reporter)
      case x =>
        reporter.error(None(), toolName, s"Unknown datatype: ${x}")
        return false
    }
  }

  // A platform-provided type's realization already exists on the target platform, so codegen
  // emits no .msg file for it -- the native type flows through the ports/topics instead.  Any
  // fields the model declares are mirrors (specification-level projections) and are ignored here.
  def platformProvidedType(t: AadlType, reporter: Reporter): B = {
    RosUtil.getNativeTypeName(t, reporter) match {
      case Some((nativePackage, nativeName)) =>
        datatypeMap = datatypeMap + (t ~> Ros2Datatype(name = nativeName, content = ISZ(), nativePackageOpt = Some(nativePackage)))
        return true
      case _ => return false
    }
  }

  def aadlToRosBaseType(t: AadlType, reporter: Reporter): B = {
    t.name match {
      case "Base_Types::Boolean" => datatypeMap = datatypeMap + (t ~> Ros2Datatype(name = "Boolean", content = ISZ("bool data"), nativePackageOpt = None()))
      case "Base_Types::Integer" => datatypeMap = datatypeMap + (t ~> Ros2Datatype(name = "Integer64", content = ISZ("int64 data"), nativePackageOpt = None()))
      case "Base_Types::Float" => datatypeMap = datatypeMap + (t ~> Ros2Datatype(name = "Float64", content = ISZ("float64 data"), nativePackageOpt = None()))
      case "Base_Types::Character" => datatypeMap = datatypeMap + (t ~> Ros2Datatype(name = "Character", content = ISZ("char data"), nativePackageOpt = None()))
      case "Base_Types::String" => datatypeMap = datatypeMap + (t ~> Ros2Datatype(name = "String", content = ISZ("string data"), nativePackageOpt = None()))
      case "Base_Types::Integer_8" => datatypeMap = datatypeMap + (t ~> Ros2Datatype(name = "Integer8", content = ISZ("int8 data"), nativePackageOpt = None()))
      case "Base_Types::Integer_16" => datatypeMap = datatypeMap + (t ~> Ros2Datatype(name = "Integer16", content = ISZ("int16 data"), nativePackageOpt = None()))
      case "Base_Types::Integer_32" => datatypeMap = datatypeMap + (t ~> Ros2Datatype(name = "Integer32", content = ISZ("int32 data"), nativePackageOpt = None()))
      case "Base_Types::Integer_64" => datatypeMap = datatypeMap + (t ~> Ros2Datatype(name = "Integer64", content = ISZ("int64 data"), nativePackageOpt = None()))
      case "Base_Types::Unsigned_8" => datatypeMap = datatypeMap + (t ~> Ros2Datatype(name = "Unsigned8", content = ISZ("uint8 data"), nativePackageOpt = None()))
      case "Base_Types::Unsigned_16" => datatypeMap = datatypeMap + (t ~> Ros2Datatype(name = "Unsigned16", content = ISZ("uint16 data"), nativePackageOpt = None()))
      case "Base_Types::Unsigned_32" => datatypeMap = datatypeMap + (t ~> Ros2Datatype(name = "Unsigned32", content = ISZ("uint32 data"), nativePackageOpt = None()))
      case "Base_Types::Unsigned_64" => datatypeMap = datatypeMap + (t ~> Ros2Datatype(name = "Unsigned64", content = ISZ("uint64 data"), nativePackageOpt = None()))
      case "Base_Types::Float_32" => datatypeMap = datatypeMap + (t ~> Ros2Datatype(name = "Float32", content = ISZ("float32 data"), nativePackageOpt = None()))
      case "Base_Types::Float_64" => datatypeMap = datatypeMap + (t ~> Ros2Datatype(name = "Float64", content = ISZ("float64 data"), nativePackageOpt = None()))
      case x =>
        reporter.error(None(), toolName, s"Unknown base type: ${x}")
        return false
    }
    return true
  }

  // Currently, ROS2 does not explicitly support enums.  This code implements a workaround where enum
  // values are assigned to constants, and a uint8 field determines which value is indicated.
  def aadlToRosEnumType(t: AadlType): B = {
    val s: String = formatFieldName(t.name)
    var msg: ISZ[String] = IS(s"uint8 ${s}")

    var i = 0
    for (value <- t.asInstanceOf[EnumType].values)
    {
      msg = msg :+ s"uint8 ${ops.StringOps(s).toUpper}_${ops.StringOps(value).toUpper}=${i}"
      i = i + 1
    }

    datatypeMap = datatypeMap + (t ~> Ros2Datatype(name = getDatatypeName(t.name), content = msg, nativePackageOpt = None()))

    return true
  }

  // Currently, >1D arrays are handled by using a constant int16 array with a series of dimensions to index into
  // a 1D array with a number of elements equal to the product of the dimensions.
  def aadlToRosArrayType(t: AadlType, reporter: Reporter): B = {
    val arr: ArrayType = t.asInstanceOf[ArrayType]
    val s: String = getDatatypeName(t.name)
    var msg: String = ""

    if (!resolveDatatype(arr.baseType, reporter)) {
      reporter.error(None(), toolName, s"Cannot handle array: ${t} due to unhandled type: ${arr.baseType}")
      return false
    }
    val baseType: String = datatypeMap.get(arr.baseType).get.name

    assert (arr.dimensions.nonEmpty)

    if (arr.dimensions.size == 1) {
      if (arr.dimensions(0) == 0) {
        msg = s"${baseType}[] arr"
      } else {
        msg = s"${baseType}[${arr.dimensions(0)}] arr"
      }
    } else {
      var length: Z = 1
      var index: Z = 0
      for (dim <- arr.dimensions) {
        length = length * dim
        msg = s"${msg}int16 DIM_${index} = ${dim}\n"
        index = index + 1
      }
      msg = s"${msg}\n${baseType}[${length}] arr"
    }

    datatypeMap = datatypeMap + (t ~> Ros2Datatype(name = s, content = ISZ(msg), nativePackageOpt = None()))

    return true
  }

  def aadlToRosRecordType(t: AadlType, reporter: Reporter): B = {
    val record: RecordType = t.asInstanceOf[RecordType]
    val s: String = getDatatypeName(t.name)
    var msg: ISZ[String] = IS()

    for (subtype <- record.fields.values)
    {
      if (!resolveDatatype(subtype, reporter)) {
        reporter.error(None(), toolName, s"Cannot handle record: ${t} due to unhandled type: ${subtype}")
        return false
      }
    }
    for (key <- record.fields.keys)
    {
      var datatype = record.fields.get(key).get
      for (dtype <- datatypeMap.keys) {
        if (dtype.name == datatype.name) {
          datatype = dtype
        }
      }

      val ros2Datatype = datatypeMap.get(datatype).get.name
      msg = msg :+ s"${ros2Datatype} ${formatFieldName(key)}"
    }

    datatypeMap = datatypeMap + (t ~> Ros2Datatype(name = s, content = msg, nativePackageOpt = None()))

    return true
  }

  def getDatatypeName(name: String): String = {
    var str = ops.StringOps(name).substring(ops.StringOps(name).lastIndexOf(':') + 1, name.size)
    str = ops.StringOps(ops.StringOps(str).replaceAllLiterally(".", "")).replaceAllLiterally("_", "")

    return str
  }

  // a message field's name from a model field's (or an enum message's from its type's): RosUtil.rosFieldName
  @strictpure def formatFieldName(name: String): String = RosUtil.rosFieldName(name)

  def getModelName(symbolTable: SymbolTable): String = {

    val nname = symbolTable.rootSystem.component.classifier.get.name
    val packageName = conversions.String.toCis(ops.StringOps(ops.StringOps(nname).replaceAllLiterally("::", "^")).split(c => c == '^')(0))

    var cis: ISZ[C] = ISZ[C]() :+ ops.COps(packageName(0)).toLower
    for (i <- 1 until packageName.size) {
      val cand = ops.COps(packageName(i))
      if (cand.toLower != cand.c) {
        if (packageName(i - 1) == '_' ||
          (ops.COps(packageName(i - 1)).toLower != packageName(i - 1))) {
          cis = cis :+ cand.toLower
        } else {
          cis = cis :+ '_' :+ cand.toLower
        }
      } else {
        cis = cis :+ cand.c
      }
    }

    return conversions.String.fromCis(cis)
  }
}
