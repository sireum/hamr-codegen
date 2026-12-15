// #Sireum

package org.sireum.hamr.codegen.arsit.nix

import org.sireum._
import org.sireum.hamr.codegen.arsit.Util.nameProvider
import org.sireum.hamr.codegen.arsit._
import org.sireum.hamr.codegen.arsit.templates.{ArchitectureTemplate, CMakeTemplate, SeL4NixTemplate, TranspilerTemplate}
import org.sireum.hamr.codegen.arsit.util.{ArsitOptions, ArsitPlatform}
import org.sireum.hamr.codegen.common.CommonUtil.Store
import org.sireum.hamr.codegen.common.containers.{Resource, SireumSlangTranspilersCOption}
import org.sireum.hamr.codegen.common.properties.PropertyUtil
import org.sireum.hamr.codegen.common.symbols._
import org.sireum.hamr.codegen.common.templates.StackFrameTemplate
import org.sireum.hamr.codegen.common.types.{AadlTypes, TypeUtil}
import org.sireum.hamr.codegen.common.util.NameUtil.NameProvider
import org.sireum.hamr.codegen.common.util.ResourceUtil
import org.sireum.hamr.codegen.common.{CommonUtil, StringUtil}

@record class SeL4NixGen extends NixGen {

  var resources: ISZ[Resource] = ISZ()

  var transpilerOptions: ISZ[SireumSlangTranspilersCOption] = ISZ()

  @pure def useArm(symbolTable: SymbolTable): B = {
    return ops.ISZOps(symbolTable.getProcesses()).exists(p => p.toVirtualMachine(symbolTable))
  }

  def generate(root: AadlSystem, dirs: ProjectDirectories, arsitOptions: ArsitOptions, aadlTypes: AadlTypes, symbolTable: SymbolTable, store: Store, previousPhase: Result): (ArsitResult, Store) = {
    assert(arsitOptions.platform == ArsitPlatform.SeL4)

    gen(arsitOptions.packageName, dirs, arsitOptions, aadlTypes, symbolTable, store)

    return (ArsitResult(
      resources = previousPhase.resources() ++ resources ++ transpilerOptions.asInstanceOf[ISZ[Resource]],
      maxPort = previousPhase.maxPort,
      maxComponent = previousPhase.maxComponent,
      maxConnection = previousPhase.maxConnection), store)
  }

  def addExeResource(outDir: String, path: ISZ[String], content: ST, overwrite: B): Unit = {
    resources = resources :+ ResourceUtil.createExeResource(Util.pathAppend(outDir, path), content, overwrite)
  }

  def addResource(outDir: String, path: ISZ[String], content: ST, overwrite: B): Unit = {
    resources = resources :+ ResourceUtil.createResource(Util.pathAppend(outDir, path), content, overwrite)
  }

  def gen(basePackage: String, dirs: ProjectDirectories, arsitOptions: ArsitOptions, aadlTypes: AadlTypes, symbolTable: SymbolTable, store: Store): Unit = {

    val extC = Os.path(dirs.cExt_c_Dir) / NixGen.EXT_C
    val extH = Os.path(dirs.cExt_c_Dir) / NixGen.EXT_H

    var ext_h_entries: ISZ[ST] = ISZ()
    var ext_c_entries: ISZ[ST] = ISZ()

    val components: ISZ[AadlThreadOrDevice] = symbolTable.componentMap.values.filter(p =>
      p.isInstanceOf[AadlThread] || (p.isInstanceOf[AadlDevice] && arsitOptions.devicesAsThreads))
      .map(m => m.asInstanceOf[AadlThreadOrDevice])

    var transpilerScripts: Map[String, (ST, SireumSlangTranspilersCOption)] = Map.empty

    val typeTouches = NixGen.genTypeTouches(aadlTypes, store)

    for (component <- components) {

      val names = nameProvider(component.component, basePackage)

      val ports: ISZ[Port] = Util.getPorts(component, aadlTypes, basePackage, z"0")

      val instanceSingletonName: String = names.componentSingletonType

      val globals: ST = genGlobals(ports, names)

      val receiveInput: ST = genReceiveInput(ports, names)

      val putValue: ST = genPutValue(ports, names.identifier)

      val getValue: ST = genGetValue(ports, names.identifier)

      val sendOutput: ST = genSendOutput(ports, names)

      val periodNs: Z = Util.getPeriodNs(component)

      val dispatchProtocol: Dispatch_Protocol.Type = component.dispatchProtocol
      val dispatchStatus = genDispatchStatus(names, ports, dispatchProtocol)

      val _ports = ports.map((p: Port) => ArchitectureTemplate.genPort(p))
      val _portArgs = ports.map((p: Port) => st"${p.name} = ${p.name}")

      val bridge = ArchitectureTemplate.bridge(
        names.bridgeIdentifier,
        names.instanceName,
        names.bridgeTypeName,
        z"0",
        ArchitectureTemplate.dispatchProtocol(dispatchProtocol, periodNs),
        Util.getDispatchTriggers(component.component),
        _ports,
        _portArgs)

      val transpilerToucher = SeL4NixTemplate.transpilerToucher(basePackage)
      val transpilerToucherMethodCall = SeL4NixTemplate.callTranspilerToucher()

      addResource(
        dirs.componentDir,
        ISZ(basePackage, s"${SeL4NixTemplate.TRANSPILER_TOUCHER_OBJECT_NAME}.scala"),
        transpilerToucher,
        F) // DON'T overwrite as user's will add contents to this file

      val apiTouches = SeL4NixTemplate.apiTouches(names, ports)
      val touchMethod = SeL4NixTemplate.genTouchMethod(typeTouches, apiTouches, ISZ())

      val app = SeL4NixTemplate.app(
        basePackage,
        instanceSingletonName,
        ISZ(s"import ${names.basePackage}._", s"import ${names.packageName}.${names.sel4SlangExtensionName}"),
        names.seL4AppName,
        bridge,
        names.bridgeIdentifier,
        dispatchStatus,
        globals,
        receiveInput,
        getValue,
        putValue,
        sendOutput,
        touchMethod)

      addResource(
        dirs.seL4NixDir,
        ISZ(basePackage, instanceSingletonName, s"${names.seL4AppName}.scala"),
        app,
        T)

      { // extension objects

        val slangExtensionObject: ST = genSlangSel4ExtensionObject(ports, names)

        addResource(
          dirs.seL4NixDir,
          ISZ(names.packagePath, s"${names.sel4SlangExtensionName}.scala"),
          slangExtensionObject,
          T)

        val slangExtensionObjectStub: ST = genSlangSel4ExtensionObjectStub(ports, names)

        addResource(
          dirs.seL4NixDir,
          ISZ(names.packagePath, s"${names.sel4SlangExtensionStubName}.scala"),
          slangExtensionObjectStub,
          T)
      }

      val cOutputDir: Os.Path = dirs.cOutputPlatformDir / instanceSingletonName

      val (paths, extResources) = genExtensionFiles(component, names, ports, dirs, arsitOptions, aadlTypes, symbolTable)
      resources = resources ++ extResources

      val transpilerExtensions: ISZ[Os.Path] = (extC +: (extH +: paths)) ++ genSel4Adapters(names, dirs)

      val stackSizeInBytes: Z = PropertyUtil.getStackSizeInBytes(component.component) match {
        case Some(size) => size
        case _ => TranspilerTemplate.defaultStackSizeInBytes
      }

      val settingsFilename = s"${dirs.slangBinDir}/${CMakeTemplate.cmake_settingsFilename(instanceSingletonName)}"
      addResource(settingsFilename, ISZ(), CMakeTemplate.cmake_sel4_settings_cmake(instanceSingletonName), F)

      // prefix with '+' to indicate settings should come after library definitions
      val plusSettingsFilename = s"+${settingsFilename}"

      val trans = genTranspiler(
        basePackage = basePackage,
        appName = names.seL4AppName,
        names = names,
        maxArraySize = arsitOptions.maxArraySize,
        maxStackSizeInBytes = stackSizeInBytes,
        numComponentInPorts = ports.filter(p => CommonUtil.isInPort(p.feature)).size,
        numComponentOutPorts = ports.filter(p => CommonUtil.isOutPort(p.feature)).size,
        cOutputDir = cOutputDir,
        cExtensions = transpilerExtensions,
        cmakeIncludes = ISZ(plusSettingsFilename),

        dirs = dirs,
        arsitOptions = arsitOptions,
        aadlTypes = aadlTypes,
        symbolTable = symbolTable
      )

      transpilerScripts = transpilerScripts + (instanceSingletonName ~> trans)
    }

    {
      val (_ext_h_entries, _ext_c_entries) = genExtensionEntries(basePackage, components, aadlTypes, symbolTable)
      ext_h_entries = ext_h_entries ++ _ext_h_entries
      ext_c_entries = ext_c_entries ++ _ext_c_entries

      val unique_ext_c_entries: ISZ[ST] = (Set.empty[String] ++ ext_c_entries.map((s: ST) => s.render)).elements.map((s: String) => st"${s}")
      val unique_ext_h_entries: ISZ[ST] = (Set.empty[String] ++ ext_h_entries.map((s: ST) => s.render)).elements.map((s: String) => st"${s}")

      addResource(extC.up.value, ISZ(extC.name), SeL4NixTemplate.ext_c(unique_ext_c_entries), F)
      addResource(extH.up.value, ISZ(extH.name), SeL4NixTemplate.ext_h(unique_ext_h_entries), F)
    }

    { // Slang Type Library

      val id = "SlangTypeLibrary"
      val cOutputDir: Os.Path = dirs.cOutputPlatformDir / id

      val typeApp = SeL4NixTemplate.typeApp(basePackage, id, id, typeTouches)

      addResource(dirs.seL4NixDir,
        ISZ(basePackage, id, s"${id}.scala"),
        typeApp,
        T
      )

      var customSequenceSizes: ISZ[String] = ISZ()
      if (aadlTypes.rawConnections) {
        // TODO is this necessary?
        val maxBitSize: Z = TypeUtil.getMaxBitsSize(symbolTable) match {
          case Some((z, _)) => z
          case _ =>
            // model must only contain event ports (i.e. no data ports)
            1
        }
        customSequenceSizes = customSequenceSizes :+ s"IS[Z,B]=${maxBitSize}"
      }


      val settingsFilename = s"${dirs.slangBinDir}/${CMakeTemplate.cmake_settingsFilename(id)}"
      addResource(settingsFilename, ISZ(), CMakeTemplate.cmake_sel4_settings_cmake(id), F)

      // prefix with '+' to indicate settings should come after library definitions
      val plusSettingsFilename = s"+${settingsFilename}"

      val transForSlangTypeLibrary = genTranspilerBase(
        basePackage = basePackage,
        instanceName = id,
        appName = id,

        // include the bridge and component directories in case a datatype's invariant makes a
        // call to a gumbo function.  The functions will be in the 'component' source directory
        // and those will require the 'bridge' source directory be available so that Tipe can
        // resolve things like 'api' references
        sourcePaths = ISZ(dirs.bridgeDir, dirs.componentDir),

        cOutputDir = cOutputDir,

        maxArraySize = 1,

        customSequenceSizes = customSequenceSizes,
        customConstants = ISZ(),
        maxStackSizeInBytes = TranspilerTemplate.defaultStackSizeInBytes,

        extensions = ISZ(),
        excludes = ISZ(),

        cmakeIncludes = ISZ(plusSettingsFilename),

        dirs = dirs,
        arsitOptions = arsitOptions
      )

      transpilerScripts = transpilerScripts + (id ~> transForSlangTypeLibrary)

    } // end slang type library

    val scripts: ISZ[(String, ST)] = transpilerScripts.entries.map((m: (String, (ST, SireumSlangTranspilersCOption))) => (m._1, m._2._1))
    transpilerOptions = transpilerOptions ++ transpilerScripts.values.map((m: (ST, SireumSlangTranspilersCOption)) => m._2)

    val slashTranspileScript = TranspilerTemplate.transpilerSel4Preamble(scripts.map(m => (m._1, m._2)))
    resources = resources :+ ResourceUtil.createExeCrlfResource(Util.pathAppend(dirs.slangBinDir, ISZ("transpile-sel4.cmd")), slashTranspileScript, T)
  }

  def genGlobals(ports: ISZ[Port],
                 names: NameProvider): ST = {
    val _ports: ISZ[ST] = ports.map(p => {
      val portComment = SeL4NixTemplate.portComment(p.name, p.feature.direction.string, p.feature.category.string, p.getPortTypeNames.qualifiedTypeName)
      SeL4NixTemplate.portVariable(names.bridgeIdentifier, p.sel4PortVarable, p.name, p.nameId, portComment)
    })
    return st"${(_ports, "\n\n")}"
  }

  def genDispatchStatus(names: NameProvider,
                        ports: ISZ[Port],
                        value: Dispatch_Protocol.Type): ST = {
    val body: ST = value match {
      case Dispatch_Protocol.Periodic => st"return TimeTriggered()"
      case Dispatch_Protocol.Hybrid => halt("Infeasible: CodeGen rejects Hybrid threads on this platform")
      case Dispatch_Protocol.Sporadic => {
        val inEventPorts = ports.filter(p => CommonUtil.isInFeature(p.feature) && CommonUtil.isEventPort(p.feature))
        val checks: ISZ[ST] = inEventPorts.map(p => {
          val extObj_isEmptyMethodName = s"${names.sel4SlangExtensionName}.${genExtensionMethodName(p, "IsEmpty")}"
          st"""if(!${extObj_isEmptyMethodName}()) {
              |  portIds = portIds :+ ${p.nameId}
              |}"""
        })
        st"""var portIds: ISZ[Art.PortId] = IS()
            |${(checks, "\n")}
            |return EventTriggered(portIds)"""
      }
    }

    return SeL4NixTemplate.dispatchStatus(body)
  }

  def genReceiveInput(ports: ISZ[Port],
                      names: NameProvider): ST = {
    val inPorts: ISZ[Port] = ports.filter(p => CommonUtil.isInFeature(p.feature))
    val entries: ISZ[ST] = inPorts.map(p =>
      st"${p.sel4PortVarable} = ${names.sel4SlangExtensionName}.${genExtensionMethodName(p, "Receive")}()")

    return SeL4NixTemplate.receiveInput(st"${(entries, "\n\n")}")
  }

  def genPutValue(ports: ISZ[Port],
                  instanceName: String): ST = {
    val outPorts: ISZ[Port] = ports.filter(p => CommonUtil.isOutFeature(p.feature))

    val options: ISZ[(ST, ST)] = outPorts.map(p => {
      val test: ST = st"portId == ${p.nameId}"
      val assign: ST = st"${p.sel4PortVarable} = Some(data)"
      (test, assign)
    })
    val optEls: ST = st"""halt(s"Unexpected: ${instanceName}.putValue called with: $${portId}")"""
    val ifelses = SeL4NixTemplate.ifEsleHelper(options, Some(optEls))

    return SeL4NixTemplate.putValue(ifelses)
  }

  def genGetValue(ports: ISZ[Port],
                  instanceName: String): ST = {
    val inPorts: ISZ[Port] = ports.filter(p => CommonUtil.isInFeature(p.feature))

    val options: ISZ[(ST, ST)] = inPorts.map(p => {
      val test: ST = st"portId == ${p.nameId}"
      val assign: ST = st"return ${p.sel4PortVarable}"
      (test, assign)
    })
    val optEls: ST = st"""halt(s"Unexpected: ${instanceName}.getValue called with: $${portId}")"""
    val ifelses = SeL4NixTemplate.ifEsleHelper(options, Some(optEls))

    return SeL4NixTemplate.getValue(ifelses)
  }

  def genSendOutput(ports: ISZ[Port],
                    names: NameProvider): ST = {
    val outPorts: ISZ[Port] = ports.filter(p => CommonUtil.isOutFeature(p.feature))
    val entries: ISZ[ST] = outPorts.map(p => {
      st"""if(${p.sel4PortVarable}.nonEmpty) {
          |  ${names.sel4SlangExtensionName}.${genExtensionMethodName(p, "Send")}(${p.sel4PortVarable}.get)
          |  ${p.sel4PortVarable} = noData
          |}"""
    })
    return SeL4NixTemplate.sendOutput(st"${(entries, "\n\n")}")
  }

  def genExtensionMethodName(p: Port, methodName: String): String = {
    return s"${p.name}_${methodName}"
  }

  def genSlangSel4ExtensionObject(ports: ISZ[Port], names: NameProvider): ST = {
    val entries: ISZ[ST] = ports.map(p => {
      if (CommonUtil.isInFeature(p.feature)) {
        st"""// returns T if seL4's ${p.name} port is empty, F otherwise 
            |def ${genExtensionMethodName(p, "IsEmpty")}(): B = $$
            |
            |// returns result of dequeuing seL4's ${p.name} port 
            |def ${genExtensionMethodName(p, "Receive")}(): Option[DataContent] = $$"""
      } else {
        st"""// send payload 'd' to components connected to seL4's ${p.name} port
            |def ${genExtensionMethodName(p, "Send")}(d: DataContent): Unit = $$"""
      }
    })
    return SeL4NixTemplate.extensionObject(names.packageName, names.sel4SlangExtensionName, st"${(entries, "\n\n")}")
  }

  def genSlangSel4ExtensionObjectStub(ports: ISZ[Port], names: NameProvider): ST = {
    val entries: ISZ[ST] = ports.map(p => {
      if (CommonUtil.isInFeature(p.feature)) {
        st"""def ${genExtensionMethodName(p, "IsEmpty")}(): B = halt("stub")
            |
            |def ${genExtensionMethodName(p, "Receive")}(): Option[DataContent] = halt("stub")"""
      } else {
        st"""def ${genExtensionMethodName(p, "Send")}(d: DataContent): Unit = halt("stub")"""
      }
    })
    return SeL4NixTemplate.extensionObjectStub(
      names.packageName, names.sel4SlangExtensionStubName, st"${(entries, "\n\n")}")
  }

  def genTranspilerBase(basePackage: String,
                        instanceName: String,
                        appName: String,
                        sourcePaths: ISZ[String],
                        cOutputDir: Os.Path,

                        maxArraySize: Z,

                        customSequenceSizes: ISZ[String],
                        customConstants: ISZ[String],
                        maxStackSizeInBytes: Z,

                        extensions: ISZ[Os.Path],
                        excludes: ISZ[String],

                        cmakeIncludes: ISZ[String],

                        dirs: ProjectDirectories,
                        arsitOptions: ArsitOptions): (ST, SireumSlangTranspilersCOption) = {
    val packageName = s"${basePackage}/${instanceName}"
    val fqAppName = s"${basePackage}.${instanceName}.${appName}"

    val apps: ISZ[String] = ISZ(fqAppName)
    val forwards: ISZ[String] = ISZ(s"art.ArtNative=${fqAppName}")

    val buildApps = F

    val _sourcePaths = sourcePaths ++ ISZ(
      Util.pathAppend(dirs.mainDir, ISZ("art")),
      Util.pathAppend(dirs.mainDir, ISZ("data")),
      Util.pathAppend(dirs.seL4NixDir, ISZ(packageName)))

    val _extensions: Set[String] = Set.empty[String] ++ (extensions.map((m: Os.Path) => m.value) ++ arsitOptions.auxCodeDirs)

    return TranspilerTemplate.transpiler(
      verbose = F,
      libraryName = instanceName,
      sourcepaths = _sourcePaths,
      outputDir = cOutputDir,
      binDir = dirs.slangBinDir,
      apps = apps,
      forwards = forwards,
      numBits = arsitOptions.bitWidth,
      maxArraySize = maxArraySize,
      maxStringSize = arsitOptions.maxStringSize,
      customArraySizes = customSequenceSizes,
      customConstants = customConstants,
      stackSizeInBytes = maxStackSizeInBytes,
      extensions = _extensions.elements,
      excludes = excludes,
      buildApps = buildApps,
      cmakeIncludes = cmakeIncludes
    )
  }

  def genTranspiler(basePackage: String,
                    appName: String,
                    names: NameProvider,
                    maxArraySize: Z,
                    maxStackSizeInBytes: Z,
                    numComponentInPorts: Z,
                    numComponentOutPorts: Z,
                    cOutputDir: Os.Path,
                    cExtensions: ISZ[Os.Path],
                    cmakeIncludes: ISZ[String],

                    dirs: ProjectDirectories,
                    arsitOptions: ArsitOptions,
                    aadlTypes: AadlTypes,
                    symbolTable: SymbolTable): (ST, SireumSlangTranspilersCOption) = {

    val components = symbolTable.airComponentMap.entries.filter(p =>
      CommonUtil.isThread(p._2) || (CommonUtil.isDevice(p._2) && arsitOptions.devicesAsThreads))

    val sourcePaths: ISZ[String] = ISZ(
      Util.pathAppend(dirs.mainDir, ISZ("bridge")),
      Util.pathAppend(dirs.mainDir, ISZ("component")),
      Util.pathAppend(dirs.seL4NixDir, names.packagePathI))

    val excludes: ISZ[String] = if (arsitOptions.excludeImpl) {
      components.map(c => {
        val componentNames = nameProvider(c._2, basePackage)
        s"${componentNames.packageName}.${componentNames.componentSingletonType}"
      })
    } else {
      ISZ()
    }

    val numComponentPorts: Z = numComponentInPorts + numComponentOutPorts
    val maxPortSeqSize: Z = if (numComponentInPorts > numComponentOutPorts) numComponentInPorts else numComponentOutPorts

    var customSequenceSizes = ISZ[String](
      "MS[Z,Option[art.Bridge]]=1", // bridges are isolated

      s"IS[Z,art.UPort]=$maxPortSeqSize",
      s"IS[Z,art.Art.PortId]=$maxPortSeqSize"
    )

    genBitArraySequenceSizes(aadlTypes, symbolTable) match {
      case Some((z, _)) => customSequenceSizes = customSequenceSizes :+ s"IS[Z,B]=$z"
      case _ =>
    }

    val customConstants: ISZ[String] = ISZ(
      s"art.Art.numComponents=1",
      s"art.Art.numPorts=${numComponentPorts}",
      s"art.Art.numConnections=1"
    )

    return genTranspilerBase(
      basePackage = basePackage,
      instanceName = names.componentSingletonType,
      appName = appName,
      sourcePaths = sourcePaths,
      cOutputDir = cOutputDir,

      maxArraySize = maxArraySize,

      customSequenceSizes = customSequenceSizes,
      customConstants = customConstants,
      maxStackSizeInBytes = maxStackSizeInBytes,

      extensions = cExtensions,
      excludes = excludes,

      cmakeIncludes = cmakeIncludes,

      dirs = dirs,
      arsitOptions = arsitOptions)
  }

  def genSel4Adapters(names: NameProvider, dirs: ProjectDirectories): ISZ[Os.Path] = {

    val root = Os.path(dirs.sel4EtcDir)

    var extensionFiles: ISZ[Os.Path] = ISZ()

    val fileName = names.cEntryPointAdapterName
    val macroName = StringUtil.toUpperCase(s"${fileName}_h")
    val implFile = root / "adapters" / names.componentSingletonType / s"${fileName}.c"
    val headerFile = root / "adapters" / names.componentSingletonType / s"${fileName}.h"

    var implMethods: ISZ[ST] = ISZ()
    var headerMethods: ISZ[ST] = ISZ()

    val methods: ISZ[(String, String)] = ISZ(
      ("initialiseArchitecture", "Unit"),
      ("initialiseEntryPoint", "Unit"),
      ("computeEntryPoint", "Unit"),
      ("entryPoints", "art_Bridge_EntryPoints")
    )

    for (entry <- methods) {
      val methodName = entry._1
      val returnType = entry._2
      val fullyQualifiedMethodName = s"${names.cEntryPointAdapterQualifiedName}_${methodName}"

      val signature = SeL4NixTemplate.methodSignature(fullyQualifiedMethodName, ISZ(), returnType)

      val routeToInstance = s"${names.fqSeL4AppName}_${methodName}"

      val returnOpt: Option[String] = if (returnType == "Unit") None() else Some("return ")

      val declNewStackFrame: ST = StackFrameTemplate.DeclNewStackFrame(T, implFile.name, "", fullyQualifiedMethodName, 0)

      implMethods = implMethods :+
        st"""${signature} {
            |  ${declNewStackFrame};
            |
            |  ${returnOpt}${routeToInstance}(SF_LAST);
            |}"""

      headerMethods = headerMethods :+ st"${signature};"
    }

    val impl = SeL4NixTemplate.cImplFile(fileName, ISZ(), ISZ(), implMethods)
    val header = SeL4NixTemplate.cHeaderFile(macroName, headerMethods)

    addResource(implFile.up.value, ISZ(implFile.name), impl, T)
    addResource(headerFile.up.value, ISZ(headerFile.name), header, T)

    extensionFiles = (extensionFiles :+ headerFile) :+ implFile

    return extensionFiles
  }
}
