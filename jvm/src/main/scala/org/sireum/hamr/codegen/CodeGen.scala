// #Sireum
package org.sireum.hamr.codegen

import org.sireum._
import org.sireum.Os.Path
import org.sireum.hamr.codegen.act.util.Util.ACT_INSTRUCTIONS_MESSAGE_KIND
import org.sireum.hamr.codegen.arsit.Util.ARSIT_INSTRUCTIONS_MESSAGE_KIND
import org.sireum.hamr.codegen.common.containers._
import org.sireum.hamr.codegen.common.CommonUtil.Store
import org.sireum.hamr.codegen.common.plugin.{Plugin, PluginUtil}
import org.sireum.hamr.codegen.common.symbols.{AadlThreadOrDevice, SymbolTable}
import org.sireum.hamr.codegen.common.types.AadlTypes
import org.sireum.hamr.codegen.common.util.HamrCli.{CodegenHamrPlatform, CodegenOption}
import org.sireum.hamr.codegen.common.util.ModelUtil.ModelElements
import org.sireum.hamr.codegen.common.util.{CodeGenResults, ExperimentalOptions, ModelUtil}
import org.sireum.hamr.codegen.common.{CommonUtil, DirectoryUtil, StringUtil}
import org.sireum.hamr.codegen.microkit.MicrokitCodegen
import org.sireum.hamr.codegen.microkit.util.{JvmMicrokitUtil, MarkerMigration, MicrokitUtil}
import org.sireum.hamr.ir.Aadl
import org.sireum.message._
import org.sireum.ops.StringOps
import org.sireum.hamr.codegen.ros2.{JvmRos2Gumbox, Ros2Codegen, Ros2GumboxC}

object CodeGen {

  val toolName: String = "HAMR CodeGen"


  @pure def finalizePlugins(model: Aadl,
                            options: CodegenOption,
                            aadlTypes: Option[AadlTypes], symbolTable: Option[SymbolTable],
                            plugins: ISZ[Plugin],
                            codegenResults: CodeGenResults, currentStore: Store,
                            reporter: Reporter): (CodeGenResults, Store) = {
    var localStore = currentStore
    var continue: B = T
    while (continue) {
      var somethingHappened = F
      for (plugin <- plugins if continue) {
        if (plugin.canFinalize(model, aadlTypes, symbolTable, codegenResults, localStore, options, reporter)) {
          localStore = plugin.finalizePlugin(model, aadlTypes, symbolTable, codegenResults, localStore, options, reporter)
          somethingHappened = T
        }
      }
      continue = somethingHappened
    }

    return (codegenResults, localStore)
  }

  def codeGen(model: Aadl,
              shouldWriteOutResources: B,
              options: CodegenOption,
              plugins: ISZ[Plugin],
              store: Store,
              reporter: Reporter,
              transpilerCallback: (SireumSlangTranspilersCOption, Reporter) => Z,
              proyekIveCallback: SireumProyekIveOption => Z,
              sergenCallback: (SireumToolsSergenOption, Reporter) => Z,
              slangCheckCallback: (SireumToolsSlangcheckGeneratorOption, Reporter) => Z): (CodeGenResults, Store) = {

    var localStore = store

    // Before any check, so the requested AIR file exists even when the checks below reject the
    // model -- reproducing such a failure is what the export is for
    // (these early exits print their own messages: no later printMessages call is reached)
    if (!AirOutput.write(model, options, toolName, reporter)) {
      printMessages(reporter.messages, options.verbose, 0, ISZ())
      return (CodeGenResults.empty, localStore)
    }

    if (model.components.size != 1) {
      reporter.error(None(), toolName, s"Expecting exactly one root component but found ${model.components.size}")
      printMessages(reporter.messages, options.verbose, 0, ISZ())
      return (CodeGenResults.empty, localStore)
    }

    var modOptions = options

    if (ExperimentalOptions.enableTestScheduler(modOptions.experimentalOptions)) {
      // the experimental option that preceded --system-testing, still accepted so existing
      // scripts keep working; the plugins only consult systemTesting
      reporter.warn(None(), CommonUtil.optionWarningKind,
        s"Experimental option ${ExperimentalOptions.ENABLE_TEST_SCHEDULER} is deprecated, use --system-testing instead")
      modOptions = modOptions(systemTesting = T)
    }
    if (modOptions.systemTesting && modOptions.platform != CodegenHamrPlatform.Microkit) {
      reporter.warn(None(), CommonUtil.optionWarningKind, "--system-testing applies only to the Microkit platform, so it is ignored")
    }

    val systemRootDirectory: Os.Path = getSystemRoot(model, modOptions.workspaceRootDir)

    def getPath(path: String): Os.Path = {
      /*
      val p = Os.path(path)
      return (
        if (p.isAbs) p // use the abs path the user requested
        else systemRootDirectory / path) // make the user's request relative to the system's root directory
       */
      return Os.path(path)
    }

    val outputDir: Path = getPath(modOptions.outputDir.getOrElse("hamr"))

    val slangOutputDir: Path = getPath(modOptions.slangOutputDir.getOrElse((outputDir / "slang").value))

    val output_shared_C_Directory: Path = getPath(modOptions.slangOutputCDir.getOrElse((outputDir / "c").value))

    val sel4Type: String = if (modOptions.platform == CodegenHamrPlatform.Microkit) "microkit" else "camkes"
    val sel4OutputDir: Path = getPath(modOptions.sel4OutputDir.getOrElse((outputDir / sel4Type).value))

    val output_platform_C_Directory: Path =
      if (modOptions.platform == CodegenHamrPlatform.SeL4) sel4OutputDir / DirectoryUtil.DIR_SLANG_LIBRARIES
      else output_shared_C_Directory

    val rosOutputDir: Path = getPath(modOptions.ros2OutputWorkspaceDir.getOrElse((outputDir / "ros").value))

    val packageName: String = if (modOptions.packageName.nonEmpty) {
      cleanupPackageName(modOptions.packageName.get)
    } else {
      cleanupPackageName("base" )
    }

    modOptions = modOptions(
      packageName = Some(packageName),
      outputDir = Some(outputDir.canon.value),
      slangOutputDir = Some(slangOutputDir.canon.value),
      sel4OutputDir = Some(sel4OutputDir.canon.value),
      ros2OutputWorkspaceDir = Some(rosOutputDir.canon.value))

    val (runArsit, runACT, runMicrokit, runRos2, isTranspilerProject, isSlangProject): (B, B, B, B, B, B) =
      modOptions.platform match {
        case CodegenHamrPlatform.JVM => (T, F, F, F, F, T)

        case CodegenHamrPlatform.Linux => (T, F, F, F, T, T)
        case CodegenHamrPlatform.Cygwin => (T, F, F, F, T, T)
        case CodegenHamrPlatform.MacOS => (T, F, F, F, T, T)

        case CodegenHamrPlatform.SeL4 => (T, T, F, F, T, T)

        case CodegenHamrPlatform.SeL4_Only => (F, T, F, F, F, F)
        case CodegenHamrPlatform.SeL4_TB => (F, T, F, F, F, F)

        case CodegenHamrPlatform.Microkit => (F, F, T, F, F, F)

        case CodegenHamrPlatform.Ros2 => (F, F, F, T, F, F)
    }

    var reporterIndex = z"0"

    if (modOptions.runtimeMonitoring && isTranspilerProject) {
      reporter.error(None(), toolName, "Runtime monitoring support for transpiled projects has not been added yet. Disable runtime-monitoring before transpiling")
      reporterIndex = printMessages(reporter.messages, modOptions.verbose, reporterIndex, ISZ())

      return finalizePlugins(
        model = model, options = modOptions,
        aadlTypes = None(), symbolTable = None(),
        plugins = plugins, codegenResults = CodeGenResults.empty,
        currentStore = localStore, reporter = reporter)
    }

    var arsitResources: ISZ[Resource] = ISZ()

    var wroteOutArsitResources: B = F

    val result: (Option[ModelElements], Store) = ModelUtil.resolve(model, model.components(0).identifier.pos, packageName, modOptions, localStore, reporter)
    localStore = result._2
    reporterIndex = printMessages(reporter.messages, modOptions.verbose, reporterIndex, ISZ())
    if (result._1.isEmpty) {

      return finalizePlugins(
        model = model, options = modOptions,
        aadlTypes = None(), symbolTable = None(),
        plugins = plugins, codegenResults = CodeGenResults.empty, currentStore = localStore, reporter = reporter)
    }

    var rmodel: Aadl = result._1.get.model
    var aadlTypes: AadlTypes = result._1.get.types
    var symbolTable: SymbolTable = result._1.get.symbolTable

    if (!runRos2) {
      // Only the ROS 2 backend supports Hybrid threads (RosLinter checks which of its nodes do).  This
      // is checked here rather than in common's Linter because the SysML frontend runs that linter with
      // default options while type checking, whatever platform the model is for.
      val hybrids: ISZ[AadlThreadOrDevice] = symbolTable.getThreadOrDevices().filter((t: AadlThreadOrDevice) => t.isHybrid())
      for (t <- hybrids) {
        reporter.error(t.component.identifier.pos, toolName,
          s"${t.identifier} has Dispatch_Protocol Hybrid, which is not supported on ${modOptions.platform.name}; only generated ROS 2 C++ nodes support it (doc/HybridDispatch-design.md)")
      }
      if (hybrids.nonEmpty) {
        reporterIndex = printMessages(reporter.messages, modOptions.verbose, reporterIndex, ISZ())
        return finalizePlugins(
          model = model, options = modOptions,
          aadlTypes = Some(aadlTypes), symbolTable = Some(symbolTable),
          plugins = plugins, codegenResults = CodeGenResults.empty, currentStore = localStore, reporter = reporter)
      }
    }

    val modelTransformerPlugins = PluginUtil.getModelTransformerPlugins(plugins)
    var continue = T
    // keep iterating until plugins stop offering to handle things
    while (continue) {
      var somethingHandled = F
      for (plugin <- modelTransformerPlugins if continue) {
        if (plugin.canHandleModelTransform(rmodel, modOptions, aadlTypes, symbolTable, localStore, reporter)) {
          plugin.handleModelTransform(rmodel, modOptions, aadlTypes, symbolTable, localStore, reporter) match {
            case Some((ustore, uaadl, uaadlTypes, usymTable))=>
              localStore = ustore
              rmodel = uaadl
              aadlTypes = uaadlTypes
              symbolTable = usymTable

              somethingHandled = T
            case _ =>
          }

        }
      }
      continue = somethingHandled
    }

    if (modOptions.runtimeMonitoring && symbolTable.getThreads().isEmpty) {
      reporter.error(None(), toolName, "Model must contain threads in order to enable runtime monitoring")

      return finalizePlugins(
        model = model, options = modOptions,
        aadlTypes = Some(aadlTypes), symbolTable = Some(symbolTable),
        plugins = plugins, codegenResults = CodeGenResults.empty, currentStore = localStore, reporter = reporter)
    }

    if (~reporter.hasError && runRos2) {
      // the C GUMBOX runtime and the property tests' support headers, JVM resources (Ros2GumboxC)
      val ros2Store = Ros2GumboxC.putRuntime(localStore, JvmRos2Gumbox.getRuntimeFiles)
      val results = Ros2Codegen().run(rmodel, modOptions, aadlTypes, symbolTable, plugins, ros2Store, reporter)
      localStore = results._2
      if (!reporter.hasError) {
        writeOutResources(results._1.resources, reporter)
      }
      if (!modOptions.parseableMessages) {
        reporterIndex = printMessages(reporter.messages, modOptions.verbose, reporterIndex, ISZ())
      }

      return finalizePlugins(
        model = model, options = modOptions,
        aadlTypes = Some(aadlTypes), symbolTable = Some(symbolTable),
        plugins = plugins,
        codegenResults = CodeGenResults(resources = results._1.resources),
        currentStore = localStore, reporter = reporter)
    }

    if (!reporter.hasError && runMicrokit) {
      reporter.info(None(), toolName, "Generating Microkit artifacts...")
      var microkitStore = MicrokitUtil.putMicrokitVersions(localStore, JvmMicrokitUtil.getMicrokitVersions)
      microkitStore = MicrokitUtil.putCoverageReportFiles(microkitStore, JvmMicrokitUtil.getCoverageReportFiles)
      if (modOptions.sel4AuxCodeSymlink) {
        // symlink mode: each aux root directory is symlinked into aux_code by name, so the
        // aux file map's keys must include the root directory names (includeParentDir = T)
        var links = Map.empty[String, String]
        for (d <- modOptions.sel4AuxCodeDirs) {
          val dir = Os.path(d)
          if (!dir.exists || !dir.isDir) {
            reporter.error(None(), toolName, s"Aux code directory '$d' does not exist so it cannot be symlinked")
          } else if (links.contains(dir.name)) {
            reporter.error(None(), toolName, s"Aux code directories must have unique names when they are symlinked, but '${dir.name}' is used more than once")
          } else {
            links = links + dir.name ~> dir.canon.value
          }
        }
        microkitStore = MicrokitUtil.putAuxCodeLinks(microkitStore, links)
        microkitStore = MicrokitUtil.putAuxCode(microkitStore, getAuxFiles(modOptions.sel4AuxCodeDirs, T, reporter))
      } else {
        microkitStore = MicrokitUtil.putAuxCode(microkitStore, getAuxFiles(modOptions.sel4AuxCodeDirs, F, reporter))
      }
      val results = MicrokitCodegen().run(rmodel, modOptions, aadlTypes, symbolTable, plugins, microkitStore, reporter)
      localStore = results._2
      if (!reporter.hasError) {
        writeOutResources(results._1.resources, reporter)
      }
      if (!modOptions.parseableMessages) {
        reporterIndex = printMessages(reporter.messages, modOptions.verbose, reporterIndex, ISZ())
      }

      val ret = finalizePlugins(
        model = model, options = modOptions,
        aadlTypes = Some(aadlTypes), symbolTable = Some(symbolTable),
        plugins = plugins, codegenResults = results._1,
        currentStore = localStore, reporter = reporter)

      if (!modOptions.parseableMessages) {
        reporterIndex = printMessages(reporter.messages, modOptions.verbose, reporterIndex, ISZ())
      }

      return ret
    }

    if (!reporter.hasError && runArsit) {

      val genBlessEntryPoints = F
      val ipc = arsit.util.IpcMechanism.SharedMemory
      val platform = arsit.util.ArsitPlatform.byName(modOptions.platform.name).get
      val fileSep = StringOps(org.sireum.Os.fileSep).first

      val opt = arsit.util.ArsitOptions(
        slangOutputDir = slangOutputDir,
        packageName = packageName,
        noEmbedArt = modOptions.noEmbedArt,
        bless = genBlessEntryPoints,
        verbose = modOptions.verbose,
        runtimeMonitoring = modOptions.runtimeMonitoring,
        devicesAsThreads = modOptions.devicesAsThreads,
        genSbtMill = modOptions.genSbtMill,
        ipc = ipc,
        auxCodeDirs = modOptions.slangAuxCodeDirs,
        outputSharedCDir = output_shared_C_Directory,
        outputPlatformCDir = output_platform_C_Directory,
        excludeImpl = modOptions.excludeComponentImpl,
        platform = platform,
        bitWidth = modOptions.bitWidth,
        maxStringSize = modOptions.maxStringSize,
        maxArraySize = modOptions.maxArraySize,
        pathSeparator = fileSep,
        experimentalOptions = modOptions.experimentalOptions,

        runSlangCheck = !ExperimentalOptions.disableSlangCheck(modOptions.experimentalOptions)
      )

      reporter.info(None(), toolName, "Generating Slang artifacts...")
      reporterIndex = printMessages(reporter.messages, modOptions.verbose, reporterIndex, ISZ())

      val results = arsit.Arsit.run(rmodel, opt, aadlTypes, symbolTable, plugins, localStore, reporter)
      localStore = results._2

      arsitResources = arsitResources ++ results._1.resources

      reporterIndex = printMessages(reporter.messages, modOptions.verbose, reporterIndex, ISZ(ARSIT_INSTRUCTIONS_MESSAGE_KIND))

      arsitResources = removeDuplicates(arsitResources, reporter)

      val sergenConfigs = Resource.projectSergenConfigs(arsitResources)
      if (!reporter.hasError && isSlangProject && sergenConfigs.nonEmpty &&
        !ExperimentalOptions.disableSergen(modOptions.experimentalOptions) &&
        !modOptions.noEmbedArt // only run sergen and slangcheck when art is embedded
      ) {
        // doesn't matter what 'o.writeOutResources' is, sergen/slangcheck needs the
        // resources to be written out
        if (!wroteOutArsitResources) {
          writeOutResources(arsitResources, reporter)
          wroteOutArsitResources = T
        }

        if (!reporter.hasError) {
          reporter.info(None(), toolName, "Generating serializer/deserializers for data types via sergen ...")
          reporterIndex = printMessages(reporter.messages, modOptions.verbose, reporterIndex, ISZ())

          for (sc <- sergenConfigs if !reporter.hasError) {
            sergenCallback(sc, reporter)
          }
        }
      }

      val slangCheckConfigs = Resource.projectSlangCheckConfigs(arsitResources)
      if (!reporter.hasError && isSlangProject && slangCheckConfigs.nonEmpty &&
        !ExperimentalOptions.disableSlangCheck(modOptions.experimentalOptions) &&
        !modOptions.noEmbedArt // only run sergen and slangcheck when art is embedded
      ) {
        // doesn't matter what 'o.writeOutResources' is, sergen/slangcheck needs the
        // resources to be written out
        if (!wroteOutArsitResources) {
          writeOutResources(arsitResources, reporter)
          wroteOutArsitResources = T
        }

        if (!reporter.hasError) {
          reporter.info(None(), toolName, "Generating SlangCheck artifacts ...")
          reporterIndex = printMessages(reporter.messages, modOptions.verbose, reporterIndex, ISZ())

          for (sc <- slangCheckConfigs if !reporter.hasError) {
            slangCheckCallback(sc, reporter)
          }
        }
      }

      if (!reporter.hasError && !modOptions.noProyekIve && isSlangProject) {
        // doesn't matter what 'o.writeOutResources' is, proyek ive needs the
        // resources to be written out
        if (!wroteOutArsitResources) {
          writeOutResources(arsitResources, reporter)
          wroteOutArsitResources = T
        }

        if (!reporter.hasError) {
          val proyekConfig = SireumProyekIveOption(
            help = "",
            args = ISZ(slangOutputDir.canon.value),
            force = F,
            edition = SireumProyekIveEdition.Community,
            javac = ISZ(),
            scalac = ISZ(),
            ignoreRuntime = F,
            json = None(),
            name = None(),
            outputDirName = Some("out"),
            project = None(),
            slice = ISZ(),
            symlink = F,
            versions = ISZ(),
            cache = None(),
            docs = T,
            sources = T,
            repositories = ISZ()
          )

          reporter.info(None(), toolName, "Generating IVE and Scala Metals project via Proyek ...")
          reporterIndex = printMessages(reporter.messages, modOptions.verbose, reporterIndex, ISZ())

          if (proyekIveCallback(proyekConfig) != 0) {
            reporter.error(None(), toolName, "Proyek did not complete successfully")
          }
        }
      }

      if (!reporter.hasError && modOptions.runTranspiler && isTranspilerProject) {

        // doesn't matter what 'o.writeOutResources' is, transpiler needs the
        // resources to be written out
        if (!wroteOutArsitResources) {
          writeOutResources(arsitResources, reporter)
          wroteOutArsitResources = T
        }

        if (!reporter.hasError) {
          reporter.info(None(), toolName, "Transpiling project ...")
          reporterIndex = printMessages(reporter.messages, modOptions.verbose, reporterIndex, ISZ())

          for (transpilerConfig <- Resource.projectTranspilerConfigs(results._1.resources) if !reporter.hasError) {
            // CTranspiler prints all the messages in the passed in reporter so
            // create a new one for each config
            val transpilerReporter = Reporter.create
            if (transpilerCallback(transpilerConfig, transpilerReporter) != 0) {
              reporter.error(None(), toolName, s"Transpiler did not complete successfully")
            }
          }
        }
      }
    }

    var actResources: ISZ[Resource] = ISZ()

    if (!reporter.hasError && runACT) {

      val platform = org.sireum.hamr.codegen.act.util.ActPlatform.byName(modOptions.platform.name).get
      reporter.info(None(), toolName, "Generating CAmkES artifacts...")

      val actOptions = org.sireum.hamr.codegen.act.util.ActOptions(
        sel4OutputDir = sel4OutputDir.value,
        auxFiles = getAuxFiles(modOptions.sel4AuxCodeDirs, F, reporter),
        workspaceRootDir = modOptions.workspaceRootDir,
        platform = platform,
        hamrBasePackageName = Some(packageName),
        experimentalOptions = modOptions.experimentalOptions
      )

      val results = org.sireum.hamr.codegen.act.Act.run(rmodel, actOptions, aadlTypes, symbolTable, reporter)
      actResources = actResources ++ results.resources

      reporterIndex = printMessages(reporter.messages, modOptions.verbose, reporterIndex, ISZ(ACT_INSTRUCTIONS_MESSAGE_KIND))
    }

    actResources = removeDuplicates(actResources, reporter)

    if (!reporter.hasError && shouldWriteOutResources) {
      if (!wroteOutArsitResources) {
        writeOutResources(arsitResources, reporter)
        wroteOutArsitResources = T
      }
      writeOutResources(actResources, reporter)
    }

    reporterIndex = printMessages(reporter.messages, modOptions.verbose, reporterIndex, ISZ())

    if (!reporter.hasError && shouldWriteOutResources) {
      // always print out any instructional messages
      val instructions = reporter.messages.filter(p =>
        p.kind == ARSIT_INSTRUCTIONS_MESSAGE_KIND || p.kind == ACT_INSTRUCTIONS_MESSAGE_KIND)
      for (i <- instructions) {
        cprintln(F, "")
        cprintln(F, i.text)
      }
    }

    if (reporter.hasError && !modOptions.verbose) { // at least need to print out the error messages
      printMessages(reporter.errors, T, 0, ISZ())
    }

    return finalizePlugins(
      model = model, options = modOptions,
      aadlTypes = Some(aadlTypes), symbolTable = Some(symbolTable),
      plugins = plugins,
      codegenResults = CodeGenResults(resources = arsitResources ++ actResources),
      currentStore = localStore, reporter = reporter)
  }

  def printMessages(reporterMessages: ISZ[Message], verbose: B, messageIndex: Z, kindsToFilterOut: ISZ[String]): Z = {
    var messages = ops.ISZOps(reporterMessages).slice(messageIndex, reporterMessages.size)
    for (key <- kindsToFilterOut) {
      messages = messages.filter(p => p.kind != key)
    }

    var infoWarnings: ISZ[Message] = ISZ()
    var errors: ISZ[Message] = ISZ()
    for (m <- messages) {
      if (m.isError) {
        errors = errors :+ m
      } else {
        infoWarnings = infoWarnings :+ m
      }
    }

    if (verbose) {
      ReporterImpl(infoWarnings).printMessages()
    } else {
      // warnings about the options themselves are shown regardless, see CommonUtil.optionWarningKind
      val optionWarnings = infoWarnings.filter(m => m.kind == CommonUtil.optionWarningKind)
      if (optionWarnings.nonEmpty) {
        ReporterImpl(optionWarnings).printMessages()
      }
    }

    if (errors.nonEmpty) {
      cprintln(T, "")
        cprintln(T, "Errors:")
      ReporterImpl(errors).printMessages()
    }

    return reporterMessages.size
  }

  def toOption(f: Path): Option[String] = {
    return Some(f.value)
  }

  def cleanupPackageName(s: String): String = {
    val o = ops.StringOps(ops.StringOps(ops.StringOps(s).replaceAllChars('-', '_')).replaceAllChars('.', '_'))
    if (o.startsWith("_")) {
      return "base"
    } else {
      return o.s
    }
  }

  def getHeaderFiles(root: Os.Path): ISZ[Os.Path] = {
    assert(root.isDir)

    var ret: ISZ[Os.Path] = ISZ()

    def processDir(dir: Os.Path): Unit = {
      ret = ret ++ dir.list.filter(p => p.ext == "h")

      for (d <- dir.list if d.isDir) {
        processDir(d)
      }
    }

    processDir(root)
    return ret
  }

  def getAuxFiles(directories: ISZ[String], includeParentDir: B, reporter: Reporter): Map[String, String] = {
    var ret: Map[String, String] = Map.empty

    for (rootDir <- directories) {
      val rootDirPath = Os.path(rootDir)
      if (!rootDirPath.exists) {
        reporter.warn(None(), toolName, s"Directory '${rootDirPath}' does not exist")
      }

      def processDir(dir: Os.Path): Unit = {
        for (f <- dir.list.filter(p => p.ext == "c" || p.ext == "h")) {
          // make subdir paths relative to the root dir
          val root: Os.Path = if (includeParentDir) rootDirPath.up else rootDirPath
          val rel = root.relativize(f).value

          ret = ret + (rel ~> f.read)
        }

        for (f <- dir.list if f.isDir) {
          processDir(f)
        }
      }

      if (rootDirPath.isDir) {
        processDir(rootDirPath)
      }
    }

    return ret
  }

  // the sections one side has and the other lacks (see writeOutResources)
  @pure def unmatchedSections(invertMarkers: B,
                              newSections: HashSMap[String, StringUtil.PosMarker],
                              existingSections: HashSMap[String, StringUtil.PosMarker]): ISZ[String] = {
    if (invertMarkers) {
      return for (k <- newSections.keys if !existingSections.contains(k) &&
        !newSections.get(k).get.marker.isInstanceOf[PlaceholderMarker]) yield k
    } else {
      return for (k <- existingSections.keys if !newSections.contains(k)) yield k
    }
  }

  // the expected block markers an existing file lacks (a deleted placeholder is fine)
  @pure def missingSectionMarkers(markers: ISZ[Marker],
                                  existingSections: HashSMap[String, StringUtil.PosMarker]): ISZ[Marker] = {
    return markers.filter((m: Marker) =>
      !m.isInstanceOf[PlaceholderMarker] && !ops.ISZOps(existingSections.keys).contains(m.id))
  }

  def writeOutResources(resources: ISZ[Resource], reporter: Reporter): Unit = {
    // Every generator's output funnels through here, so this is where "codegen emits
    // each resource exactly once" can actually be enforced.  A repeated path is at
    // best redundant I/O and a duplicated entry in the codegen report; at worst it is
    // two generators disagreeing about one file, where whichever writes last silently
    // wins.  Report it rather than let it pass: identical content is a wasted write
    // worth removing at its source, and differing content is a real conflict.
    var seen = HashSMap.empty[String, InternalResource]
    for (r <- resources) {
      r match {
        case i: InternalResource =>
          val key = Os.path(i.dstPath).canon.value
          seen.get(key) match {
            case Some(prev) =>
              // Differing content is an error: no generator overrides another by
              // running later any more.  The one place that did -- GumboMonitorPlugin
              // re-emitting a component's src/lib.rs over CRustComponentPlugin's --
              // now contributes into that file instead (see ComponentContributions'
              // lib* fields), so a path emitted twice with different bytes means two
              // generators genuinely disagree and whichever runs last would win
              // silently.
              if (prev.content.render != i.content.render || prev.overwrite != i.overwrite) {
                reporter.error(None(), toolName,
                  st"""Codegen emitted conflicting content for the same path: $key
                      |Two generators disagree about this file; the last write would win
                      |silently.  If one is meant to override the other, contribute into the
                      |owning generator rather than re-emitting the path.""".render)
              } else {
                reporter.error(None(), toolName,
                  st"""Codegen emitted the same resource more than once: $key
                      |The content is identical, so the output is correct, but the file is written
                      |repeatedly and appears more than once in the codegen report.""".render)
              }
            case _ =>
          }
          seen = seen + key ~> i
        case _ =>
      }
    }

    def render(i: InternalResource): String = {
      val ret: String = {
        val lineSep: String = if (Os.isWin) "\r\n" else "\n" // ST render uses System.lineSep
        val replace: String = if (i.makeCRLF) "\r\n" else "\n"
        if (lineSep == replace)
          i.content.render
        else
          ops.StringOps(i.content.render).replaceAllLiterally(lineSep, replace)
      }
      return ret
    }

    // Plan step 8 (GumboVerusInvariants-design.md O9): move the developer functions out of a GUMBO
    // library crate's lib.rs generated before that step, into the preserved files they now have,
    // before anything is written (MarkerMigration.relocate).  All moves of one library happen or
    // none does; when one can't be made safely, none of the library's affected files is written
    // either (not its lib.rs, not the destinations, which would otherwise get their default stubs,
    // whose `true` would silently replace the developer's realization).
    var blocked: Set[String] = Set.empty
    // the marker files codegen emits, by path, for the preflight below
    var markerFiles: HashSMap[String, IResource] = HashSMap.empty
    for (r <- resources) {
      r match {
        case i: IResource if i.markers.nonEmpty && !i.invertMarkers =>
          markerFiles = markerFiles + Os.path(i.dstPath).canon.value ~> i
        case _ =>
      }
    }
    // why an existing file with `existingText` couldn't take the regions of `i`, as the resource
    // loop below would find (checked before a relocation writes anything; Codex implementation
    // review, P2)
    def regionsBlocker(i: IResource, existingText: String): Option[String] = {
      if (MarkerMigration.retiredBlocks(existingText, i.markers).nonEmpty) {
        return Some("it has regions the model no longer generates")
      }
      val check = Reporter.create
      val existingSections = StringUtil.collectSectionsR(
        uriOpt = None(), content = conversions.String.toCis(existingText), errorKind = toolName, markers = i.markers, reporter = check)
      val newText = render(i)
      val newSections = StringUtil.collectSectionsR(
        uriOpt = None(), content = conversions.String.toCis(newText), errorKind = toolName, markers = i.markers, reporter = check)
      if (check.hasError || unmatchedSections(F, newSections, existingSections).nonEmpty) {
        return Some("its marker regions don't match the generated ones")
      }
      val missing = missingSectionMarkers(i.markers, existingSections)
      if (missing.nonEmpty && MarkerMigration.plainRustSkippable(Os.path(i.dstPath).name, existingText, missing).isEmpty) {
        val mig = MarkerMigration.migrate(fileName = Os.path(i.dstPath).name, existing = existingText, generated = newText,
          markers = i.markers, missing = missing)
        if (mig.textOpt.isEmpty) {
          return Some(st"it lacks regions codegen can't add: ${(mig.reasons, "; ")}".render)
        }
      }
      return None()
    }
    for (r <- resources) {
      r match {
        case rr: RelocateResource =>
          val src = Os.path(rr.srcPath).canon
          if (src.exists && src.isFile && rr.moves.nonEmpty) {
            val crates = src.up.up.up
            val dstExists: ISZ[B] = for (m <- rr.moves) yield Os.path(m.dstPath).exists
            val shown: ISZ[String] = for (m <- rr.moves) yield s"${crates.name}/${crates.relativize(Os.path(m.dstPath).canon).value}"
            val rel0 = MarkerMigration.relocate(source = src.read, moves = rr.moves, libraries = rr.libraries,
              dstExists = dstExists, dstShown = shown)
            // the source after the moves, and the other files that rely on them, must take their new
            // regions too, or the moves would leave a half-updated library behind
            var preflight: ISZ[String] = ISZ()
            if (rel0.errors.isEmpty) {
              val srcText: String = rel0.sourceOpt match {
                case Some(t) => t
                case _ => src.read
              }
              markerFiles.get(src.value) match {
                case Some(i) =>
                  regionsBlocker(i, srcText) match {
                    case Some(why) => preflight = preflight :+ s"${src.name}: $why"
                    case _ =>
                  }
                case _ =>
              }
              for (b <- rr.alsoBlocked) {
                val bp = Os.path(b).canon
                markerFiles.get(bp.value) match {
                  case Some(i) if bp.exists && bp.isFile =>
                    regionsBlocker(i, bp.read) match {
                      case Some(why) => preflight = preflight :+ s"${crates.relativize(bp).value}: $why"
                      case _ =>
                    }
                  case _ =>
                }
              }
            }
            val rel: MarkerMigration.Relocation = if (preflight.isEmpty) rel0 else rel0(errors = preflight)
            if (rel.errors.nonEmpty) {
              blocked = blocked + src.value
              for (m <- rr.moves) {
                blocked = blocked + Os.path(m.dstPath).canon.value
              }
              for (b <- rr.alsoBlocked) {
                blocked = blocked + Os.path(b).canon.value
              }
              reporter.error(None(), toolName,
                st"""Not updating ${src.toUri}, nor the files its developer functions now live in: they must move
                    |there first (plan step 8 of GumboVerusInvariants-design.md), and can't be moved safely:
                    |  ${(rel.errors, "\n  ")}
                    |Move them by hand (each into its file, inside `verus! { .. }`), or fix the above, and rerun codegen.""".render)
            } else {
              for (c <- rel.created) {
                val dst = Os.path(c._1)
                dst.up.mkdirAll()
                dst.writeOver(c._2)
                reporter.info(None(), toolName, s"Wrote: ${dst}")
              }
              rel.sourceOpt match {
                case Some(text) =>
                  src.writeOver(text)
                  val names: ISZ[String] = for (c <- rel.created) yield Os.path(c._1).name
                  reporter.warn(None(), toolName,
                    st"Moved developer functions out of ${src.toUri} into ${(names, ", ")} (plan step 8). Review the change.".render)
                case _ =>
              }
            }
          }
        case _ =>
      }
    }


    for (r <- resources) {
      r match {
        case r: FileResource if blocked.contains(Os.path(r.dstPath).canon.value) =>
          reporter.info(None(), toolName, s"Not writing ${Os.path(r.dstPath).canon}: the developer functions could not be moved (see the error above)")
        case r: FileResource =>
          val _p = Os.path(r.dstPath).canon
          val p = _p.canon

          r match {
            case i: IResource =>
              p.up.mkdirAll()

              assert(!p.exists || p.isFile,
                s"$p ${if (p.exists) "exists " else ""} and it is ${if (!p.isFile) "not " else ""} a file")

              if (!p.exists || (!i.invertMarkers && i.overwrite)) {
                val content = render(i)
                p.writeOver(content)
                reporter.info(None(), toolName, s"Wrote: ${p}")
                if (i.makeExecutable) {
                  p.chmodAll("700")
                  reporter.info(None(), toolName, s"Made ${p} executable")
                }
              } else if (p.exists && i.markers.nonEmpty) {

                val existingText: String = p.read
                // a block of a region the model no longer generates at all (e.g. its last data
                // invariant went away): the collector doesn't know its id, so look for it here
                val retired = MarkerMigration.retiredBlocks(existingText, i.markers)
                if (retired.nonEmpty) {
                  reporter.error(None(), toolName,
                    st"""Not updating ${p.toUri}: the model no longer generates these regions. Delete each block (in
                        |Rust, also its requires/ensures keyword if no clause remains):
                        |  ${(for (rb <- retired) yield st"${rb._1} (lines ${rb._2}-${rb._3})", "\n  ")}""".render)
                } else {

                var existingContent = conversions.String.toCis(existingText)
                val newContent = conversions.String.toCis(render(i))
                val numErrors = reporter.errors.size
                var existingSections = StringUtil.collectSectionsR(
                  uriOpt = Some(p.toUri), content = existingContent, errorKind = toolName, markers = i.markers, reporter = reporter)
                val newSections = StringUtil.collectSectionsR(
                  uriOpt = Some(p.toUri), content = newContent, errorKind = toolName, markers = i.markers, reporter = reporter)
                // A section that one side has and the other lacks can't be carried over: e.g. an
                // existing block whose expected marker is now a placeholder the generated content
                // doesn't hold, or one the collection rejected (reported above).  Don't write then.
                var unmatched: ISZ[String] = unmatchedSections(i.invertMarkers, newSections, existingSections)
                // note we allow the user to delete placeholder markers after they are generated
                var missingMarkers = missingSectionMarkers(i.markers, existingSections)

                // the regions the existing file lacks: none, with a warning, for Verus contract clauses in
                // a plain-Rust file (no Verus verifies it, so they would constrain nothing); else add
                // them where that is certain to be right (MarkerMigration), else the user copies them
                // from a _fixme
                var migrationReason: Option[String] = None()
                var migrationFatal: B = F
                if (reporter.errors.size == numErrors && unmatched.isEmpty && missingMarkers.nonEmpty && !i.invertMarkers) {
                  MarkerMigration.plainRustSkippable(p.name, existingText, missingMarkers) match {
                    case Some(ids) =>
                      reporter.warn(None(), toolName,
                        st"""${p.toUri} is plain Rust (no verus! block, #[verus_verify] or #[verus_spec]), so nothing verifies
                            |it: its Verus contract clauses ${(ids, ", ")} are left out. Port the component to a Verus
                            |template to have them checked.""".render)
                      missingMarkers = ISZ()
                    case _ =>
                  }
                }
                if (reporter.errors.size == numErrors && unmatched.isEmpty && missingMarkers.nonEmpty && !i.invertMarkers) {
                  val mig = MarkerMigration.migrate(
                    fileName = p.name, existing = existingText, generated = conversions.String.fromCis(newContent),
                    markers = i.markers, missing = missingMarkers)
                  mig.textOpt match {
                    case Some(migrated) =>
                      existingContent = conversions.String.toCis(migrated)
                      existingSections = StringUtil.collectSectionsR(
                  uriOpt = Some(p.toUri), content = existingContent, errorKind = toolName, markers = i.markers, reporter = reporter)
                      unmatched = unmatchedSections(i.invertMarkers, newSections, existingSections)
                      missingMarkers = missingSectionMarkers(i.markers, existingSections)
                      reporter.warn(None(), toolName,
                        st"Migrated ${p.toUri}: added ${(mig.notes, ", ")}. Review the change.".render)
                    case _ =>
                      migrationReason = Some(st"${(mig.reasons, "; ")}".render)
                      migrationFatal = mig.fatal
                  }
                }

                if (reporter.errors.size > numErrors || unmatched.nonEmpty) {
                  if (unmatched.nonEmpty) {
                    reporter.error(None(), toolName,
                      st"Not updating ${p.toUri}: the generated and the existing content disagree on the sections ${(unmatched, ", ")}".render)
                  }
                } else if (missingMarkers.nonEmpty && migrationFatal) {
                  reporter.error(None(), toolName,
                    st"Not updating ${p.toUri}: ${migrationReason.get}".render)
                } else if (missingMarkers.nonEmpty) {
                  val fixme = p.up / s"${p.name}_fixme"
                  fixme.writeOver(conversions.String.fromCis(newContent))
                  val why: ST = migrationReason match {
                    case Some(reason) => st"""
                                        |Codegen didn't add them itself: $reason"""
                    case _ => st""
                  }
                  val msg =
                    st"""Existing file did not contain the following markers. Copy the markers/content found in ${fixme.toUri}
                        |to the corresponding locations in ${p.toUri}$why
                        |
                        |  ${(missingMarkers, "\n\n")}"""
                  reporter.error(None(), toolName, msg.render)
                } else {
                  if (i.invertMarkers) {
                    // a placeholder the user deleted keeps the generated line
                    val replacements: ISZ[(Z, Z, String)] = for (newEntry <- newSections.entries if existingSections.contains(newEntry._1)) yield
                      ((newEntry._2.beginOffset, newEntry._2.endOffset, existingSections.get(newEntry._1).get.content))
                    val content: String = StringUtil.replaceSectionsR(newContent, replacements, toolName, reporter)
                    p.writeOver(content)
                  } else {
                    val replacements: ISZ[(Z, Z, String)] = for (oldEntry <- existingSections.entries) yield
                      ((oldEntry._2.beginOffset, oldEntry._2.endOffset, newSections.get(oldEntry._1).get.content))
                    val content: String = StringUtil.replaceSectionsR(existingContent, replacements, toolName, reporter)
                    p.writeOver(content)
                  }

                  reporter.info(None(), toolName, s"Wrote and preserved existing content: ${p}")
                }
                }

              } else {
                reporter.info(None(), toolName, s"File exists, will not overwrite: ${p}")
              }
            case e: EResource =>
              // do NOT use the canonicalized `p` here: when the destination is an existing
              // symlink from a previous run, canon resolves THROUGH it, so the operation
              // would be applied to the link's target instead of the link itself (e.g.
              // destroying a symlinked source directory on regeneration). Canonicalize
              // only the parent and keep the leaf name unresolved
              val dstPath = Os.path(e.dstPath)
              val dst = dstPath.up.canon / dstPath.name
              if (e.symLink) {
                val src = Os.path(e.srcPath)
                if (!src.exists) {
                  reporter.error(None(), toolName, s"Cannot create symlink to non-existent target: ${e.srcPath}")
                } else {
                  dst.up.mkdirAll()
                  if (dst.isSymLink) {
                    // remove the existing link itself (never its target); this also handles
                    // dangling links, which mklink's internal existence check would miss
                    dst.remove()
                  }
                  // mklink relativizes the target against the link's parent directory (and
                  // falls back to copying on Windows when linking is not permitted)
                  dst.mklink(src)
                  reporter.info(None(), toolName, s"Created symlink: ${dst} -> ${e.srcPath}")
                }
              } else {
                Os.path(e.srcPath).copyOverTo(dst)
                reporter.info(None(), toolName, s"Copied: ${e.srcPath} to ${dst}")
              }
          }
        case r: RemoveResource =>
          // Keep the leaf unresolved so removing a symlink removes the link,
          // never the file it points to.
          val dstPath = Os.path(r.dstPath)
          val p = dstPath.up.canon / dstPath.name
          assert(!p.exists || p.isFile || p.isSymLink,
            s"$p ${if (p.exists) "exists " else ""} and it is ${if (!p.isFile) "not " else ""} a file")
          if (p.isFile) {
            val content = p.read
            if (ops.StringOps(content).contains(r.generatedContentMarker)) {
              p.remove()
              reporter.info(None(), toolName, s"Removed obsolete generated file: $p")
            } else {
              reporter.warn(None(), toolName,
                s"Did not remove $p because it does not contain a recognized HAMR-generated content marker")
            }
          }
        case _ =>
      }
    }
  }

  def removeDuplicates(resources: ISZ[Resource], reporter: Reporter): ISZ[Resource] = {
    var m: HashSMap[String, Resource] = HashSMap.empty[String, Resource]
    var others: ISZ[Resource] = ISZ()
    for (r <- resources) {
      r match {
        case r: FileResource =>if (m.contains(r.dstPath)) {
          val entry = m.get(r.dstPath).get

          // sanity checks
          (r, entry) match {
            case ((ei: ExternalResource, ci: ExternalResource)) =>
              if (ei.srcPath != ci.srcPath) {
                reporter.warn(None(), toolName, s"srcPath for ${r.dstPath} not the same for duplicate entries")
              }
              if (ei.symLink != ci.symLink) {
                reporter.warn(None(), toolName, s"symLink flag for ${r.dstPath} not the same for duplicate entries")
              }
            case ((ri: IResource, ci: IResource)) =>
              if (ri.content.render != ci.content.render) {
                reporter.warn(None(), toolName, s"content of ${r.dstPath} not the same for duplicate entries")
              }
              if (ri.overwrite != ci.overwrite) {
                reporter.warn(None(), toolName, s"overwrite flag for ${r.dstPath} not the same for duplicate entries")
              }
              if (ri.makeExecutable != ci.makeExecutable) {
                reporter.warn(None(), toolName, s"makeExecutable flag for ${r.dstPath} not the same for duplicate entries")
              }

            case _ => halt(s"Infeasible: resource types not the same")
          }
        } else {
          m = m + (r.dstPath ~> r)
        }
        case _ =>
          others = others :+ r
      }
    }
    return m.values ++ others
  }

  def getSystemRoot(model: Aadl, workspaceRootDir: Option[String]): Os.Path = {
    model.components(0).identifier.pos match {
      case Some(p) => p.uriOpt match {
        case Some(uri) =>
          if (ops.StringOps(uri).startsWith("file")) {
            // probably from hamr sysml which emits absolute uri's
            return Os.Path.fromUri(uri).up
          } else {
            // probably from osate which emits relative uri's
            workspaceRootDir match {
              case Some(wroot) =>
                var cand = Os.path(wroot) / uri
                if (cand.exists) {
                  return cand
                }
                else {
                  cand = Os.path(".") / uri
                  if (cand.exists) {
                    return cand
                  }
                }
              case _ =>
            }
          }
        case _ =>
      }
      case _ =>
    }
    return Os.path(".")
  }
}

