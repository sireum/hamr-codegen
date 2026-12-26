// #Sireum
package org.sireum.hamr.codegen.microkit

import org.sireum._
import org.sireum.hamr.codegen.microkit.plugins.testing.TestSchedulerPlugin
import org.sireum.hamr.codegen.common.CommonUtil.{BoolValue, Store}
import org.sireum.hamr.codegen.common.containers.Resource
import org.sireum.hamr.codegen.common.plugin.Plugin
import org.sireum.hamr.codegen.common.properties.Hamr_Microkit_Properties
import org.sireum.hamr.codegen.common.symbols.SymbolTable
import org.sireum.hamr.codegen.common.types.AadlTypes
import org.sireum.hamr.codegen.common.util.HamrCli.CodegenOption
import org.sireum.hamr.codegen.common.util.{CodeGenResults, ModelUtil, ResourceUtil}
import org.sireum.hamr.codegen.microkit.plugins.c.components.CComponentPlugin
import org.sireum.hamr.codegen.microkit.plugins.c.connections.CConnectionProviderPlugin
import org.sireum.hamr.codegen.microkit.plugins._
import org.sireum.hamr.codegen.microkit.util._
import org.sireum.hamr.ir.Aadl
import org.sireum.message.Reporter

object MicrokitCodegen {
  val toolName: String = "Mircokit Codegen"

  val microkitSystemXmlFilename: String = "microkit.system"
  val microkitScheduleXmlFilename: String = "microkit.schedule.xml"

  val systemMakeFilename: String = "system.mk"

  val dirComponents: String = "components"
  val dirInclude: String = "include"
  val dirSrc: String = "src"
  val dirAuxCode: String = "aux_code"
}

@record class MicrokitCodegen {
  var resources: ISZ[Resource] = ISZ()

  def run(modelP: Aadl, options: CodegenOption, aadlTypesP: AadlTypes, symbolTableP: SymbolTable, plugins: ISZ[Plugin], store: Store, reporter: Reporter): (CodeGenResults, Store) = {
    var localStore = store

    var model = modelP
    var aadlTypes = aadlTypesP
    var symbolTable = symbolTableP

    if (!reporter.hasError) { // linting phase (one pass)
      var validModel = T
      for (p <- plugins) {
        p match {
          case p: MicrokitLintPlugin =>
            val results = p.validModel(model, options, aadlTypes, symbolTable, localStore, reporter)
            validModel = validModel && results._2
            localStore = results._1
          case _ =>
        }
      }

      if (!validModel) {
        return (CodeGenResults.empty, localStore)
      }
    }

    if (reporter.hasError) {
      return (CodeGenResults.empty, localStore)
    } else {
      // plugin initialization phase (one pass)
      localStore = MakefileUtil.addMakefileTargets(ISZ("Makefile"), ISZ(), localStore)
      localStore = MakefileUtil.addMakefileTargets(ISZ("system.mk"), ISZ(), localStore)
      // TODO: move to an init plugin
      val modelIsRusty: B = ops.ISZOps(symbolTable.getThreads()).exists(p => MicrokitUtil.isRusty(p))
      if (modelIsRusty) {
        localStore = localStore + MicrokitPlugin.KEY_MODEL_IS_RUSTY ~> BoolValue(T)
      }

      for (p <- plugins) {
        p match {
          case p: MicrokitInitPlugin =>
            localStore = p.init(model, options, aadlTypes, symbolTable, localStore, reporter)
          case _ =>
        }
      }
    }

    if (reporter.hasError) {
      return (CodeGenResults.empty, localStore)
    } else {
      // main phase plugins (multi pass)
      val microkitPlugins = PluginUtil.getMicrokitPlugins(plugins)
      var continue = T
      // keep iterating until plugins stop offering to handle things
      while (continue) {
        var somethingHandled = F
        for (plugin <- microkitPlugins if continue) {
          if (plugin.canHandle(model, options, aadlTypes, symbolTable, localStore, reporter)) {
            val results = plugin.handle(model, options, aadlTypes, symbolTable, localStore, reporter)
            localStore = results._1
            resources = resources ++ results._2
            somethingHandled = T
          }
        }
        continue = somethingHandled
      }
    }

    val makeFileTargetes = MakefileUtil.getMakefileTargets(ISZ("Makefile"), localStore)
    val modelIsRusty = MicrokitPlugin.modelIsRusty(localStore)
    val makefileContents = MakefileTemplate.mainMakefile(makeFileTargetes, modelIsRusty)

    val makefilePath = s"${options.sel4OutputDir.get}/Makefile"
    resources = resources :+ ResourceUtil.createResource(makefilePath, makefileContents, T)

    val makefileContainers = StoreUtil.getMakefileContainers(localStore)
    val r2u2MakefileContainers: ISZ[MakefileContainer] =
      for (mk <- makefileContainers if mk.requiresR2U2) yield mk
    val r2u2BuildEntries: ISZ[ST] =
      if (r2u2MakefileContainers.nonEmpty) {
        val componentEntries: ISZ[ST] =
          for (mk <- r2u2MakefileContainers) yield R2U2Util.buildEntry(mk)
        // Keep the shared definitions and all consumers in one entry. The domain-scheduler
        // template deduplicates entries through a set, so this also preserves Make's required
        // definition-before-use ordering.
        ISZ(st"""${R2U2Util.globalBuildEntry(localStore)}
                 |
                 |${(componentEntries, "\n\n")}""")
      } else {
        ISZ()
      }

    // process user-supplied C libraries provided via --sel4-aux-code-dirs: copy each .c/.h
    // file into <sel4OutputDir>/aux_code (preserving the directory structure relative to the
    // supplied roots) and collect the object names, header include flags, and explicit build
    // rules needed to wire the aux code into the generated makefiles
    val auxCode = MicrokitUtil.getAuxCode(localStore)
    // in symlink mode (--sel4-aux-code-symlink) each user-supplied aux directory is
    // symlinked into aux_code by name instead of having its files copied; the makefile
    // wiring below is the same in both modes (in symlink mode the aux file map's keys
    // already carry the root directory name as their first segment)
    val auxCodeLinks = MicrokitUtil.getAuxCodeLinks(localStore)
    for (l <- auxCodeLinks.entries) {
      resources = resources :+ ResourceUtil.createExternalResource(
        srcPath = l._2, dstPath = s"${options.sel4OutputDir.get}/${MicrokitCodegen.dirAuxCode}/${l._1}", symLink = T)
    }
    var auxObjectNames: ISZ[String] = ISZ()
    var auxBuildEntries: ISZ[ST] = ISZ()
    var auxHeaderDirs: Set[String] = Set.empty[String]
    var claimedObjNames: Set[String] = Set.empty[String] + "printf.o" + "util.o"
    for (mk <- makefileContainers) {
      claimedObjNames = claimedObjNames ++ mk.getObjNames
    }
    for (entry <- auxCode.entries) {
      val rel = ops.StringOps(entry._1).replaceAllChars('\\', '/')
      val relPath = s"${MicrokitCodegen.dirAuxCode}/$rel"
      if (auxCodeLinks.isEmpty) {
        // overwrite the copy on regen since the user's aux dir is the source of truth; the
        // consistency check is skipped as it requires markers inside user-provided content
        resources = resources :+ ResourceUtil.createStringResourceI(
          path = s"${options.sel4OutputDir.get}/$relPath", content = entry._2, overwrite = T, isDatatype = F,
          skipConsistencyChecks = T)
      }

      val relPathOps = ops.StringOps(relPath)
      if (relPathOps.endsWith(".c")) {
        // flatten the relative path into the object name so libraries containing files with
        // the same basename in different directories (e.g. R2U2's engines/mltl.c and
        // instructions/mltl.c) do not clash
        val objName = s"aux_${ops.StringOps(ops.StringOps(rel).substring(0, rel.size - 2)).replaceAllChars('/', '_')}.o"
        if (claimedObjNames.contains(objName)) {
          reporter.error(None(), MicrokitCodegen.toolName,
            s"Aux code file '$relPath' would produce object file '$objName' whose name clashes with that of another object file. Please rename the file.")
        } else {
          claimedObjNames = claimedObjNames + objName
          auxObjectNames = auxObjectNames :+ objName
          // $(TOP_INCLUDE) is only defined for the domain scheduler; under MCS it expands to
          // nothing and the aux include dirs are supplied via $(CFLAGS) instead
          auxBuildEntries = auxBuildEntries :+
            st"""# aux code
                |$objName: $$(TOP_DIR)/$relPath Makefile
                |${MicrokitUtil.TAB}$$(CC) -c $$(CFLAGS) $$< -o $$@ $$(TOP_INCLUDE)"""
        }
      } else if (relPathOps.endsWith(".h")) {
        auxHeaderDirs = auxHeaderDirs + relPathOps.substring(0, relPathOps.lastIndexOf('/'))
      }
    }
    val auxIncludeFlags: ISZ[String] = for (d <- auxHeaderDirs.elements) yield s"-I$$(TOP_DIR)/$d"

    // The test controller is built only for the test variant (test_scheduler.mk adds its ELFs
    // through EXTRA_IMAGES): the shipped build must not depend on the test script compiling.
    var elfFiles: Set[String] = Set.empty[String]
    for (mk <- makefileContainers if mk.crateName != TestSchedulerPlugin.controllerName) {
      elfFiles = elfFiles ++ mk.getElfNames
    }

    val elfEntries: Set[String] = Set.empty[String] ++ (for (mk <- makefileContainers) yield mk.elfEntry(auxObjectNames.nonEmpty).render)

    val isMCS = MicrokitUtil.isMCS(options, symbolTable.rootSystem)


    val systemmkContents: ST =
      if (isMCS) {
        val includesPaths: ISZ[String] = (for (mk <- makefileContainers) yield s"-I$$(TOP_DIR)/${mk.relativePathIncludeDir}") ++ auxIncludeFlags

        val sourcePaths: ISZ[String] = for (mk <- makefileContainers) yield s"$$(TOP_DIR)/${mk.relativePathSrcDir}"

        var mcsBuildEntries: ISZ[ST] = auxBuildEntries ++ r2u2BuildEntries
        for (mk <- makefileContainers if (mk.isRustic && mk.hasUserContent)) {
          mcsBuildEntries = mcsBuildEntries :+ mk.rustBuildEntry
        }
        for (mk <- makefileContainers if mk.isVM) {
          mcsBuildEntries = mcsBuildEntries :+ mk.buildEntry
        }

        val typeObjectNames = Set.empty[String] ++ CConnectionProviderPlugin.getTypeSimpleObjectNames(localStore)

        MakefileTemplate.systemMakefileMCS(
          includePaths = includesPaths,
          sourcePaths = sourcePaths,
          elfFiles = elfFiles.elements,
          typeObjectNames = typeObjectNames.elements,
          auxObjectNames = auxObjectNames,
          buildEntries = mcsBuildEntries,
          elfEntries = elfEntries.elements,
          miscTargets = MakefileUtil.getMakefileTargets(ISZ("system.mk"), localStore),
          dInvChecks = org.sireum.hamr.codegen.microkit.plugins.gumbo.GumboRustDInvContracts.modelHasDInv(localStore))
      } else {

        val typeObjectNames = Set.empty[String] ++ CConnectionProviderPlugin.getTypeObjectNames(localStore)

        val buildEntries: ISZ[ST] =
          CConnectionProviderPlugin.getMakeFileEntries(localStore) ++
            auxBuildEntries ++
            r2u2BuildEntries ++
            (for (mk <- makefileContainers) yield mk.buildEntry)

        MakefileTemplate.systemMakefileDomainScheduler(
          elfFiles = elfFiles.elements,
          typeObjectNames = typeObjectNames.elements,
          auxObjectNames = auxObjectNames,
          auxIncludeFlags = auxIncludeFlags,
          buildEntries = buildEntries,
          elfEntries = elfEntries.elements,
          miscTargets = MakefileUtil.getMakefileTargets(ISZ("system.mk"), localStore),
          dInvChecks = org.sireum.hamr.codegen.microkit.plugins.gumbo.GumboRustDInvContracts.modelHasDInv(localStore))
      }

    val systemmkPath = s"${options.sel4OutputDir.get}/${MicrokitCodegen.systemMakeFilename}"
    resources = resources :+ ResourceUtil.createResource(systemmkPath, systemmkContents, T)


    val utilIncludePath = s"${options.sel4OutputDir.get}/${MicrokitUtil.utilDir}/${MicrokitCodegen.dirInclude}"
    val utilSrcPath = s"${options.sel4OutputDir.get}/${MicrokitUtil.utilDir}/${MicrokitCodegen.dirSrc}"
    resources = resources :+ ResourceUtil.createResource(s"${utilIncludePath}/printf.h", MicrokitUtil.printfh, T)
    resources = resources :+ ResourceUtil.createResource(s"${utilSrcPath}/printf.c", MicrokitUtil.printfc, T)
    resources = resources :+ ResourceUtil.createResource(s"${utilSrcPath}/util.c", MicrokitUtil.utilc, T)
    if (r2u2MakefileContainers.nonEmpty) {
      resources = resources ++ R2U2Util.platformResources(options.sel4OutputDir.get)
    }


    if (reporter.hasError) {
      return (CodeGenResults.empty, localStore)
    } else {
      // finalizing plugins
      val microkitFinalizePlugins = PluginUtil.getMicrokitFinalizePlugins(plugins)
      var continue = T
      // keep iterating until plugins stop offering to handle things
      while (continue) {
        var somethingHandled = F
        for (plugin <- microkitFinalizePlugins if continue) {
          if (plugin.canFinalizeMicrokit(model, options, aadlTypes, symbolTable, localStore, reporter)) {
            val results = plugin.finalizeMicrokit(model, options, aadlTypes, symbolTable, localStore, reporter)
            localStore = results._1
            resources = resources ++ results._2
            somethingHandled = T
          }
        }
        continue = somethingHandled
      }
    }

    return (CodeGenResults(resources = resources), localStore)
  }
}
