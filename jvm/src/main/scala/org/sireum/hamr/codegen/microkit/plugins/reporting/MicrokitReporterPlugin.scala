// #Sireum
package org.sireum.hamr.codegen.microkit.plugins.reporting

import org.sireum._
import org.sireum.hamr.codegen.common.CommonUtil.{IdPath, Store, toolName}
import org.sireum.hamr.codegen.common.CommonUtil
import org.sireum.hamr.codegen.common.containers.{EResource, InternalResource, RemoveResource}
import org.sireum.hamr.codegen.common.plugin.Plugin
import org.sireum.hamr.codegen.common.reporting.{CodegenReporting, CodegenReports, JSON, ResourceReport, Status, ToolReport}
import org.sireum.hamr.codegen.common.symbols.{AadlDataPort, AadlEventDataPort, AadlEventPort, AadlPort, AadlThread, SymbolTable}
import org.sireum.hamr.codegen.common.types.AadlTypes
import org.sireum.hamr.codegen.common.util.{CodeGenResults, HamrCli, TimeUtil}
import org.sireum.hamr.codegen.microkit.plugins.StoreUtil
import org.sireum.hamr.codegen.microkit.plugins.gumbo.GumboRustUtil
import org.sireum.hamr.codegen.microkit.plugins.reporting.CContainers.CFile
import org.sireum.hamr.codegen.microkit.plugins.reporting.MSDContainers.system
import org.sireum.hamr.codegen.microkit.plugins.reporting.RustContainers.RustReportFile
import org.sireum.hamr.codegen.microkit.plugins.rust.component.CRustComponentPlugin
import org.sireum.hamr.codegen.microkit.reporting._
import org.sireum.hamr.codegen.microkit.util.MicrokitUtil
import org.sireum.hamr.ir.{Aadl, Direction, GclAssume, GclGuarantee, GclSubclause}
import org.sireum.message.{Level, Position, Reporter}

object MicrokitReporterPlugin {
  val name: String = "MicrokitReporterPlugin"

  // kind of the warning emitted when a reporting parser fails and the report is suspended
  val reportSuspendedKind: String = "MicrokitReporterPlugin.ReportSuspended"
}

@datatype class MicrokitReporterPlugin() extends Plugin {

  val name: String = MicrokitReporterPlugin.name

  val KEY_MICROKIT_REPORTER_PLUGIN: String = "KEY_MICROKIT_REPORTER_PLUGIN"

  @strictpure def hasFinalized(store: Store): B = store.contains(KEY_MICROKIT_REPORTER_PLUGIN)

  @pure override def canFinalize(model: Aadl, aadlTypes: Option[AadlTypes], symbolTable: Option[SymbolTable], codegenResults: CodeGenResults, store: Store, options: HamrCli.CodegenOption, reporter: Reporter): B = {
    return (
      !reporter.hasError &&
        !hasFinalized(store) &&
        options.platform == HamrCli.CodegenHamrPlatform.Microkit &&

        // TODO
        !options.verusAttributeSyntax &&


        symbolTable.nonEmpty)
  }

  @pure override def finalizePlugin(model: Aadl,
                                    aadlTypes: Option[AadlTypes],
                                    symbolTable: Option[SymbolTable],
                                    codegenResults: CodeGenResults,
                                    store: Store,
                                    options: HamrCli.CodegenOption,
                                    reporter: Reporter): Store = {
    var localStore = store + KEY_MICROKIT_REPORTER_PLUGIN ~> CommonUtil.BoolValue(T)

    val sel4OutputDir: Os.Path =
      options.sel4OutputDir match {
        case Some(d) => Os.path(d)
        case _ =>
          options.outputDir match {
            case Some(f) => Os.path(f) / "microkit"
            case _ => halt("Infeasible: no output directory was specified")
          }
      }

    assert(sel4OutputDir.exists, s"seL4 output directory does not exist: ${sel4OutputDir.value}")

    {
      var toolReport: ToolReport = CodegenReporting.getCodegenReport(CodegenReporting.KEY_TOOL_REPORT, localStore).get.asInstanceOf[ToolReport]

      val cstatus: Status.Type =
        if (reporter.hasError) Status.Failure
        else Status.Success

      val warningMessages = reporter.messages.filter(m => m.level == Level.Warning)
      val errorMessages = reporter.messages.filter(m => m.level == Level.Error)

      val resources: ISZ[ResourceReport] =
        if (reporter.hasError) {
          ISZ()
        }
        else {
          // must have written resources out so sel4OutputDir must exist
          assert(sel4OutputDir.exists, sel4OutputDir.value)

          var r: ISZ[ResourceReport] = ISZ()
          for (resource <- codegenResults.resources) {
            resource match {
              case i: InternalResource =>
                r = r :+ ResourceReport(
                  path = ReportUtil.deWin(sel4OutputDir.relativize(Os.path(i.dstPath)).value),
                  overwrittenIfExists = i.overwrite)
              case e: EResource =>
                // external resources (e.g. symlinked aux code dirs) are always refreshed
                r = r :+ ResourceReport(
                  path = ReportUtil.deWin(sel4OutputDir.relativize(Os.path(e.dstPath)).value),
                  overwrittenIfExists = T)
              case _: RemoveResource =>
                // Removed files are intentionally absent from the generated-resource report.
              case e => halt(s"Not expecting $e")
            }
          }
          r
        }

      toolReport = toolReport(
        status = cstatus,
        warningMessages = warningMessages,
        errorMessages = errorMessages,
        resources = resources)

      localStore = CodegenReporting.addCodegenReport(CodegenReporting.KEY_TOOL_REPORT, toolReport, localStore)
    }

    if (reporter.hasError) {
      return localStore
    }

    // A reporting parser failed (it already emitted its errors as warnings), so warn that
    // the report is suspended and refresh the tool report's warnings to include them
    @pure def suspendReporting(f: Os.Path): Store = {
      reporter.warn(None(), MicrokitReporterPlugin.reportSuspendedKind, s"Could not parse ${sel4OutputDir.relativize(f)}. Microkit codegen report was not generated")
      val toolReport = CodegenReporting.getCodegenReport(CodegenReporting.KEY_TOOL_REPORT, localStore).get.asInstanceOf[ToolReport]
      return CodegenReporting.addCodegenReport(CodegenReporting.KEY_TOOL_REPORT,
        toolReport(warningMessages = reporter.messages.filter(m => m.level == Level.Warning)), localStore)
    }

    val systemDescription: Os.Path = sel4OutputDir / "microkit.system"
    if (!systemDescription.exists) {
      reporter.warn(None(), name, s"Couldn't find MSD: $systemDescription")
      return localStore
    }


    val msd: system = Parsers.parseMSD(systemDescription, sel4OutputDir, reporter) match {
      case Some(s) => s
      case _ => return suspendReporting(systemDescription)
    }

    val workspaceRoot: Os.Path =
      options.workspaceRootDir match {
        case Some(wdir) =>
          val d = Os.path(wdir)

          if (!d.exists || !d.isDir) {
            println(s"Model workspace is not a valid directory: $d")
            return localStore
          }

          d
        case _ =>
          println("Model workspace option was not provided. Cannot generate Microkit codegen report")

          return localStore
      }

    var componentReports: HashSMap[IdPathR, ComponentReport] = HashSMap.empty

    for (t <- symbolTable.get.getThreads() if !StoreUtil.isSynthetic(t.path, localStore)) {

      var ports: HashSMap[IdPathR, PortReport] = HashSMap.empty

      var cCodeReport: Option[CCodeReport] = None()
      var rustReport: Option[RustReport] = None()
      var gumboReport: Option[GumboReport] = None()
      var gumboxReport: Option[GumboXReport] = None()

      val threadid = MicrokitUtil.getComponentIdPath(t)

      // (guarded, ReportLookup: the monitor `<thread>_MON` and its child protection domain must each be unique; none or
      // several give a warning, and the thread's memory maps are not linked)
      val protectionDomainOpt: Option[MSDContainers.protection_domain] =
        ReportLookup.unique(cands = msd.protectionDomains.filter(pd => pd.name == s"${threadid}_MON"),
          what = s"the protection domain ${threadid}_MON", path = "microkit.system", reporter = reporter) match {
          case Some(mon) =>
            ReportLookup.unique(cands = mon.protection_domains, what = s"the child protection domain of ${threadid}_MON",
              path = "microkit.system", reporter = reporter)
          case _ => None()
        }

      val inPorts = t.getPorts().filter(p => p.direction == Direction.In && !StoreUtil.isSynthetic(p.path, localStore))
      val outPorts = t.getPorts().filter(p => p.direction == Direction.Out && !StoreUtil.isSynthetic(p.path, localStore))

      val cComponentDir = sel4OutputDir / "components" / threadid / "src"
      assert(cComponentDir.exists, cComponentDir.value)

      val cBridgeFile = cComponentDir / s"$threadid.c"
      assert (cBridgeFile.exists, cBridgeFile.value)

      val cFile: CFile = Parsers.parseC(cBridgeFile, sel4OutputDir, reporter) match {
        case Some(c) => c
        case _ => return suspendReporting(cBridgeFile)
      }

      @pure def addPort(p: AadlPort): Unit = {
        val (kind, payload, queueSize): (PortKind.Type, Option[String], Z) = p match {
          case a: AadlDataPort => (PortKind.Data, Some(a.aadlType.name), 1)
          case a: AadlEventDataPort => (PortKind.EventData, Some(a.aadlType.name), a.queueSize)
          case a: AadlEventPort => (PortKind.Event, None(), a.queueSize)
          case x => halt(s"Unexpected: $x")
        }

        var realizations: ISZ[PortLangRealization] = ISZ()

        val direction: PortDirection.Type = if (p.direction == Direction.In) PortDirection.In else PortDirection.Out

        val key = s"${p.identifier}_queue_$queueSize"

        val methodName = s"${if (p.direction == Direction.In) "get" else "put"}_${p.identifier}"
        // (guarded lookups, ReportLookup: a missing or duplicated name gives a warning and no link)
        val cPath = sel4OutputDir.relativize(cBridgeFile).value
        ReportLookup.unique(cands = cFile.methods(methodName), what = s"the C function $methodName", path = cPath, reporter = reporter) match {
          case Some(cMethod) =>
            realizations = realizations :+ PortLanguageArtifact(
              name = "C Interface",
              title = "C Interface",
              pos = cMethod.pos)
          case _ =>
        }

        ReportLookup.unique(cands = cFile.fields(key), what = s"the C variable $key", path = cPath, reporter = reporter) match {
          case Some(sharedMemVar) =>
            realizations = realizations :+ PortLanguageArtifact(
              name = "C var_addr",
              title = "C Shared Memory Variable",
              pos = sharedMemVar.pos)
          case _ =>
        }

        protectionDomainOpt match {
          case Some(protectionDomain) =>
            // (guarded: a map without setvar_vaddr is not a candidate; none or several give a warning and no link)
            val cands = protectionDomain.maps.filter(m => m.setvar_vaddr.nonEmpty && ops.StringOps(m.setvar_vaddr.get).startsWith(key))
            ReportLookup.unique(cands = cands, what = s"the memory map of $key", path = "microkit.system", reporter = reporter) match {
              case Some(e) =>
                realizations = realizations :+ PortLanguageArtifact(
                  name = "Memory Map",
                  title = "Memory Map",
                  pos = e.pos)
              case _ =>
            }
          case _ =>
        }

        if (p.feature.identifier.pos.nonEmpty) {
          ports = ports + IdPathR(p.path) ~> PortReport(
            name = p.path,
            kind = kind,
            direction = direction,
            payload = payload,
            modelPos = ReportUtil.buildPosA(p.feature.identifier.pos.get, workspaceRoot, sel4OutputDir),
            languageRealizations = realizations)
        }
      }

      for (i <- inPorts) {
        addPort(i)
      }

      for (o <- outPorts) {
        addPort(o)
      }

      if (MicrokitUtil.isRusty(t)) {
        assert(t.isPeriodic())

        val rustBridgeDir = sel4OutputDir / "crates" / threadid / "src" / "bridge"
        assert(rustBridgeDir.exists, rustBridgeDir.value)

        val rustComponentDir = sel4OutputDir / "crates" / threadid / "src" / "component"
        assert(rustComponentDir.exists, rustComponentDir.value)

        val externApiFile = rustBridgeDir / "extern_c_api.rs"
        assert(externApiFile.exists, externApiFile.value)
        val externApi: RustReportFile = Parsers.parseRust(externApiFile, sel4OutputDir, F, reporter) match {
          case Some(r) => r
          case _ => return suspendReporting(externApiFile)
        }
        val externApiPath = sel4OutputDir.relativize(externApiFile).value

        val rustTestDir = sel4OutputDir / "crates" / threadid / "src" / "test"
        val rustTestUtilDir = rustTestDir / "util"

        val testApiFile = rustTestUtilDir / "test_apis.rs"
        assert(testApiFile.exists, testApiFile.value)

        val rustComponentApiFile = rustBridgeDir / s"${threadid}_api.rs"
        assert(rustComponentApiFile.exists, rustComponentApiFile.value)
        val componentApi: RustReportFile = Parsers.parseRust(rustComponentApiFile, sel4OutputDir, F, reporter) match {
          case Some(r) => r
          case _ => return suspendReporting(rustComponentApiFile)
        }
        val componentApiPath = sel4OutputDir.relativize(rustComponentApiFile).value

        val rustComponentAppFile = rustComponentDir / s"${threadid}_app.rs"
        assert(rustComponentAppFile.exists, rustComponentAppFile.value)
        val componentApp: RustReportFile = Parsers.parseRust(rustComponentAppFile, sel4OutputDir, T, reporter) match {
          case Some(r) => r
          case _ => return suspendReporting(rustComponentAppFile)
        }
        val componentAppPath = sel4OutputDir.relativize(rustComponentAppFile).value

        // (guarded lookups: a missing, ambiguous, or uncertain artifact gives a warning, ReportLookup)
        val componentAppStructOpt: Option[RustContainers.RustStruct] =
          ReportLookup.guard(componentApp, componentAppPath, s"struct $threadid", componentApp.file.structs.get(threadid), reporter)
        val componentAppImplOpt: Option[RustContainers.RustImpl] =
          ReportLookup.guard(componentApp, componentAppPath, s"impl $threadid", componentApp.file.getImpl(threadid), reporter)
        val componentCrateFunctions = componentApp.file.functions

        // (each method looked up once, so that its warning is given once)
        var appMethods = HashSMap.empty[String, Option[RustContainers.RustFn]]
        def appMethod(name: String): Option[RustContainers.RustFn] = {
          appMethods.get(name) match {
            case Some(v) => return v
            case _ =>
          }
          val v: Option[RustContainers.RustFn] = componentAppImplOpt match {
            case Some(i) => ReportLookup.guard(componentApp, componentAppPath, s"impl $threadid::$name", i.methods.get(name), reporter)
            case _ => None()
          }
          appMethods = appMethods + name ~> v
          return v
        }

        val gumboxFile = rustBridgeDir / s"${threadid}_GUMBOX.rs"
        var parsedGumboXFile: Option[RustReportFile] = None()
        if (gumboxFile.exists) {
          parsedGumboXFile = Parsers.parseRust(gumboxFile, sel4OutputDir, F, reporter)
          if (parsedGumboXFile.isEmpty) {
            return suspendReporting(gumboxFile)
          }
        }

        var developerApiReport: HashSMap[String, Position] = HashSMap.empty

        val getApiKey = s"impl ${threadid}_Application_Api<API: ${threadid}_Get_Api>"
        val putApiKey = s"impl ${threadid}_Application_Api<API: ${threadid}_Put_Api>"
        // (looked up when first needed, as the old reporter did: a component without ports needs neither)
        var getApiCache: Option[Option[RustContainers.RustImpl]] = None()
        var putApiCache: Option[Option[RustContainers.RustImpl]] = None()
        def getApiImpl(): Option[RustContainers.RustImpl] = {
          getApiCache match {
            case Some(v) => return v
            case _ =>
              val v = ReportLookup.guard(componentApi, componentApiPath, getApiKey,
                componentApi.file.getImplH(Some(RustContainers.GenericParam("API", s"${threadid}_Get_Api")), s"${threadid}_Application_Api"), reporter)
              getApiCache = Some(v)
              return v
          }
        }
        def putApiImpl(): Option[RustContainers.RustImpl] = {
          putApiCache match {
            case Some(v) => return v
            case _ =>
              val v = ReportLookup.guard(componentApi, componentApiPath, putApiKey,
                componentApi.file.getImplH(Some(RustContainers.GenericParam("API", s"${threadid}_Put_Api")), s"${threadid}_Application_Api"), reporter)
              putApiCache = Some(v)
              return v
          }
        }

        { // process api artifacts
          // (the C extern block: the old reader asserted that there is exactly one)
          // (looked up when a port needs it)
          var externCache: Option[Option[RustContainers.RustExtern]] = None()
          def externOpt(): Option[RustContainers.RustExtern] = {
            externCache match {
              case Some(v) => return v
              case _ =>
                var v: Option[RustContainers.RustExtern] = None()
                if (externApi.file.externs.size == 1) {
                  v = ReportLookup.guard(externApi, externApiPath, "extern", Some(externApi.file.externs(0)), reporter)
                } else {
                  reporter.warn(None(), ReportLookup.kind, s"Expected one extern block in $externApiPath, found ${externApi.file.externs.size}; the C externs are not linked")
                }
                externCache = Some(v)
                return v
            }
          }

          @pure def addPath(pports: ISZ[AadlPort], rustImplOpt: Option[RustContainers.RustImpl], implKey: String,
                            rustTraitOpt: Option[RustContainers.RustTrait], traitKey: String): Unit = {
            for (p <- pports if !StoreUtil.isSynthetic(p.path, localStore)) {
              val typ: String = if (p.direction == Direction.In) "get" else "put"

              var langRs = ISZ[PortLangRealization]()

              rustImplOpt match {
                case Some(rustImpl) =>
                  ReportLookup.guard(componentApi, componentApiPath, s"$implKey::${typ}_${p.identifier}", rustImpl.methods.get(s"${typ}_${p.identifier}"), reporter) match {
                    case Some(fn1) =>
                      langRs = langRs :+ PortLanguageArtifact(
                        name = "Rust/Verus API",
                        title = "Rust/Verus API",
                        pos = fn1.pos)
                    case _ =>
                  }
                case _ =>
              }

              rustTraitOpt match {
                case Some(rustTrait) =>
                  ReportLookup.guard(componentApi, componentApiPath, s"$traitKey::unverified_${typ}_${p.identifier}", rustTrait.methods.get(s"unverified_${typ}_${p.identifier}"), reporter) match {
                    case Some(fn2) =>
                      langRs = langRs :+ PortLanguageArtifact(
                        name = "Unverified Rust Interface",
                        title = "Unverified Rust Interface",
                        pos = fn2.pos)
                    case _ =>
                  }
                case _ =>
              }

              ReportLookup.guard(externApi, externApiPath, s"fn unsafe_${typ}_${p.identifier}", externApi.file.functions.get(s"unsafe_${typ}_${p.identifier}"), reporter) match {
                case Some(fn3) =>
                  langRs = langRs :+ PortLanguageArtifact(
                    name = "Rust/C Interface",
                    title = "Rust/C Interface",
                    pos = fn3.pos)
                case _ =>
              }

              externOpt() match {
                case Some(ext) =>
                  ReportLookup.guard(externApi, externApiPath, s"extern::${typ}_${p.identifier}", ext.methods.get(s"${typ}_${p.identifier}"), reporter) match {
                    case Some(fn4) =>
                      langRs = langRs :+ PortLanguageArtifact(
                        name = "C Extern",
                        title = "C Extern",
                        pos = fn4.pos)
                    case _ =>
                  }
                case _ =>
              }

              ports.get(IdPathR(p.path)) match {
                case Some(e) => ports = ports + IdPathR(p.path) ~> e(languageRealizations = langRs ++ e.languageRealizations)
                case _ =>
              }
            }
          }

          if (inPorts.nonEmpty) {
            val getTraitKey = s"trait ${threadid}_Get_Api"
            val getTrait = ReportLookup.guard(componentApi, componentApiPath, getTraitKey, componentApi.file.traits.get(s"${threadid}_Get_Api"), reporter)
            addPath(inPorts, getApiImpl(), getApiKey, getTrait, getTraitKey)
          }

          if (outPorts.nonEmpty) {
            val putTraitKey = s"trait ${threadid}_Put_Api"
            val putTrait = ReportLookup.guard(componentApi, componentApiPath, putTraitKey, componentApi.file.traits.get(s"${threadid}_Put_Api"), reporter)
            addPath(outPorts, putApiImpl(), putApiKey, putTrait, putTraitKey)
          }
        }

        parsedGumboXFile match {
          case Some(g) =>
            // (each GUMBOX function guarded: an ambiguous one is not linked, an uncertain one is with a warning)
            val gumboxPath = sel4OutputDir.relativize(gumboxFile).value
            var gumboxMethods = HashSMap.empty[String, Position]
            for (fn <- g.file.functions.values) {
              ReportLookup.guard(g, gumboxPath, s"fn ${fn.name}", Some(fn), reporter) match {
                case Some(f) => gumboxMethods = gumboxMethods + f.name ~> f.pos
                case _ =>
              }
            }
            gumboxReport = Some(GumboXReport(gumboxMethods))
          case _ =>
        }

        if (ops.ISZOps(t.annexes()).exists(p => p.clause.isInstanceOf[GclSubclause])) {
          // process gumbo artifacts

          val subclauseInfo = GumboRustUtil.getGumboSubclause(t.path, symbolTable.get)

          var stateReport = HashSMap.empty[String, Position]
          var gumboMethodsReport = HashSMap.empty[String, Position]
          var invariantReport = HashSMap.empty[String, Position]
          var integrationReport: Option[GubmoIntegrationReport] = None()
          var initializeReport = HashSMap.empty[String, Position]
          var computeReport: Option[GumboComputeReport] = None()

          componentAppStructOpt match {
            case Some(componentAppStruct) =>
              for (s <- subclauseInfo.annex.state) {
                ReportLookup.guard(componentApp, componentAppPath, s"struct $threadid::${s.name}", componentAppStruct.fields.get(s.name), reporter) match {
                  case Some(f) => stateReport = stateReport + s.name ~> f.pos
                  case _ =>
                }
              }
            case _ =>
          }

          if (subclauseInfo.annex.initializes.nonEmpty) {
            appMethod("initialize") match {
              case Some(init) =>
                init.ensures match {
                  case Some(ens) =>
                    // (an id is linked when one clause has it; the synthetic ids label requirement groups and keep the
                    // last clause, as before)
                    var warned = HashSSet.empty[String]
                    for (guar <- ens.gumboClauses) {
                      val id = ops.StringOps(guar.id).trim
                      val n = ops.ISZOps(ens.gumboClauses).filter((c: RustContainers.GumboClause) => ops.StringOps(c.id).trim == id).size
                      if (n == 1 || id == "AADL_Requirement" || id == "Monitor_Requirement") {
                        initializeReport = initializeReport + guar.id ~> guar.pos
                      } else if (!warned.contains(id)) {
                        warned = warned + id
                        reporter.warn(None(), ReportLookup.kind, s"Several GUMBO clauses '$id' in the ensures of $threadid::initialize in $componentAppPath; it is not linked")
                      }
                    }
                  case _ =>
                    reporter.warn(None(), ReportLookup.kind, s"Could not find the ensures of $threadid::initialize in $componentAppPath; its clauses are not linked")
                }
              case _ =>
            }
          }

          if (subclauseInfo.annex.compute.nonEmpty) {
            val computeClause = subclauseInfo.annex.compute.get

            var assumesReport = HashSMap.empty[String, Position]
            var guaranteesReport = HashSMap.empty[String, Position]
            var casesReport = HashSMap.empty[String, Position]
            var handlers = HashSMap.empty[String, Position]

            appMethod("timeTriggered") match {
              case Some(timeTriggered) =>
                for (assumes <- computeClause.assumes) {
                  ReportLookup.clausePos(timeTriggered, T, assumes.id, componentAppPath, reporter) match {
                    case Some(pos) => assumesReport = assumesReport + assumes.id ~> pos
                    case _ =>
                  }
                }

                for (guar <- computeClause.guarantees) {
                  ReportLookup.clausePos(timeTriggered, F, guar.id, componentAppPath, reporter) match {
                    case Some(pos) => guaranteesReport = guaranteesReport + guar.id ~> pos
                    case _ =>
                  }
                }

                for (case_ <- computeClause.cases) {
                  ReportLookup.clausePos(timeTriggered, F, case_.id, componentAppPath, reporter) match {
                    case Some(pos) => casesReport = casesReport + case_.id ~> pos
                    case _ =>
                  }
                }
              case _ =>
            }

            for (h <- computeClause.handlers) {
              halt("Need to handle sporadic compute handlers")
            }

            computeReport = Some(GumboComputeReport(
              assumesReport = assumesReport,
              guaranteesReport = guaranteesReport,
              casesReport = casesReport,
              handlers = handlers))
          }

          for (m <- subclauseInfo.annex.methods) {
            val id = m.sig.id.value
            componentCrateFunctions.get(id) match {
              case Some(_) if componentApp.isAmbiguous(s"fn $id") =>
                reporter.warn(m.posOpt, name, s"Several crate level gumbo functions ${CRustComponentPlugin.appModuleName(t)}::$id; it is not linked")
              case Some(f) =>
                if (componentApp.isUncertain(s"fn $id")) {
                  reporter.warn(m.posOpt, name, s"Crate level gumbo function ${CRustComponentPlugin.appModuleName(t)}::$id may not be what the source means (it is near a syntax error)")
                }
                gumboMethodsReport = gumboMethodsReport + id ~> f.pos
              case _ =>
                reporter.error(m.posOpt, name, s"Couldn't locate crate level gumbo function: ${CRustComponentPlugin.appModuleName(t)}::$id")
            }
          }

          for (i <- subclauseInfo.annex.invariants) {
            halt("Need to handle type invariants")
          }

          if (subclauseInfo.annex.integration.nonEmpty) {
            var assumes = HashSMap.empty[String, Position]
            var guars =  HashSMap.empty[String, Position]


            for (p <- t.getPorts()) {
              subclauseInfo.gclSymbolTable.integrationMap.get(p) match {
                case Some(assu: GclAssume) =>
                  getApiImpl() match {
                    case Some(api) =>
                      ReportLookup.guard(componentApi, componentApiPath, s"$getApiKey::get_${p.identifier}", api.methods.get(s"get_${p.identifier}"), reporter) match {
                        case Some(fn) =>
                          ReportLookup.clausePos(fn, F, assu.id, componentApiPath, reporter) match {
                            case Some(pos) => assumes = assumes + assu.id ~> pos
                            case _ =>
                          }
                        case _ =>
                      }
                    case _ =>
                  }

                case Some(guar: GclGuarantee) =>
                  putApiImpl() match {
                    case Some(api) =>
                      ReportLookup.guard(componentApi, componentApiPath, s"$putApiKey::put_${p.identifier}", api.methods.get(s"put_${p.identifier}"), reporter) match {
                        case Some(fn) =>
                          ReportLookup.clausePos(fn, T, guar.id, componentApiPath, reporter) match {
                            case Some(pos) => guars = guars + guar.id ~> pos
                            case _ =>
                          }
                        case _ =>
                      }
                    case _ =>
                  }
                case Some(x) => halt(s"Unexpected: $x")
                case _ =>
              }
            }
            integrationReport = Some(GubmoIntegrationReport(assumes, guars))
          }

          gumboReport = Some(GumboReport(
            stateReport = stateReport,
            methodsReport = gumboMethodsReport,
            invariantsReport = invariantReport,
            integrationReport = integrationReport,
            initializeReport = initializeReport,
            computeReport = computeReport))
        } // end gumbo processing


        var entrypointReport = HashSMap.empty[String, Position]
        componentAppImplOpt match {
          case Some(componentAppImpl) =>
            for (e <- componentAppImpl.methods.entries if e._1 == "initialize" || e._1 == "timeTriggered" || ops.StringOps(e._1).startsWith("handle")) {
              appMethod(e._1) match {
                case Some(m) => entrypointReport = entrypointReport + m.name ~> m.pos
                case _ =>
              }
            }
          case _ =>
        }

        rustReport = Some(RustReport(
          entrypointReport = entrypointReport,
          apiReport = RustApiReport(
            extern_c_apiPath = ReportUtil.deWin(sel4OutputDir.relativize(externApiFile).value),
            developerApiPath = ReportUtil.deWin(sel4OutputDir.relativize(rustComponentApiFile).value),
            developerApiReport = developerApiReport,
            testApiPath = ReportUtil.deWin(sel4OutputDir.relativize(testApiFile).value))))

      } // end rust handling

      val subcomponents: ISZ[IdPathR] = for(s <- t.subComponents) yield IdPathR(s.path)

      // the raw AST position carries the absolute file:// URI of the model on the
      // generating machine, so relativize it against the report directory as the
      // port positions above are
      val modelImplementation = IdPos(
        id = t.classifierAsString,
        pos = ReportUtil.buildPosA(t.component.identifier.pos.get, workspaceRoot, sel4OutputDir))

      componentReports = componentReports + IdPathR(t.path) ~>
        ComponentReport(
          path = t.path,
          kind = ComponentKind.Thread,
          optModelType = None(),
          modelImplementation = modelImplementation,
          modelProperties = ISZ(),
          subcomponents = subcomponents,
          ports = ports,
          cCodeReport = cCodeReport,
          rustReport = rustReport,
          gumboReport = gumboReport,
          gumboXReport = gumboxReport)

    } // end for loop processing threads

    val microkitReport = MicrokitReport(componentReports)

    val isAadl = ops.StringOps(symbolTable.get.rootSystem.component.identifier.pos.get.uriOpt.get).endsWith(".aadl")

    if (isAadl) {
      val readmeContent = genReadme(
        microkitReport,
        workspaceRoot,
        sel4OutputDir,
        model,
        aadlTypes,
        symbolTable.get,
        codegenResults,
        localStore,
        options,
        reporter)

      val readme = sel4OutputDir / s"codegen_readme_${if(isAadl) "aadl" else "sysml"}.md"
      ReportUtil.writeOutResource(readmeContent, readme, F, options.verbose)

    } else {
      println("TODO: generate codegen readme for SysMLv2 models")
    }

    localStore = CodegenReporting.addCodegenReport(name, microkitReport, localStore)

    // the warnings raised while reporting (artifacts not linked, the Rust reader in use) belong to the tool report too,
    // which was made before the sources were read
    CodegenReporting.getCodegenReport(CodegenReporting.KEY_TOOL_REPORT, localStore) match {
      case Some(toolReport: ToolReport) =>
        localStore = CodegenReporting.addCodegenReport(CodegenReporting.KEY_TOOL_REPORT,
          toolReport(warningMessages = reporter.messages.filter(m => m.level == Level.Warning)), localStore)
      case _ =>
    }

    val codegenReports = CodegenReports(CodegenReporting.getCodegenReports(localStore).get)
    val json = JSON.fromCodegenReports(codegenReports, F)
    val outputDir = sel4OutputDir / "reporting"
    outputDir.mkdirAll()

    val outjson = outputDir / s"codegen_report_${if(isAadl) "aadl" else "sysml"}.json"
    ReportUtil.writeOutResourceH(json, outjson, F, options.verbose)

    return localStore
  }

  @pure def genReadme(microkitReport: MicrokitReport,
                      workspaceRoot: Os.Path,
                      sel4OutputDir: Os.Path,
                      model: Aadl, aadlTypes: Option[AadlTypes], symbolTable: SymbolTable,
                      codegenResults: CodeGenResults, store: Store,
                      options: HamrCli.CodegenOption, reporter: Reporter): ST = {

    val systemName = symbolTable.rootSystem.classifierAsString

    val archDescOpt: Option[ST]= None()

    var componentAadlReports: ISZ[ST] = ISZ()
    componentAadlReports = componentAadlReports :+
      st"""|System: [$systemName]()|
          ||:--|"""

    // (the robust AADL reader; lookups are guarded: an artifact not found gives a warning and no link)
    val aadlModel = Parsers.parseAadlModel(workspaceRoot, sel4OutputDir, reporter)

    var behaviorCodeReports: ISZ[ST] = ISZ()

    for (t <- symbolTable.getThreads() if !StoreUtil.isSynthetic(t.path, store)) {
      // (the classifier's path: its package's segments, `P::Q` being two, then the component)
      val classifier = t.classifier
      if (classifier.size < 2) {
        reporter.warn(None(), ReportLookup.kind,
          s"The classifier of ${st"${(t.path, "::")}".render} has no package (${st"${(classifier, "::")}".render}); it is not linked")
      }

      val (packageName, componentText) = ReportUtil.splitClassifier(classifier)
      val componentName = ops.StringOps(componentText)
      val qualified = s"$packageName::${componentName.s}"

      val packageReportOpt = ReportLookup.aadlPackage(aadlModel, packageName, reporter)
      val componentReportOpt: Option[ReportUtil.ModelComponentReport] = packageReportOpt match {
        case Some(pr) => ReportLookup.aadlClassifier(pr, packageName, componentName.s, reporter)
        case _ => None()
      }

      var gumboOpt: Option[ST] =
        componentReportOpt match {
          case Some(cr) =>
            ReportLookup.aadlSubclause(cr, "GUMBO", qualified, reporter) match {
              case Some(r) => Some(
                st"""<br>
                    |GUMBO: [Subclause](${ReportUtil.createLink(r)})""")
              case _ => None()
            }
          case _ => None()
        }

      val c: ST =
        if (componentName.contains(".")) {
          val typname = componentName.substring(0, componentName.lastIndexOf('.'))
          val typeReportOpt: Option[ReportUtil.ModelComponentReport] = packageReportOpt match {
            case Some(pr) => ReportLookup.aadlClassifier(pr, packageName, typname, reporter)
            case _ => None()
          }
          typeReportOpt match {
            case Some(typeReport) =>
              ReportLookup.aadlSubclause(typeReport, "GUMBO", s"$packageName::$typname", reporter) match {
                case Some(r) =>
                  if (gumboOpt.isEmpty) {
                    gumboOpt = Some(
                      st"""<br>GUMBO: [Subclause](${ReportUtil.createLink(r)})""")
                  } else {
                    reporter.warn(None(), ReportLookup.kind,
                      s"Both $qualified and its type have GUMBO subclauses; only the implementation's is linked")
                  }
                case _ =>
              }
            case _ =>
          }
          var s = st"Type: ${ReportUtil.classifierLink(typname, typeReportOpt)}<br>"
          s = st"${s}Implementation: ${ReportUtil.classifierLink(componentName.s, componentReportOpt)}"
          s
        } else {
          st"Implementation: ${ReportUtil.classifierLink(componentName.s, componentReportOpt)}"
        }

      val properties: String = {
        val typ: String = if (t.isPeriodic()) "Periodic " else "Sporadic "
        if (t.getMaxComputeExecutionTimePs() > 0)
          s"$typ: ${TimeUtil.format(t.getMaxComputeExecutionTimePs())}"
        else typ
      }

      componentAadlReports = componentAadlReports :+
        st"""|Thread: $packageName::${componentName.s} |
            ||:--|
            ||$c$gumboOpt|
            ||$properties|"""
    }


    /************************************************************
    * Now process codegen artifacts
    ************************************************************/

    for (c <- microkitReport.componentReport.entries) {
      val idPath = c._1.idPath
      val id = idPath(idPath.lastIndex)

      val component = symbolTable.componentMap.get(idPath).get

      var bh =
        st"""#### $id: ${component.classifierAsString}
            |
            | - **Entry Points**
            |
            |"""

      c._2.rustReport match {
        case Some(rust) =>
          for(entrypoint <- rust.entrypointReport.entries) {
            bh =
              st"""$bh
                  |    ${ops.StringOps(entrypoint._1).firstToUpper}: [Rust](${ReportUtil.createLink(entrypoint._2)})
                  |"""
          }
        case _ =>
      }

      bh =
        st"""$bh
            |
            |${c._2.prettyPortReport(ReportUtil.createFullLink _)}"""


      val gumboReportOpt: Option[ST] =
      if (c._2.gumboReport.nonEmpty) {
        val gumboOpt = GumboRustUtil.getGumboSubclauseOpt(idPath, symbolTable)
        // (without a GUMBOX file, every GUMBOX link is reported missing)
        val gumboX: GumboXReport = c._2.gumboXReport match {
          case Some(g) => g
          case _ => GumboXReport(HashSMap.empty)
        }
        Some(ReportUtil.generateGumboReport(c._2.gumboReport.get, gumboX, component.asInstanceOf[AadlThread], gumboOpt, workspaceRoot, sel4OutputDir, reporter))
      } else {
        None()
      }

      behaviorCodeReports = behaviorCodeReports :+ st"""$bh
                                                       |$gumboReportOpt"""
    }

    val diagramOpt: Option[ST] = {
      ReportUtil.getArchDiagram(workspaceRoot) match {
        case Some(f) => Some(st"![${f.name}](${ReportUtil.deWin(sel4OutputDir.relativize(f).value)})")
        case _ => None()
      }
    }

    val readmeContent =
      st"""# $systemName
          |
          |## AADL Architecture
          |$diagramOpt
          |$archDescOpt
          |${(componentAadlReports, "\n\n")}
          |
          |
          |## Rust Code
          |
          |
          |### Behavior Code
          |${(behaviorCodeReports, "\n\n")}
          |"""

    return readmeContent
  }
}

@ext object Parsers {
  // The robust parsers (`doc/RobustParsers-requirements.md`): syntax errors are reported as warnings and the recovered
  // index is used; only an input that cannot be read (or a system description without a `system` root) yields None

  @pure def parseC(f: Os.Path, rootDir: Os.Path, reporter: Reporter): Option[CFile] = $

  @pure def parseMSD(xml: Os.Path, rootDir: Os.Path, reporter: Reporter): Option[system] = $

  @pure def parseRust(f: Os.Path, rootDir: Os.Path, userModifable: B, reporter: Reporter): Option[RustReportFile] = $

  /** the `.aadl` files under `workspaceRoot`, read by the robust AADL reader; positions relative to `reportDir` */
  @pure def parseAadlModel(workspaceRoot: Os.Path, reportDir: Os.Path, reporter: Reporter): ReportUtil.ModelReport = $
}


