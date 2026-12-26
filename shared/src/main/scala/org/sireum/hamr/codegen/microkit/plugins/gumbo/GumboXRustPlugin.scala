// #Sireum
package org.sireum.hamr.codegen.microkit.plugins.gumbo

import org.sireum._
import org.sireum.hamr.codegen.common.CommonUtil._
import org.sireum.hamr.codegen.common.containers.Resource
import org.sireum.hamr.codegen.common.resolvers.GclResolver
import org.sireum.hamr.codegen.common.symbols.{AadlDataPort, AadlPort, AadlThread, GclAnnexClauseInfo, GclAnnexLibInfo, SymbolTable}
import org.sireum.hamr.codegen.common.types.{AadlTypes, RecordType}
import org.sireum.hamr.codegen.common.util.HamrCli.CodegenHamrPlatform
import org.sireum.hamr.codegen.common.util.{HamrCli, ResourceUtil}
import GumboXRustUtil._
import SlangExpUtil.{Context, TargetLanguage}
import org.sireum.hamr.codegen.common.templates.CommentTemplate
import org.sireum.hamr.codegen.microkit.plugins.rust.apis.CRustApiPlugin
import org.sireum.hamr.codegen.microkit.plugins.rust.component.{CRustComponentPlugin, CRustComponentStoreUtil}
import org.sireum.hamr.codegen.microkit.plugins.rust.testing.CRustTestingPlugin
import org.sireum.hamr.codegen.microkit.plugins.rust.types.{CRustTypePlugin, CRustTypeProvider}
import org.sireum.hamr.codegen.microkit.plugins.{MicrokitFinalizePlugin, MicrokitPlugin, StoreUtil}
import org.sireum.hamr.codegen.microkit.types.MicrokitTypeUtil
import org.sireum.hamr.codegen.microkit.util.MicrokitUtil
import org.sireum.hamr.codegen.microkit.{rust => RAST}
import org.sireum.hamr.ir.{Aadl, GclAssume, GclBodyMethod, GclGuarantee, GclSpecMethod, GclSubclause}
import org.sireum.message.Reporter

object GumboXRustPlugin {

  // plan step 5
  val CEP_Pre_StateDInv_MethodName: String = "compute_CEP_Pre_State_DInv"
  val CEP_Pre_InputsDInv_MethodName: String = "compute_CEP_Pre_Inputs_DInv"

  val KEY_GumboXPlugin: String = "KEY_GUMBOX_PLUGIN"

  @strictpure def getGumboXContributions(store: Store): Option[GumboXContributions] = store.get(KEY_GumboXPlugin).asInstanceOf[Option[GumboXContributions]]

  @strictpure def putGumboXContributions(contributions: GumboXContributions, store: Store): Store = store + KEY_GumboXPlugin ~> contributions

  /** Whether the plugin has anything to generate (its canHandle trigger).  Meaningful once
    * GumboRustPlugin has recorded the threads and datatypes with contracts. */
  @strictpure def hasWork(symbolTable: SymbolTable, store: Store): B =
    GumboRustPlugin.getThreadsWithContracts(store).nonEmpty ||
      GumboRustPlugin.getCThreadsWithContracts(store).nonEmpty ||
      GumboRustPlugin.getDatatypesWithContracts(store).nonEmpty ||
      GumboRustPlugin.getGclLibraryAnnexes(symbolTable).nonEmpty

  /** The contributions once the plugin has run, or none -- an empty set -- once it is known
    * that it never will: with no contracts anywhere it stores nothing, and a consumer that
    * also serves compositions (ContractObserverPlugin) must not wait for it forever. */
  @strictpure def contractsOrNone(symbolTable: SymbolTable, store: Store): Option[GumboXContributions] =
    if (getGumboXContributions(store).nonEmpty) getGumboXContributions(store)
    else if (GumboRustPlugin.getGumboRustContributions(store).nonEmpty && !hasWork(symbolTable, store))
      Some(DefaultGumboXContributions(Map.empty, Map.empty))
    else None()

  @pure def generateGumboxModuleContent(contribs: GumboXComponentContributions): ST = {
    var entries: ISZ[ST] = ISZ()

    entries = entries ++ (for (m <- contribs.gumboMethods) yield m.prettyST)

    entries = entries ++ (for (values <- contribs.integrationConstraints.values;
                               v <- values) yield v.prettyST)

    entries = entries ++ (for (i <- contribs.initializeContributions.IEP_Guarantee) yield i.prettyST)
    entries = entries ++ (for (f <- contribs.initializeContributions.IEP_Post_DInvFailure.toIS ++
      contribs.initializeContributions.IEP_Post_Failing.toIS) yield f.prettyST)

    entries = entries ++ (for (a <- contribs.computeContributions.CEP_T_Assum__methods) yield a.prettyST)
    if (contribs.computeContributions.CEP_Pre.nonEmpty) {
      entries = entries :+ contribs.computeContributions.CEP_Pre.get.prettyST
    }
    if (contribs.computeContributions.CEP_Pre_StateDInv.nonEmpty) {
      entries = entries :+ contribs.computeContributions.CEP_Pre_StateDInv.get.prettyST
    }
    if (contribs.computeContributions.CEP_Pre_InputsDInv.nonEmpty) {
      entries = entries :+ contribs.computeContributions.CEP_Pre_InputsDInv.get.prettyST
    }
    entries = entries ++ (for (f <- contribs.computeContributions.CEP_Pre_DInvFailure.toIS ++
      contribs.computeContributions.CEP_Pre_State_DInvFailure.toIS ++
      contribs.computeContributions.CEP_Pre_Failing.toIS) yield f.prettyST)

    entries = entries ++ (for (g <- contribs.computeContributions.CEP_T_Guar__methods) yield g.prettyST)
    entries = entries ++ (for (c <- contribs.computeContributions.CEP_T_Case__methods) yield c.prettyST)

    if (contribs.computeContributions.CEP_Post.nonEmpty) {
      entries = entries :+ contribs.computeContributions.CEP_Post.get.prettyST
    }
    entries = entries ++ (for (f <- contribs.computeContributions.CEP_Post_DInvFailure.toIS ++
      contribs.computeContributions.CEP_Post_Failing.toIS) yield f.prettyST)

    return st"""${CommentTemplate.doNotEditComment_slash}
               |
               |use ${CRustTypePlugin.usePath};
               |
               |${GumboRustUtil.RustImplicationMacros}
               |
               |${(entries, "\n\n")}
               |"""
  }

  @pure def generateMonitorContainerContent(threadId: String, contribs: GumboXComponentContributions): ST = {
    val preParams = GumboXRustUtil.sortParams(contribs.computeContributions.CEP_Pre_Params)
    val postParams = GumboXRustUtil.sortParams(
      contribs.computeContributions.CEP_Post_Params.filter(p =>
        p.kind == GumboXRustUtil.SymbolKind.StateVar || p.isOutPort))

    // event/event-data port params are optional (Option<T>) -- matching the getters and the
    // GUMBOX CEP_Pre/Post signatures; state-var params are plain
    val preFields: ISZ[ST] = for (p <- preParams) yield
      st"pub ${p.name}: ${if (p.isOptional) st"Option<${p.langType}>" else st"${p.langType}"},"
    val postFields: ISZ[ST] = for (p <- postParams) yield
      st"pub ${p.name}: ${if (p.isOptional) st"Option<${p.langType}>" else st"${p.langType}"},"

    return st"""${CommentTemplate.doNotEditComment_slash}
               |
               |use ${CRustTypePlugin.usePath};
               |use vstd::prelude::*;
               |
               |verus! {
               |
               |  #[repr(C)]
               |  #[derive(Debug, Clone, Copy, PartialEq, Eq)]
               |  pub struct PreState_${threadId} {
               |    ${(preFields, "\n")}
               |  }
               |
               |  #[repr(C)]
               |  #[derive(Debug, Clone, Copy, PartialEq, Eq)]
               |  pub struct PostState_${threadId} {
               |    ${(postFields, "\n")}
               |  }
               |
               |}
               |"""
  }

  /** Generate the proptest fn-parameter binding for a tuple strategy.
    * Proptest only implements Strategy for tuples up to 12 elements.
    * When the number of parameters exceeds 12, the tuple is split into
    * chunks of at most 10 and nested so each inner tuple stays within the limit.
    */
  @pure def makeProptestTupleApp(names: ISZ[String], stratNames: ISZ[String]): ST = {
    val maxFlatSize: Z = 12
    if (names.size <= maxFlatSize) {
      return st"""(${(names, ", ")})
                 |    in (${(stratNames, ", ")})"""
    }
    val chunkSize: Z = 10
    var nameChunks: ISZ[ISZ[String]] = ISZ()
    var stratChunks: ISZ[ISZ[String]] = ISZ()
    var i: Z = 0
    while (i < names.size) {
      val end: Z = if (i + chunkSize < names.size) i + chunkSize else names.size
      nameChunks = nameChunks :+ ops.ISZOps(names).slice(i, end)
      stratChunks = stratChunks :+ ops.ISZOps(stratNames).slice(i, end)
      i = i + chunkSize
    }
    val nameParts: ISZ[ST] = for (chunk <- nameChunks) yield st"(${(chunk, ", ")})"
    val stratParts: ISZ[ST] = for (chunk <- stratChunks) yield st"(${(chunk, ", ")})"
    return st"""(
               |  ${(nameParts, ",\n")}
               |) in (
               |  ${(stratParts, ",\n")}
               |)"""
  }
}

@sig trait GumboXContributions extends StoreValue {
  /** Rust threads: the predicates are also woven into the thread's own crate. */
  @pure def componentContributions: Map[ThreadIdPath, GumboXComponentContributions]

  /** C threads (GumboRustPlugin.getCThreadsWithContracts): only the executable predicates,
    * for the run-time checks in crates/observers; there is no crate to put anything else in. */
  @pure def cComponentContributions: Map[ThreadIdPath, GumboXComponentContributions]

  /** Every thread whose contracts can be checked at run time, whatever its language. */
  @strictpure def allComponentContributions: Map[ThreadIdPath, GumboXComponentContributions] =
    componentContributions ++ cComponentContributions.entries
}

@datatype class DefaultGumboXContributions(val componentContributions: Map[ThreadIdPath, GumboXComponentContributions],
                                           val cComponentContributions: Map[ThreadIdPath, GumboXComponentContributions]) extends GumboXContributions

object GumboXComponentContributions {
  @strictpure def empty: GumboXComponentContributions = GumboXComponentContributions(
    Map.empty,
    GumboXInitializeContributions.empty,
    GumboXComputeContributions.empty,
    ISZ(),
    ISZ())
}

object GumboXInitializeContributions {
  @strictpure def empty: GumboXInitializeContributions =
    GumboXInitializeContributions(IEP_Post_Params = ISZ(), IEP_Guarantee = ISZ(), IEP_Post_DInvFailure = None(),
      IEP_Post_Failing = None())
}

@datatype class GumboXInitializeContributions(val IEP_Post_Params: ISZ[GGParam],
                                              val IEP_Guarantee: ISZ[RAST.Fn],
                                              // plan step 7: names IEP-Post's first D-Inv failure for the harness
                                              val IEP_Post_DInvFailure: Option[RAST.Fn],
                                              // the parts of IEP-Post that are false, for the harness's and the
                                              // observers' messages (GumboXRustPlugin.failingFn)
                                              val IEP_Post_Failing: Option[RAST.Fn])

/** One part of a GUMBOX contract, for `<contract>_failing` (GumboXRustPlugin.failingFn): its name in a
  * message (`guarantee <id>`, `integration assume <id> on <port>`, ..) and the call that evaluates it */
@datatype class GumboXContractPart(val name: String, val call: ST)

/** Parts of a contract that it evaluates together: all of them (`shortCircuit` false: the contract binds
  * each with `let` or joins them with `&`), or up to the first false one (`shortCircuit`: an `&&` chain).
  * The groups themselves are joined with `&&`: a group with a false part is the last one evaluated. */
@datatype class GumboXPartGroup(val parts: ISZ[GumboXContractPart], val shortCircuit: B)

object GumboXComputeContributions {
  @strictpure def empty: GumboXComputeContributions = GumboXComputeContributions(
    CEP_T_Assum__methods = ISZ(), CEP_T_Guar__methods = ISZ(), CEP_T_Case__methods = ISZ(),
    CEP_Pre_Params = ISZ(), CEP_Pre = None(), CEP_Post_Params = ISZ(), CEP_Post = None(),
    CEP_Pre_StateDInv = None(), CEP_Pre_InputsDInv = None(),
    CEP_Pre_DInvFailure = None(), CEP_Pre_State_DInvFailure = None(), CEP_Post_DInvFailure = None(),
    CEP_Pre_Failing = None(), CEP_Post_Failing = None())
}

@datatype class GumboXComputeContributions(val CEP_T_Assum__methods: ISZ[RAST.Fn],
                                           val CEP_T_Guar__methods: ISZ[RAST.Fn],
                                           val CEP_T_Case__methods: ISZ[RAST.Fn],

                                           val CEP_Pre_Params: ISZ[GGParam],
                                           val CEP_Pre: Option[RAST.Fn],

                                           val CEP_Post_Params: ISZ[GGParam],
                                           val CEP_Post: Option[RAST.Fn],

                                           // plan step 5: the D-Inv of the pre-state state variables, apart from
                                           // CEP_Pre so that the test scheduler's CEP_Pre check (whose failure
                                           // blames the sender) doesn't include it; a harness that generates the
                                           // state variables rejects on it, one that takes them from initialize
                                           // fails on it
                                           val CEP_Pre_StateDInv: Option[RAST.Fn],

                                           // plan step 5 (implementation review): the D-Inv of the in ports and
                                           // the pre-state state variables together, for the runtime observers,
                                           // which don't evaluate CEP_Post on inputs that broke them
                                           val CEP_Pre_InputsDInv: Option[RAST.Fn],

                                           // plan step 7: name the first D-Inv failure of CEP-Pre's in ports, of
                                           // the pre-state state variables and of CEP-Post's values, for the harness
                                           val CEP_Pre_DInvFailure: Option[RAST.Fn],
                                           val CEP_Pre_State_DInvFailure: Option[RAST.Fn],
                                           val CEP_Post_DInvFailure: Option[RAST.Fn],

                                           // the parts of CEP-Pre and of CEP-Post that are false, for the
                                           // harness's and the observers' messages (GumboXRustPlugin.failingFn)
                                           val CEP_Pre_Failing: Option[RAST.Fn],
                                           val CEP_Post_Failing: Option[RAST.Fn])

@datatype class GumboXComponentContributions(val integrationConstraints: Map[PortIdPath, ISZ[RAST.Fn]],

                                             // init contributions
                                             val initializeContributions: GumboXInitializeContributions,

                                             // compute contributions
                                             val computeContributions: GumboXComputeContributions,

                                             //
                                             val gumboMethods: ISZ[RAST.Fn],

                                             val cb_apis: ISZ[RAST.Item])


@sig trait GumboXRustPlugin extends MicrokitPlugin with MicrokitFinalizePlugin {

  @strictpure def haveHandled(store: Store): B = store.contains(GumboXRustPlugin.KEY_GumboXPlugin)

  @strictpure def alreadyFinalized(store: Store): B = store.contains(s"FINALIZED_${name}")

  @strictpure override def canHandle(model: Aadl, options: HamrCli.CodegenOption, types: AadlTypes, symbolTable: SymbolTable, store: Store, reporter: Reporter): B =
    options.platform == CodegenHamrPlatform.Microkit &&
      !isDisabled(store) &&
      !haveHandled(store) &&
      CRustTypePlugin.hasCRustTypeProvider(store) &&
      CRustTestingPlugin.getCRustTestingContributions(store).nonEmpty &&
      // gumbo rust plugin provides datatype invariant rust methods
      GumboRustPlugin.getGumboRustContributions(store).nonEmpty &&
      GumboXRustPlugin.hasWork(symbolTable, store)

  @pure override def canFinalizeMicrokit(model: Aadl, options: HamrCli.CodegenOption, types: AadlTypes, symbolTable: SymbolTable, store: Store, reporter: Reporter): B = {
    return (
      options.platform == HamrCli.CodegenHamrPlatform.Microkit &&
        !reporter.hasError &&
        !isDisabled(store) &&
        !alreadyFinalized(store) &&
        GumboXRustPlugin.getGumboXContributions(store).nonEmpty &&
        // will need to add the gumboX module to the bridge's mod.rs file
        CRustApiPlugin.getCRustApiContributions(store).nonEmpty)
  }

  @pure override def handle(model: Aadl, options: HamrCli.CodegenOption,
                            types: AadlTypes, symbolTable: SymbolTable, store: Store, reporter: Reporter): (Store, ISZ[Resource]) = {
    var resources: ISZ[Resource] = ISZ()
    var localStore = store
    val crustTypeProvider = CRustTypePlugin.getCRustTypeProvider(localStore).get

    var testingContributions = CRustTestingPlugin.getCRustTestingContributions(localStore).get.testingContributions

    val datatypesWithContracts = GumboRustPlugin.getDatatypesWithContracts(localStore)
    val componentsWithContracts = GumboRustPlugin.getThreadsWithContracts(localStore)

    val datatypeInvariants = GumboRustPlugin.getGumboRustContributions(localStore).get.datatypeInvariants
    var items: Map[ThreadIdPath, GumboXComponentContributions] = Map.empty

    var libraryAnnexes: Map[String, GumboRustPlugin.LibraryAnnex] = GumboRustPlugin.getGumboRustContributions(localStore).get.getTheLibraryAnnexes

    for(gclLib <- GumboRustPlugin.getGclLibraryAnnexes(symbolTable)) {
      assert(gclLib.name.size == 2 && gclLib.name(1) == "GUMBO__Library", gclLib.name.string)
      val name = gclLib.name(0)

      val (rustItems, verusDeveloperItems): (ISZ[RAST.Item], ISZ[RAST.Item]) =
        handleGclLibrary(gclLib, options, symbolTable, types, store, reporter)

      val libAnnex: GumboRustPlugin.LibraryAnnex = libraryAnnexes.get(name).get

      libraryAnnexes = libraryAnnexes + name ~> libAnnex(
        rustItems = libAnnex.rustItems ++ rustItems,
        verusDeveloperItems = libAnnex.verusDeveloperItems ++ verusDeveloperItems
      )
    }

    for (thread <- symbolTable.getThreads()
         if MicrokitUtil.isRusty(thread) && !StoreUtil.isSynthetic(thread.path, localStore)) {

      assert(!items.contains(thread.path), "Not expecting anyone else to have made gumbox contributions up to this point")

      if (datatypesWithContracts.nonEmpty || ops.ISZOps(componentsWithContracts).contains(thread.path)) {
        val threadId = MicrokitUtil.getComponentIdPath(thread)

        val subclauseInfoOpt = GumboRustUtil.getGumboSubclauseOpt(thread.path, symbolTable)

        val integrationConstraints = processIntegrationConstraints(thread, subclauseInfoOpt, options, crustTypeProvider, types, localStore, reporter)

        val initializeContributions = processInitialize(thread, datatypeInvariants, integrationConstraints, subclauseInfoOpt, options, crustTypeProvider, types, localStore, reporter)

        val computeContributions = processCompute(thread, datatypeInvariants, integrationConstraints, subclauseInfoOpt, options, crustTypeProvider, types, localStore, reporter)

        val (verusMethods, developerUifMethods) = processGumboSubclauseMethods(thread, subclauseInfoOpt, options, crustTypeProvider, types, localStore, reporter)

        val (cb_api_Entries, test_api_Entries, gumboTestModEntries) = buildGumboxTestMethods(thread, initializeContributions, computeContributions, subclauseInfoOpt, options, crustTypeProvider, types, localStore, reporter)

        val existingTestingContributions = testingContributions.get(thread.path).get

        val updatedTestingApis = updatePuttersWithStateVars(existingTestingContributions.testApiEntries ++ test_api_Entries, computeContributions)

        val updatedUtilModEntries = existingTestingContributions.utilModEntries :+
          RAST.Mod(RAST.Visibility.Public, RAST.IdentString(s"cb_apis")) :+
          RAST.Mod(RAST.Visibility.Public, RAST.IdentString(s"generators"))

        localStore = CRustComponentStoreUtil.addBridgeModule(
          thread = thread.path,
          mod = RAST.Mod(RAST.Visibility.Public, RAST.IdentString(s"${threadId}_GUMBOX")),
          store = localStore)

        testingContributions = testingContributions + thread.path ~>
          existingTestingContributions(
            utilModEntries = updatedUtilModEntries,
            testsEntries = existingTestingContributions.testsEntries ++ gumboTestModEntries,
            testApiEntries = updatedTestingApis)

        items = items + thread.path ~> GumboXComponentContributions(
          integrationConstraints = integrationConstraints,
          initializeContributions = initializeContributions,
          computeContributions = computeContributions,
          gumboMethods = verusMethods,
          cb_apis = cb_api_Entries)


        if (developerUifMethods.nonEmpty) {
          val componentContributions = CRustComponentPlugin.getCRustComponentContributions(localStore)
          var threadContributions = componentContributions.componentContributions.get(thread.path).get

          val uifs: ISZ[RAST.Item] = if (options.verusAttributeSyntax) {
            // the developerUifMethods will contain 'exec' keyword so need to be in the verus macro
            ISZ(RAST.MacCall(macName = "verus", items = developerUifMethods.asInstanceOf[ISZ[RAST.Item]]))
          } else {
            developerUifMethods.asInstanceOf[ISZ[RAST.Item]]
          }

          threadContributions = threadContributions(
            moduleLevelEntries = threadContributions.moduleLevelEntries ++ uifs)

          localStore = CRustComponentPlugin.putComponentContributions(
            componentContributions.replaceComponentContributions(
              componentContributions.componentContributions + thread.path ~>
                threadContributions),
            localStore)
        }
      }
    }

    localStore = CRustTestingPlugin.putCRustTestingContributions(
      CRustTestingPlugin.CRustTestingContributions(testingContributions), localStore)

    localStore = GumboRustPlugin.putGumboRustContributions(
      GumboRustPlugin.getGumboRustContributions(localStore).get.setTheLibraryAnnexes(libraryAnnexes), localStore)

    // C threads: the same contract analysis, for the run-time checks only.  None of it
    // touches a thread crate -- no bridge module, test harness, cb_apis or developer UIFs.
    var cItems: Map[ThreadIdPath, GumboXComponentContributions] = Map.empty
    for (threadPath <- GumboRustPlugin.getCThreadsWithContracts(localStore)
         if !StoreUtil.isSynthetic(threadPath, localStore)) {
      val thread = symbolTable.componentMap.get(threadPath).get.asInstanceOf[AadlThread]
      val subclauseInfoOpt = GumboRustUtil.getGumboSubclauseOpt(thread.path, symbolTable)
      val integrationConstraints = processIntegrationConstraints(thread, subclauseInfoOpt, options, crustTypeProvider, types, localStore, reporter)
      val initializeContributions = processInitialize(thread, datatypeInvariants, integrationConstraints, subclauseInfoOpt, options, crustTypeProvider, types, localStore, reporter)
      val computeContributions = processCompute(thread, datatypeInvariants, integrationConstraints, subclauseInfoOpt, options, crustTypeProvider, types, localStore, reporter)
      val (verusMethods, _) = processGumboSubclauseMethods(thread, subclauseInfoOpt, options, crustTypeProvider, types, localStore, reporter)
      cItems = cItems + thread.path ~> GumboXComponentContributions(
        integrationConstraints = integrationConstraints,
        initializeContributions = initializeContributions,
        computeContributions = computeContributions,
        gumboMethods = verusMethods,
        cb_apis = ISZ())
    }

    return (GumboXRustPlugin.putGumboXContributions(DefaultGumboXContributions(items, cItems), localStore), resources)
  }

  @pure def handleGclLibrary(gclLib: GclAnnexLibInfo,
                             options: HamrCli.CodegenOption,
                             symbolTable: SymbolTable,
                             types: AadlTypes,
                             store: Store,
                             reporter: Reporter): (ISZ[RAST.Item], ISZ[RAST.Item]) = {
    val GclAnnexLibInfo(annex, name, gclSymbolTable) = gclLib
    var verusFuns: ISZ[RAST.Item] = ISZ()
    var developerSpecFuns: ISZ[RAST.Item] = ISZ()

    for(m <- annex.methods) {
      m match {
        case g: GclSpecMethod =>
          val (verusFun, developerFun) = GumboRustUtil.processGumboSpecMethod(
            m = g,

            owner = gclLib.name,
            optComponent = None(),
            isLibraryMethod = T,

            target = TargetLanguage.rust,
            options = options,

            aadlTypes = types,
            tp = CRustTypePlugin.getCRustTypeProvider(store).get,
            gclSymbolTable = gclSymbolTable,
            store = store,
            reporter = reporter
          )
          verusFuns = verusFuns :+ verusFun
          developerSpecFuns = developerSpecFuns :+ developerFun

        case g: GclBodyMethod =>
          verusFuns = verusFuns :+ GumboRustUtil.processGumboBodyMethod(
            m = g,

            owner = gclLib.name,
            optComponent = None(),
            isLibraryMethod = T,

            target = TargetLanguage.rust,
            options = options,

            aadlTypes = types,
            tp = CRustTypePlugin.getCRustTypeProvider(store).get,
            gclSymbolTable = gclSymbolTable,
            store = store,
            reporter = reporter)
      }
    }

    return (verusFuns, developerSpecFuns)
  }

  @pure def updatePuttersWithStateVars(testingApis: ISZ[RAST.Item], computeContributions: GumboXComputeContributions): ISZ[RAST.Item] = {
    val stateVars = computeContributions.CEP_Pre_Params.filter(p => p.kind == SymbolKind.StateVarPre)
    if (stateVars.isEmpty) {
      return testingApis
    } else {
      @pure def getItem(id: String): RAST.Item = {
        for (a <- testingApis) {
          a match {
            case s: RAST.StructDef if s.ident.string == id => return s
            case f: RAST.FnImpl if f.ident.string == id => return f
            case _ =>
          }
        }
        halt(s"Unexpected: didn't find $id")
      }

      @pure def putAfter(id: String, item: RAST.Item, items: ISZ[RAST.Item]): ISZ[RAST.Item] = {
        var ret: ISZ[RAST.Item] = ISZ()
        for (i <- items) {
          i match {
            case s: RAST.StructDef if s.ident.string == id => ret = ret :+ s :+ item
            case f: RAST.FnImpl if f.ident.string == id => ret = ret :+ f :+ item
            case _ => ret = ret :+ i
          }
        }
        return ret
      }

      val origStructContainer = getItem("PreStateContainer").asInstanceOf[RAST.StructDef]
      val origPutterViaContainer = getItem("put_concrete_inputs_container").asInstanceOf[RAST.FnImpl]
      val origPutter = getItem("put_concrete_inputs").asInstanceOf[RAST.FnImpl]

      var gsvFields = ISZ[RAST.Item]()
      var gsvPutterViaContainerBody = origPutterViaContainer.body.get.items
      var gsvPutterBody = origPutter.body.get.items
      var gsvPutterParams = ISZ[RAST.Param]()

      for (s <- stateVars) {
        gsvFields = gsvFields :+ RAST.StructField(
          visibility = RAST.Visibility.Public,
          isGhost = F,
          ident = RAST.IdentString(s.name),
          fieldType = RAST.TyPath(ISZ(ISZ(s.typeNameProvider.qualifiedRustName)), None()))

        gsvPutterViaContainerBody = RAST.BodyItemST(st"put_${s.originName}(container.${s.name});") +: gsvPutterViaContainerBody

        gsvPutterBody = RAST.BodyItemST(st"put_${s.originName}(${s.name});") +: gsvPutterBody

        gsvPutterParams = gsvPutterParams :+ RAST.ParamImpl(ident = RAST.IdentString(s.name),
          kind = RAST.TyPath(ISZ(ISZ(s.typeNameProvider.qualifiedRustName)), None()))
      }

      // copy the original container and add the GUMBO state vars to it
      val gsvStructContainer = origStructContainer(
        comments = ISZ(RAST.CommentRustDoc(ISZ(st"container for component's incoming port values and GUMBO state variables"))),
        ident = RAST.IdentString("PreStateContainer_wGSV"),
        items = gsvFields ++ origStructContainer.items)

      // copy the original putter via container and add the updated body to it
      val gsvPutterContainer = origPutterViaContainer(
        comments = ISZ(RAST.CommentRustDoc(ISZ(st"setter for component's incoming port values and GUMBO state variables"))),
        sig = origPutterViaContainer.sig(
          ident = RAST.IdentString("put_concrete_inputs_container_wGSV"),
          fnDecl = origPutterViaContainer.sig.fnDecl(
            inputs = ISZ(RAST.ParamImpl(
              ident = RAST.IdentString("container"),
              kind = RAST.TyPath(ISZ(ISZ("PreStateContainer_wGSV")), None())))
          )
        ),
        body = Some(RAST.MethodBody(gsvPutterViaContainerBody)))

      // copy the original put_concrete_inputs and add the GUMBO state var params and body items to it
      val gsvPutter = origPutter(
        comments = ISZ(RAST.CommentRustDoc(ISZ(st"setter for component's incoming port values and GUMBO state variables"))),
        sig = origPutter.sig(
          ident = RAST.IdentString("put_concrete_inputs_wGSV"),
          fnDecl = origPutter.sig.fnDecl(inputs = gsvPutterParams ++ origPutter.sig.fnDecl.inputs)),
        body = Some(RAST.MethodBody(gsvPutterBody))
      )

      var ret = testingApis
      ret = putAfter("PreStateContainer", gsvStructContainer, testingApis)
      ret = putAfter("put_concrete_inputs_container", gsvPutterContainer, ret)
      ret = putAfter("put_concrete_inputs", gsvPutter, ret)

      return ret
    }
  }

  @pure def processGumboSubclauseMethods(thread: AadlThread,
                                         subclauseInfoOpt: Option[GclAnnexClauseInfo],
                                         options: HamrCli.CodegenOption,
                                         crustTypeProvider: CRustTypeProvider,
                                         types: AadlTypes,
                                         store: Store,
                                         reporter: Reporter): (ISZ[RAST.Fn], ISZ[RAST.Fn]) = {
    subclauseInfoOpt match {
      case Some(c) =>
        var verusFuns: ISZ[RAST.Fn] = ISZ()
        var developerUifFuns: ISZ[RAST.Fn] = ISZ()
        for (m <- c.annex.methods) {
          m match {
            case g: GclSpecMethod =>
              val (verusFunction, developerUifFun) = GumboRustUtil.processGumboSpecMethod(
                m = g,

                owner = thread.classifier,
                optComponent = Some(thread),
                isLibraryMethod = F,

                target = TargetLanguage.rust,
                options = options,

                aadlTypes = types,
                tp = crustTypeProvider,
                gclSymbolTable = c.gclSymbolTable,
                store = store,
                reporter = reporter)

              verusFuns = verusFuns :+ verusFunction
              developerUifFuns = developerUifFuns :+ developerUifFun

            case g: GclBodyMethod =>
              verusFuns = verusFuns :+ GumboRustUtil.processGumboBodyMethod(
                m = g,

                owner = thread.classifier,
                optComponent = Some(thread),
                isLibraryMethod = F,

                target = TargetLanguage.rust,
                options = options,

                aadlTypes = types,
                tp = crustTypeProvider,
                gclSymbolTable = c.gclSymbolTable,
                store = store,
                reporter = reporter)
          }
        }
        return (verusFuns, developerUifFuns)
      case _ => return (ISZ(), ISZ())
    }
  }

  @pure def processIntegrationConstraints(thread: AadlThread,
                                          subclauseInfoOpt: Option[GclAnnexClauseInfo],
                                          options: HamrCli.CodegenOption,
                                          crustTypeProvider: CRustTypeProvider,
                                          types: AadlTypes,
                                          store: Store,
                                          reporter: Reporter): Map[PortIdPath, ISZ[RAST.Fn]] = {
    var ret: Map[PortIdPath, ISZ[RAST.Fn]] = Map.empty

    subclauseInfoOpt match {
      case Some(GclAnnexClauseInfo(_, gclSymbolTable)) =>
        for (port <- thread.getPorts() if gclSymbolTable.integrationMap.contains(port)) {
          val (aadlType, portDescription) = GumboXRustUtil.getPortInfo(port)
          val typeNameProvider = crustTypeProvider.getTypeNameProvider(aadlType)

          val clause = gclSymbolTable.integrationMap.get(port).get
          val rewrittenExp = SlangExpUtil.rewriteExp(
            rexp = clause.exp,

            owner = thread.classifier,
            optComponent = Some(thread),
            context = Context.integration_constraint,

            // integration GclGuarantees become verus requires clauses and
            // integration GclAssumes become verus ensures clauses
            inRequires = clause.isInstanceOf[GclAssume],
            inEnsures = F,

            target = TargetLanguage.rust,
            tp = crustTypeProvider,
            aadlTypes = types,
            store = store,
            reporter = reporter)

          val (i_name, i_assum_guard_name) = GumboXRustUtil.createIntegrationMethodName(port)
          clause match {

            case i: GclAssume =>
              val param = RAST.ParamImpl(
                ident = RAST.IdentString(port.identifier),
                kind = RAST.TyPath(ISZ(typeNameProvider.qualifiedRustNameS), Some(aadlType.classifier)))

              val I_Assum = RAST.FnImpl(
                comments = ISZ(RAST.CommentST(
                  st"""/** I-Assm: Integration constraint on ${thread.identifier}'s incoming $portDescription port ${port.identifier}
                      |  *
                      |  * assume ${i.id}
                      |  ${GumboRustUtil.processDescriptor(i.descriptor, "*   ")}
                      |  */""")),
                sig = RAST.FnSig(
                  ident = RAST.IdentString(i_name),
                  fnDecl = RAST.FnDecl(
                    inputs = ISZ(param),
                    outputs = RAST.FnRetTyImpl(MicrokitTypeUtil.rustBoolType)),
                  verusHeader = None(), fnHeader = RAST.FnHeader(F), generics = None()),
                attributes = ISZ(), visibility = RAST.Visibility.Public,
                verusAttributeSyntax = options.verusAttributeSyntax, contract = None(),
                body = Some(RAST.MethodBody(ISZ(RAST.BodyItemST(rewrittenExp)))),
                meta = ISZ(RAST.MetaOrigin(port.path)))

              if (port.isInstanceOf[AadlDataPort]) {
                ret = ret + port.path ~> ISZ(I_Assum)
              } else {

                val I_Assum_Guar = I_Assum(
                  sig = I_Assum.sig (
                    ident = RAST.IdentString(i_assum_guard_name),
                    fnDecl = I_Assum.sig.fnDecl(
                      inputs = ISZ(param(kind = RAST.TyPath(ISZ(ISZ("Option"), typeNameProvider.qualifiedRustNameS), Some(aadlType.classifier))))
                    )
                  ),
                  body = Some(RAST.MethodBody(ISZ(RAST.BodyItemST(
                    st"""implies!(
                        |  ${port.identifier}.is_some(),
                        |  $i_name(${port.identifier}.unwrap())
                        |)"""
                  ))))
                )

                ret = ret + port.path ~> ISZ(I_Assum, I_Assum_Guar)
              }
            case i: GclGuarantee =>
              val param = RAST.ParamImpl(
                ident = RAST.IdentString(port.identifier),
                kind = RAST.TyPath(ISZ(typeNameProvider.qualifiedRustNameS), Some(aadlType.classifier)))

              val I_Guar = RAST.FnImpl(
                comments = ISZ(RAST.CommentST(
                  st"""/** I-Guar: Integration constraint on ${thread.identifier}'s outgoing $portDescription port ${port.identifier}
                      |  *
                      |  * guarantee ${i.id}
                      |  ${GumboRustUtil.processDescriptor(i.descriptor, "*  ")}
                      |  */""")),
                sig = RAST.FnSig(
                  ident = RAST.IdentString(i_name),
                  fnDecl = RAST.FnDecl(
                    inputs = ISZ(param),
                    outputs = RAST.FnRetTyImpl(MicrokitTypeUtil.rustBoolType)),
                  verusHeader = None(), fnHeader = RAST.FnHeader(F), generics = None()),
                attributes = ISZ(), visibility = RAST.Visibility.Public,
                verusAttributeSyntax = options.verusAttributeSyntax, contract = None(),
                body = Some(RAST.MethodBody(ISZ(RAST.BodyItemST(rewrittenExp)))),
                meta = ISZ(RAST.MetaOrigin(port.path)))

              if (port.isInstanceOf[AadlDataPort]) {
                ret = ret + port.path ~> ISZ(I_Guar)
              } else {

                val I_Guar_Guard = I_Guar(
                  sig = I_Guar.sig(
                    ident = RAST.IdentString(i_assum_guard_name),
                    fnDecl = I_Guar.sig.fnDecl(
                      inputs = ISZ(param(kind = RAST.TyPath(
                        ISZ(ISZ("Option"), typeNameProvider.qualifiedRustNameS), Some(aadlType.classifier))))
                    )
                  ),
                  body = Some(RAST.MethodBody(ISZ(RAST.BodyItemST(
                    st"""implies!(
                        |  ${port.identifier}.is_some(),
                        |  $i_name(${port.identifier}.unwrap())
                        |)"""))))
                )

                ret = ret + port.path ~> ISZ(I_Guar, I_Guar_Guard)
              }
            case _ => halt("Infeasible")
          }
        }
      case _ =>
    }
    return ret
  }

  // Plan step 5: the D-Inv checks of the params of the given kinds, through data_inv_exec's
  // verified checkers (D_Inv_Guard_<T> for an optional, i.e. event data port, param)
  @pure def dInvChecks(params: ISZ[GGParam], kinds: ISZ[SymbolKind.Type], types: AadlTypes,
                       crustTypeProvider: CRustTypeProvider, store: Store): ISZ[ST] = {
    var ret: ISZ[ST] = ISZ()
    for (p <- params if ops.ISZOps(kinds).contains(p.kind)) {
      types.getTypeByPathOpt(p.aadlType) match {
        case Some(t) =>
          GumboRustDInvContracts.dInvOf(t, crustTypeProvider, store) match {
            case Some(info) =>
              val checker: String =
                if (p.isOptional) GumboRustDataInvExec.guardCheckerPath(info)
                else GumboRustDataInvExec.checkerPath(info)
              ret = ret :+ st"$checker(${p.name})"
            case _ =>
          }
        case _ =>
      }
    }
    return ret
  }

  // How a test message names a GUMBOX param
  @pure def dInvValueName(p: GGParam): String = {
    if (p.isStateVar) {
      return s"state variable ${p.originName}"
    } else if (p.isInPort) {
      return s"in port ${p.originName}"
    } else {
      return s"out port ${p.originName}"
    }
  }

  // Plan step 7 (O7): a companion of a GUMBOX site that checks D-Inv, for the test harness's
  // messages: the first of the site's params of the given kinds that breaks its type's data
  // invariant, named, with data_inv_exec's DInvFailure (clause, field, indices); None if none.
  // None (no fn) when no such param has a D-Inv type.
  @pure def dInvFailureFn(name: String, site: String, params: ISZ[GGParam], kinds: ISZ[SymbolKind.Type], types: AadlTypes,
                          crustTypeProvider: CRustTypeProvider, store: Store, options: HamrCli.CodegenOption): Option[RAST.Fn] = {
    var ps: ISZ[GGParam] = ISZ()
    var checks: ISZ[ST] = ISZ()
    for (p <- params if ops.ISZOps(kinds).contains(p.kind)) {
      types.getTypeByPathOpt(p.aadlType) match {
        case Some(t) =>
          GumboRustDInvContracts.dInvOf(t, crustTypeProvider, store) match {
            case Some(info) =>
              ps = ps :+ p
              val finder = GumboRustDataInvExec.failurePath(info)
              val what = dInvValueName(p)
              checks = checks :+ (
                if (p.isOptional)
                  st"""if let Some(v) = ${p.name} {
                      |  if let Some(f) = $finder(v) {
                      |    return Some(("$what", f));
                      |  }
                      |}"""
                else
                  st"""if let Some(f) = $finder(${p.name}) {
                      |  return Some(("$what", f));
                      |}""")
            case _ =>
          }
        case _ =>
      }
    }
    if (ps.isEmpty) {
      return None()
    }
    return Some(RAST.FnImpl(
      comments = ISZ(RAST.CommentST(
        st"""/** The first of $site's values that breaks its data invariant, for a test's message
            |  *
            |  ${(paramsToComment(ps), "\n")}
            |  */""")),
      sig = RAST.FnSig(
        ident = RAST.IdentString(name),
        fnDecl = RAST.FnDecl(
          inputs = for (p <- ps) yield p.toRustParam,
          outputs = RAST.FnRetTyImpl(RAST.TyFixMe(st"Option<(&'static str, ${GumboRustDataInvExec.crateName}::DInvFailure)>"))),
        verusHeader = None(), fnHeader = RAST.FnHeader(F), generics = None()),
      attributes = ISZ(), visibility = RAST.Visibility.Public, meta = ISZ(),
      verusAttributeSyntax = options.verusAttributeSyntax, contract = None(),
      body = Some(RAST.MethodBody(ISZ(RAST.BodyItemST(
        st"""${(checks, "\n")}
            |None"""))))))
  }

  // the call of a companion (_DInv_failure, _failing) with the harness's variables of the same names
  @pure def dInvFailureCall(fn: RAST.Fn): ST = {
    return st"GUMBOX::${fn.sig.ident.prettyST}(${(for (i <- fn.sig.fnDecl.inputs) yield i.ident.prettyST, ", ")})"
  }

  // a failed post-condition's message (plan step 7): the first value that breaks its D-Inv, if any,
  // else the false parts the `_failing` companion names (failingMessage), else `<what>: <fallback>`
  @pure def postFailure(failureOpt: Option[RAST.Fn], failingOpt: Option[RAST.Fn], what: String, fallback: String): ST = {
    val otherwise = failingMessage(failingOpt, what, fallback)
    failureOpt match {
      case Some(fn) =>
        return (
          st"""TestCaseError::Fail(match ${dInvFailureCall(fn)} {
              |  Some((what, f)) => format!("Postcondition failed: {} breaks {}", what, f),
              |  None => $otherwise,
              |}.into())""")
      case _ => return st"""TestCaseError::Fail($otherwise.into())"""
    }
  }

  // the state variables initialize left that break their D-Inv (plan step 7)
  @pure def stateAfterInitFailure(failureOpt: Option[RAST.Fn]): ST = {
    return postFailure(failureOpt, None(), "A state variable does not satisfy its data invariant after initialize", "")
  }

  // a generated input or state that breaks its D-Inv (plan step 7): rejected, naming the value and
  // clause without indices, so that proptest's count of rejections by reason groups them
  @pure def preDInvReject(failureOpt: Option[RAST.Fn]): Option[ST] = {
    failureOpt match {
      case Some(fn) =>
        return Some(
          st"""if let Some((what, f)) = ${dInvFailureCall(fn)} {
              |  return HarnessResult::RejectedDInv(format!("Precondition failed: {} breaks {}", what, f.without_indices()));
              |}""")
      case _ => return None()
    }
  }

  // The D-Inv checks as an early return, before anything else of the contract is evaluated on
  // values that may break them (plan step 5 review: the other parts may rely on the D-Inv)
  @pure def dInvEarlyReturn(checks: ISZ[ST], desc: String): ST = {
    return (
      st"""// D-Inv-Guard: $desc
          |if !(${(checks, " &&\n  ")}) {
          |  return false;
          |}""")
  }

  /** How a message names the integration constraint on `port`: `integration assume <id> on <port>` or
    * `integration guarantee <id> on <port>` */
  @pure def integrationPartName(subclauseInfoOpt: Option[GclAnnexClauseInfo], port: AadlPort): String = {
    subclauseInfoOpt match {
      case Some(GclAnnexClauseInfo(_, gclSymbolTable)) =>
        gclSymbolTable.integrationMap.get(port) match {
          case Some(a: GclAssume) => return s"integration assume ${a.id} on ${port.identifier}"
          case Some(g: GclGuarantee) => return s"integration guarantee ${g.id} on ${port.identifier}"
          case _ =>
        }
      case _ =>
    }
    return s"integration constraint on ${port.identifier}"
  }

  /** `<contract>_failing`, a companion of a GUMBOX contract for messages: the names of its parts that are
    * false, as `([&'static str; N], usize)` (N its number of parts: no allocation), evaluating exactly
    * the parts the contract evaluates, in its order, and stopping where it stops -- after the first
    * false part of a short-circuit group, after any group with a false part, and before any part when
    * a data invariant fails (`dInvChecks`, the contract's early return; its `_DInv_failure` companion
    * names that).  So it is false-free exactly when the contract holds, and it never evaluates a part
    * an earlier one guards (e.g. `x != 0` then `10 / x > 0`).  Its parameters are the contract's; its
    * locals are names none of them has (freshLocal). */
  @pure def failingFn(name: String, site: String, params: ISZ[GGParam], dInvChecks: ISZ[ST], groups: ISZ[GumboXPartGroup],
                      options: HamrCli.CodegenOption): RAST.Fn = {
    var n: Z = 0
    for (g <- groups) {
      n = n + g.parts.size
    }
    // the parts' calls name the parameters, so the locals are names no parameter has
    val names = freshLocal("failing_names", params)
    val count = freshLocal("failing_n", params)
    var body: ISZ[ST] = ISZ()
    if (n == 0) {
      body = body :+ st"([], 0)"
    } else {
      body = body :+
        st"""let mut $names: [&'static str; $n] = [""; $n];
            |let mut $count: usize = 0;"""
      if (dInvChecks.nonEmpty) {
        body = body :+
          st"""if !(${(dInvChecks, " &&\n  ")}) {
              |  return ($names, $count);
              |}"""
      }
      val nonEmptyGroups: ISZ[GumboXPartGroup] = for (g <- groups if g.parts.nonEmpty) yield g
      for (i <- 0 until nonEmptyGroups.size) {
        val g = nonEmptyGroups(i)
        val stop: String = if (g.shortCircuit) s" return ($names, $count);" else ""
        body = body :+ st"${(for (part <- g.parts) yield st"""if !${part.call} { $names[$count] = "${part.name}"; $count += 1;$stop }""", "\n")}"
        if (!g.shortCircuit && i < nonEmptyGroups.size - 1) {
          body = body :+ st"if $count > 0 { return ($names, $count); }"
        }
      }
      body = body :+ st"($names, $count)"
    }
    return RAST.FnImpl(
      comments = ISZ(RAST.CommentST(
        st"""/** The parts of $site that are false, for a message: those it evaluates, in its order, and none
            |  * when a data invariant fails (it stops there; its _DInv_failure companion names the value)
            |  *
            |  ${(paramsToComment(params), "\n")}
            |  */""")),
      sig = RAST.FnSig(
        ident = RAST.IdentString(name),
        fnDecl = RAST.FnDecl(
          inputs = for (p <- params) yield p.toRustParam,
          outputs = RAST.FnRetTyImpl(RAST.TyFixMe(st"([&'static str; $n], usize)"))),
        verusHeader = None(), fnHeader = RAST.FnHeader(F), generics = None()),
      attributes = ISZ(), visibility = RAST.Visibility.Public, meta = ISZ(),
      verusAttributeSyntax = options.verusAttributeSyntax, contract = None(),
      body = Some(RAST.MethodBody(ISZ(RAST.BodyItemST(st"${(body, "\n")}")))))
  }

  /** `base`, with underscores appended until no parameter has the name */
  @pure def freshLocal(base: String, params: ISZ[GGParam]): String = {
    var name = base
    var clash = T
    while (clash) {
      clash = F
      for (p <- params) {
        if (p.name == name) {
          clash = T
        }
      }
      if (clash) {
        name = s"${name}_"
      }
    }
    return name
  }

  /** `base`, with underscores appended until no parameter's name is it followed by digits: the prefix of
    * the combining contracts' `let <prefix>0: bool = ..` locals, which their later parts' arguments must
    * not see in place of a parameter (a state variable `r0` did) */
  @pure def freshPrefix(base: String, params: ISZ[GGParam]): String = {
    var prefix = base
    var clash = T
    while (clash) {
      clash = F
      val pre = conversions.String.toCis(prefix)
      for (p <- params) {
        val cis = conversions.String.toCis(p.name)
        if (cis.size > pre.size && ops.StringOps(p.name).startsWith(prefix)) {
          var digits = T
          for (i <- pre.size until cis.size) {
            if (!('0' <= cis(i) && cis(i) <= '9')) {
              digits = F
            }
          }
          if (digits) {
            clash = T
          }
        }
      }
      if (clash) {
        prefix = s"${prefix}_"
      }
    }
    return prefix
  }

  /** A harness message naming the false parts a `_failing` companion found, through cb_apis's
    * failing_message (as `self::failing_message`: the harness keeps each state variable in a local of
    * its name; the block binds `names` and `n` only after its arguments, which may name them, are
    * evaluated); `what: <fallback>` (`what` for an empty fallback) when the contract has no such
    * companion */
  @pure def failingMessage(failingOpt: Option[RAST.Fn], what: String, fallback: String): ST = {
    failingOpt match {
      case Some(fn) =>
        return st"""{ let (names, n) = ${dInvFailureCall(fn)}; self::failing_message("$what", &names[..n], "$fallback") }"""
      case _ =>
        if (fallback == "") {
          return st""""$what".to_string()"""
        }
        return st""""$what: $fallback".to_string()"""
    }
  }

  @pure def processInitialize(thread: AadlThread,
                              datatypeInvariants: Map[PortIdPath, ISZ[RAST.Fn]],
                              integrationConstraints: Map[PortIdPath, ISZ[RAST.Fn]],
                              subclauseInfoOpt: Option[GclAnnexClauseInfo],
                              options: HamrCli.CodegenOption,
                              crustTypeProvider: CRustTypeProvider,
                              types: AadlTypes,
                              store: Store,
                              reporter: Reporter): GumboXInitializeContributions = {

    var IEP_Guarantee: ISZ[RAST.Fn] = ISZ()
    // IEP-Guar's parts for initialize_IEP_Post_failing: an `&&` chain
    var guaranteeParts: ISZ[GumboXContractPart] = ISZ()
    var IEP_Guarantee_Params: Set[GGParam] = Set.empty[GGParam] ++
      GumboXRustUtil.outPortsToParams(thread, crustTypeProvider, store) ++
      GumboXRustUtil.stateVarsToParams(subclauseInfoOpt, F, types, crustTypeProvider)

    subclauseInfoOpt match {
      case Some(GclAnnexClauseInfo(GclSubclause(stateVars, _, _, Some(initializes), _, _, _, _), gclSymbolTable)) if initializes.guarantees.nonEmpty =>

        var combinedSpecCalls: ISZ[ST] = ISZ()

        for (guarantee <- initializes.guarantees) {

          val gg = GumboXRustUtil.rewriteToExpX(exp = guarantee.exp, thread = thread, types = types, stateVars = stateVars,
            slangTypesToAadlTypes = GclResolver.getSlangTypeToAadlType(store), crustTypeProvider = crustTypeProvider,
            bareStateVarsArePreState = F)
          val rewrittenExp = SlangExpUtil.rewriteExp(
            rexp = gg.exp,

            owner = thread.classifier,
            optComponent = Some(thread),
            context = Context.initialize_clause,

            inRequires = F,
            inEnsures = F,
            target = TargetLanguage.rust,

            tp = crustTypeProvider,
            aadlTypes = types,
            store = store,
            reporter = reporter)

          IEP_Guarantee_Params = IEP_Guarantee_Params ++ gg.params.elements
          val sortedParams = GumboXRustUtil.sortParams(gg.params.elements)

          val methodName = GumboXRustUtil.getInitializeGuaranteeMethodName(guarantee.id)

          combinedSpecCalls = combinedSpecCalls :+ st"$methodName(${(for (p <- sortedParams) yield p.name, ", ")})"
          guaranteeParts = guaranteeParts :+ GumboXContractPart(s"guarantee ${guarantee.id}", combinedSpecCalls(combinedSpecCalls.lastIndex))

          IEP_Guarantee = IEP_Guarantee :+ RAST.FnImpl(
            comments = ISZ(RAST.CommentST(
              st"""/** Initialize EntryPointContract
                  |  *
                  |  * guarantee ${guarantee.id}
                  |  ${GumboRustUtil.processDescriptor(guarantee.descriptor, "*   ")}
                  |  ${(GumboXRustUtil.paramsToComment(sortedParams), "\n")}
                  |  */""")),
            sig = RAST.FnSig(
              ident = RAST.IdentString(methodName),
              fnDecl = RAST.FnDecl(
                inputs = for (p <- sortedParams) yield p.toRustParam,
                outputs = RAST.FnRetTyImpl(MicrokitTypeUtil.rustBoolType)),
              verusHeader = None(), fnHeader = RAST.FnHeader(F), generics = None()),
            attributes = ISZ(), visibility = RAST.Visibility.Public,
            verusAttributeSyntax = options.verusAttributeSyntax, contract = None(),
            body = Some(RAST.MethodBody(ISZ(RAST.BodyItemST(GumboXRustUtil.presenceGuarded(rewrittenExp, gg.params.elements))))),
            meta = ISZ())
        }

        val sorted_IEP_Guar_Params = GumboXRustUtil.sortParams(IEP_Guarantee_Params.elements)

        // create IEP-Guar that calls the individual guarantee clauses
        val combinedInitializeMethodName = GumboXRustUtil.getInitialize_IEP_Guar_MethodName

        IEP_Guarantee = IEP_Guarantee :+ RAST.FnImpl(
          comments = ISZ(RAST.CommentST(
            st"""/** IEP-Guar: Initialize Entrypoint for ${thread.identifier}
                |  *
                |  ${(GumboXRustUtil.paramsToComment(sorted_IEP_Guar_Params), "\n")}
                |  */""")),
          sig = RAST.FnSig(
            ident = RAST.IdentString(combinedInitializeMethodName),
            fnDecl = RAST.FnDecl(
              inputs = for (p <- sorted_IEP_Guar_Params) yield p.toRustParam,
              outputs = RAST.FnRetTyImpl(MicrokitTypeUtil.rustBoolType)),
            verusHeader = None(), fnHeader = RAST.FnHeader(F), generics = None()),
          attributes = ISZ(), visibility = RAST.Visibility.Public,
          verusAttributeSyntax = options.verusAttributeSyntax, contract = None(),
          body = Some(RAST.MethodBody(ISZ(RAST.BodyItemST(st"${(combinedSpecCalls, " &&\n")}")))),
          meta = ISZ())
      case _ =>
    }

    var I_Guar_Guar_Params: Set[GGParam] = Set.empty
    var I_Guar_Guard: ISZ[ST] = ISZ()
    // I-Guar-Guard's parts: all evaluated (joined with `&`)
    var iGuarParts: ISZ[GumboXContractPart] = ISZ()

    { // integration constraints
      for (entry <- integrationConstraints.entries) {
        val port = thread.getPortByPath(entry._1).get
        // initializes clause so only care about outgoing ports
        if (GumboXRustUtil.isOutPort(port)) {
          val isEvent = !port.isInstanceOf[AadlDataPort]

          val method = entry._2(entry._2.lastIndex)

          val typ = MicrokitTypeUtil.getPortType(port)
          val param = GGPortParam(
            port = port,
            aadlType = typ.classifier,
            typeNameProvider = crustTypeProvider.getTypeNameProvider(typ))

          I_Guar_Guar_Params = I_Guar_Guar_Params + param
          I_Guar_Guard = I_Guar_Guard :+ st"${method.ident.prettyST}(${param.name})"
          iGuarParts = iGuarParts :+ GumboXContractPart(integrationPartName(subclauseInfoOpt, port), I_Guar_Guard(I_Guar_Guard.lastIndex))
        }
      }
    }


    val IEP_Post_Params: Set[GGParam] = I_Guar_Guar_Params ++ IEP_Guarantee_Params.elements
    val sorted_IEP_Post_Params = GumboXRustUtil.sortParams(IEP_Post_Params.elements)

    val D_Inv_Guards: ISZ[ST] = dInvChecks(sorted_IEP_Post_Params,
      ISZ(SymbolKind.StateVar, SymbolKind.ApiVarOutData, SymbolKind.ApiVarOutEventData), types, crustTypeProvider, store)

    // create IEP-Post that:
    //   - calls I-Guar-Guard for each of the output ports of the component
    //   - calls D-Inv-Guard for each datatype associated with the output ports
    //   - calls IEP-Guard

    var bodySegments: ISZ[ST] = ISZ()
    if (I_Guar_Guard.nonEmpty) {
      bodySegments = bodySegments :+
        st"""// I-Guar-Guard: Integration constraints for ${thread.identifier}'s outgoing ports"
            |${(I_Guar_Guard, " &\n")}"""
    }
    if (IEP_Guarantee.nonEmpty) {
      // call the iep_guar method
      assert(IEP_Guarantee.size >= 2)
      val iep_guar_method = IEP_Guarantee(IEP_Guarantee.lastIndex)

      bodySegments = bodySegments :+
        st"${iep_guar_method.ident.prettyST}(${(for (p <- iep_guar_method.sig.fnDecl.inputs) yield p.ident.prettyST, ", ")})"
    }

    if (bodySegments.nonEmpty || D_Inv_Guards.nonEmpty) {
      val dInvOpt: Option[ST] =
        if (D_Inv_Guards.nonEmpty) Some(dInvEarlyReturn(D_Inv_Guards,
          s"Datatype invariants for the types associated with ${thread.identifier}'s state variables and outgoing ports"))
        else None()
      val rest: ST = if (bodySegments.nonEmpty) st"""${(bodySegments, "&& \n\n")}""" else st"true"
      val iepPostMethodName = GumboXRustUtil.getInitialize_IEP_Post_MethodName
      IEP_Guarantee = IEP_Guarantee :+ RAST.FnImpl(
        comments = ISZ(RAST.CommentST(
          st"""/** IEP-Post: Initialize Entrypoint Post-Condition
              |  *
              |  ${(paramsToComment(sorted_IEP_Post_Params), "\n")}
              |  */""")),
        sig = RAST.FnSig(
          ident = RAST.IdentString(iepPostMethodName),
          fnDecl = RAST.FnDecl(
            inputs = for (p <- sorted_IEP_Post_Params) yield p.toRustParam,
            outputs = RAST.FnRetTyImpl(MicrokitTypeUtil.rustBoolType)),
          verusHeader = None(), fnHeader = RAST.FnHeader(F), generics = None()),
        attributes = ISZ(), visibility = RAST.Visibility.Public,
        verusAttributeSyntax = options.verusAttributeSyntax, contract = None(),
        body = Some(RAST.MethodBody(ISZ(RAST.BodyItemST(
          if (dInvOpt.nonEmpty)
            st"""${dInvOpt.get}
                |
                |$rest"""
          else rest)))),
        meta = ISZ())
    }
    val IEP_Post_DInvFailure: Option[RAST.Fn] =
      if (IEP_Guarantee.nonEmpty && D_Inv_Guards.nonEmpty)
        dInvFailureFn(name = s"${GumboXRustUtil.getInitialize_IEP_Post_MethodName}_DInv_failure", site = "IEP-Post",
          params = sorted_IEP_Post_Params,
          kinds = ISZ(SymbolKind.StateVar, SymbolKind.ApiVarOutData, SymbolKind.ApiVarOutEventData), types = types,
          crustTypeProvider = crustTypeProvider, store = store, options = options)
      else None()
    // IEP-Post joins I-Guar-Guard and IEP-Guar with `&&`
    val IEP_Post_Failing: Option[RAST.Fn] =
      if (IEP_Guarantee.nonEmpty && IEP_Guarantee(IEP_Guarantee.lastIndex).ident.string == GumboXRustUtil.getInitialize_IEP_Post_MethodName)
        Some(failingFn(name = s"${GumboXRustUtil.getInitialize_IEP_Post_MethodName}_failing", site = "IEP-Post",
          params = sorted_IEP_Post_Params, dInvChecks = D_Inv_Guards,
          groups = ISZ(GumboXPartGroup(iGuarParts, F), GumboXPartGroup(guaranteeParts, T)), options = options))
      else None()
    return GumboXInitializeContributions(
      IEP_Post_Params = sorted_IEP_Post_Params, IEP_Guarantee = IEP_Guarantee, IEP_Post_DInvFailure = IEP_Post_DInvFailure,
      IEP_Post_Failing = IEP_Post_Failing)
  }


  @pure def processCompute(thread: AadlThread,
                           datatypeInvariants: Map[DataIdPath, ISZ[RAST.Fn]],
                           integrationConstraints: Map[PortIdPath, ISZ[RAST.Fn]],
                           subclauseInfoOpt: Option[GclAnnexClauseInfo],
                           options: HamrCli.CodegenOption,
                           crustTypeProvider: CRustTypeProvider,
                           types: AadlTypes,
                           store: Store,
                           reporter: Reporter): GumboXComputeContributions = {

    var CEP_T_Assm__methods: ISZ[RAST.Fn] = ISZ()
    var CEP_T_Guar__methods: ISZ[RAST.Fn] = ISZ()
    var CEP_T_Case__methods: ISZ[RAST.Fn] = ISZ()
    var CEP_Pre: Option[RAST.Fn] = None()
    var CEP_Post: Option[RAST.Fn] = None()
    var CEP_Pre_StateDInv: Option[RAST.Fn] = None()
    var CEP_Pre_InputsDInv: Option[RAST.Fn] = None()
    var CEP_Pre_Failing: Option[RAST.Fn] = None()
    var CEP_Post_Failing: Option[RAST.Fn] = None()
    // the clauses' parts for the `_failing` companions; CEP-Pre and CEP-Post bind every part with
    // `let` (CEP-T-Assm, CEP-T-Guar and CEP-T-Case bind theirs too), so all of them are evaluated
    var assumeParts: ISZ[GumboXContractPart] = ISZ()
    var guaranteeParts: ISZ[GumboXContractPart] = ISZ()
    var caseParts: ISZ[GumboXContractPart] = ISZ()


    var CEP_Pre_Params: Set[GGParam] = Set.empty[GGParam] ++
      GumboXRustUtil.inPortsToParams(thread, crustTypeProvider, store) ++
      GumboXRustUtil.stateVarsToParams(subclauseInfoOpt, T, types, crustTypeProvider)

    var CEP_Post_Params: Set[GGParam] = Set.empty[GGParam] ++
      CEP_Pre_Params.elements ++
      GumboXRustUtil.outPortsToParams(thread, crustTypeProvider, store) ++
      GumboXRustUtil.stateVarsToParams(subclauseInfoOpt, F, types, crustTypeProvider)

    subclauseInfoOpt match {
      case Some(GclAnnexClauseInfo(GclSubclause(stateVars, _, _, _, _, Some(compute), _, _), gclSymbolTable)) => { // process top level assume/guarantees

        var CEP_T_Assum_Params: Set[GGParam] = Set.empty

        var topLevelAssumeCallsCombined: ISZ[ST] = ISZ()

        var CEP_T_Guar_Params: Set[GGParam] = Set.empty

        var topLevelGuaranteesCombined: ISZ[ST] = ISZ()

        for (g <- compute.assumes) {
          val gg = GumboXRustUtil.rewriteToExpX(
            exp = g.exp,
            thread = thread,
            types = types,
            stateVars = stateVars,
            slangTypesToAadlTypes = GclResolver.getSlangTypeToAadlType(store),
            crustTypeProvider = crustTypeProvider,
            bareStateVarsArePreState = F) // CEP_Pre binds the bare names to the pre-state

          val rexp = SlangExpUtil.rewriteExp(
            rexp = gg.exp,

            owner = thread.classifier,
            optComponent = Some(thread),
            context = Context.compute_clause,

            inRequires = T,
            inEnsures = F,
            target = TargetLanguage.rust,
            tp = crustTypeProvider,
            aadlTypes = types,
            store = store,
            reporter = reporter)

          val methodName = GumboXRustUtil.getComputeAssumeMethodName(g.id)

          CEP_T_Assum_Params = CEP_T_Assum_Params ++ gg.params.elements

          val sortedParams = GumboXRustUtil.sortParams(gg.params.elements)

          topLevelAssumeCallsCombined = topLevelAssumeCallsCombined :+ st"$methodName(${(for (p <- sortedParams) yield p.name, ", ")})"
          assumeParts = assumeParts :+ GumboXContractPart(s"assume ${g.id}", topLevelAssumeCallsCombined(topLevelAssumeCallsCombined.lastIndex))

          CEP_T_Assm__methods = CEP_T_Assm__methods :+ RAST.FnImpl(
            comments = ISZ(RAST.CommentST(
              st"""/** Compute Entrypoint Contract
                  |  *
                  |  * assumes ${g.id}
                  |  ${GumboRustUtil.processDescriptor(g.descriptor, "*   ")}
                  |  ${(paramsToComment(sortedParams), "\n")}
                  |  */""")),
            sig = RAST.FnSig(
              ident = RAST.IdentString(methodName),
              fnDecl = RAST.FnDecl(
                inputs = for (p <- sortedParams) yield p.toRustParam,
                outputs = RAST.FnRetTyImpl(MicrokitTypeUtil.rustBoolType)),
              verusHeader = None(), fnHeader = RAST.FnHeader(F), generics = None()),
            attributes = ISZ(), visibility = RAST.Visibility.Public,
            verusAttributeSyntax = options.verusAttributeSyntax, contract = None(),
            body = Some(RAST.MethodBody(ISZ(RAST.BodyItemST(GumboXRustUtil.presenceGuarded(rexp, gg.params.elements))))),
            meta = ISZ())
        }

        for (g <- compute.guarantees) {
          val gg = GumboXRustUtil.rewriteToExpX(exp = g.exp, thread = thread, types = types, stateVars = stateVars,
            slangTypesToAadlTypes = GclResolver.getSlangTypeToAadlType(store), crustTypeProvider = crustTypeProvider,
            bareStateVarsArePreState = F)
          val rexp = SlangExpUtil.rewriteExp(
            rexp = gg.exp,

            owner = thread.classifier,
            optComponent = Some(thread),
            context = Context.compute_clause,

            inRequires = F,
            inEnsures = F,
            target = TargetLanguage.rust,
            tp = crustTypeProvider,
            aadlTypes = types,
            store = store,
            reporter = reporter)

          val methodName = GumboXRustUtil.getComputeGuaranteeMethodName(g.id)

          CEP_T_Guar_Params = CEP_T_Guar_Params ++ gg.params.elements

          val sortedParams = GumboXRustUtil.sortParams(gg.params.elements)

          topLevelGuaranteesCombined = topLevelGuaranteesCombined :+ st"$methodName(${(for (p <- sortedParams) yield p.name, ", ")})"
          guaranteeParts = guaranteeParts :+ GumboXContractPart(s"guarantee ${g.id}", topLevelGuaranteesCombined(topLevelGuaranteesCombined.lastIndex))

          CEP_T_Guar__methods = CEP_T_Guar__methods :+ RAST.FnImpl(
            comments = ISZ(RAST.CommentST(
              st"""/** Compute Entrypoint Contract
                  |  *
                  |  * guarantee ${g.id}
                  |  ${GumboRustUtil.processDescriptor(g.descriptor, "*   ")}
                  |  ${(paramsToComment(sortedParams), "\n")}
                  |  */"""
            )),
            sig = RAST.FnSig(
              ident = RAST.IdentString(methodName),
              fnDecl = RAST.FnDecl(
                inputs = for (p <- sortedParams) yield p.toRustParam,
                outputs = RAST.FnRetTyImpl(MicrokitTypeUtil.rustBoolType)),
              verusHeader = None(), fnHeader = RAST.FnHeader(F), generics = None()),
            attributes = ISZ(), visibility = RAST.Visibility.Public,
            verusAttributeSyntax = options.verusAttributeSyntax, contract = None(),
            body = Some(RAST.MethodBody(ISZ(RAST.BodyItemST(GumboXRustUtil.presenceGuarded(rexp, gg.params.elements))))),
            meta = ISZ())
        }

        if (CEP_T_Assm__methods.nonEmpty) {

          CEP_Pre_Params = CEP_Pre_Params ++ CEP_T_Assum_Params.elements

          val sorted_CEP_T_Assm_Params = sortParams(CEP_T_Assum_Params.elements)
          val CEP_T_Assm_MethodName = GumboXRustUtil.getCompute_CEP_T_Assm_MethodName
          val rp = freshPrefix("r", sorted_CEP_T_Assm_Params)
          CEP_T_Assm__methods = CEP_T_Assm__methods :+ RAST.FnImpl(
            comments = ISZ(RAST.CommentST(
              st"""/** CEP-T-Assm: Top-level assume contracts for ${thread.identifier}'s compute entrypoint
                  |  *
                  |  ${(paramsToComment(sorted_CEP_T_Assm_Params), "\n")}
                  |  */""")),
            sig = RAST.FnSig(
              ident = RAST.IdentString(CEP_T_Assm_MethodName),
              fnDecl = RAST.FnDecl(
                inputs = for (p <- sorted_CEP_T_Assm_Params) yield p.toRustParam,
                outputs = RAST.FnRetTyImpl(MicrokitTypeUtil.rustBoolType)),
              verusHeader = None(), fnHeader = RAST.FnHeader(F), generics = None()),
            attributes = ISZ(), visibility = RAST.Visibility.Public,
            verusAttributeSyntax = options.verusAttributeSyntax, contract = None(),
            body = Some(RAST.MethodBody(ISZ(RAST.BodyItemST(
              st"""${(for (i <- 0 until topLevelAssumeCallsCombined.size) yield st"let $rp$i: bool = ${topLevelAssumeCallsCombined(i)};", "\n")}
                  |
                  |return ${(for (i <- 0 until topLevelAssumeCallsCombined.size) yield s"$rp$i", " && ")};""")))),
            meta = ISZ())
        }

        if (CEP_T_Guar__methods.nonEmpty) {
          val sorted_CEP_T_Guar_Params = sortParams(CEP_T_Guar_Params.elements)
          val CEP_T_Guar_MethodName = GumboXRustUtil.getCompute_CEP_T_Guar_MethodName
          val rp = freshPrefix("r", sorted_CEP_T_Guar_Params)
          CEP_T_Guar__methods = CEP_T_Guar__methods :+ RAST.FnImpl(
            comments = ISZ(RAST.CommentST(
              st"""/** CEP-T-Guar: Top-level guarantee contracts for ${thread.identifier}'s compute entrypoint
                  |  *
                  |  ${(paramsToComment(sorted_CEP_T_Guar_Params), "\n")}
                  |  */"""
            )),
            sig = RAST.FnSig(
              ident = RAST.IdentString(CEP_T_Guar_MethodName),
              fnDecl = RAST.FnDecl(
                inputs = for (p <- sorted_CEP_T_Guar_Params) yield p.toRustParam,
                outputs = RAST.FnRetTyImpl(MicrokitTypeUtil.rustBoolType)),
              verusHeader = None(), fnHeader = RAST.FnHeader(F), generics = None()),
            attributes = ISZ(), visibility = RAST.Visibility.Public, meta = ISZ(),
            verusAttributeSyntax = options.verusAttributeSyntax, contract = None(),
            body = Some(RAST.MethodBody(ISZ(RAST.BodyItemST(
              st"""${(for (i <- 0 until topLevelGuaranteesCombined.size) yield st"let $rp$i: bool = ${topLevelGuaranteesCombined(i)};", "\n")}
                  |
                  |return ${(for (i <- 0 until topLevelGuaranteesCombined.size) yield s"$rp$i", " && ")};"""))))
          )
        }
      }

        if (compute.cases.nonEmpty) {
          var CEP_T_Case_Params: Set[GGParam] = Set.empty
          var caseCallsCombined: ISZ[ST] = ISZ()

          for (ccase <- compute.cases) {
            var combinedAssumGuarParams: Set[GGParam] = Set.empty
            val rAssm: Option[ST] =
              ccase.assumes match {
                case Some(assumes) =>
                  // the case is checked in CEP_Post, where a bare state variable would bind to
                  // the post-state; in an assume it denotes the pre-state, as in the Verus contract
                  val ggAssm = GumboXRustUtil.rewriteToExpX(exp = assumes, thread = thread, types = types, stateVars = stateVars,
                    slangTypesToAadlTypes = GclResolver.getSlangTypeToAadlType(store), crustTypeProvider = crustTypeProvider,
                    bareStateVarsArePreState = T)
                  combinedAssumGuarParams = combinedAssumGuarParams ++ ggAssm.params.elements
                  Some(SlangExpUtil.rewriteExp(
                    rexp = ggAssm.exp,

                    owner = thread.classifier,
                    optComponent = Some(thread),
                    context = Context.compute_clause,

                    inRequires = T,
                    inEnsures = F,
                    target = TargetLanguage.rust,
                    tp = crustTypeProvider,
                    aadlTypes = types,
                    store = store,
                    reporter = reporter))
                case _ => None()
              }

            val ggGuar = GumboXRustUtil.rewriteToExpX(exp = ccase.guarantees, thread = thread, types = types, stateVars = stateVars,
              slangTypesToAadlTypes = GclResolver.getSlangTypeToAadlType(store), crustTypeProvider = crustTypeProvider,
              bareStateVarsArePreState = F)
            val rGuar = SlangExpUtil.rewriteExp(
              rexp = ggGuar.exp,

              owner = thread.classifier,
              optComponent = Some(thread),
              context = Context.compute_clause,

              inRequires = F,
              inEnsures = F,
              target = TargetLanguage.rust,
              tp = crustTypeProvider,
              aadlTypes = types,
              store = store,
              reporter = reporter)

            val methodName = GumboXRustUtil.getComputeCaseMethodName(ccase.id)

            val combinedAssmGuarParams = combinedAssumGuarParams ++ ggGuar.params.elements
            CEP_T_Case_Params = CEP_T_Case_Params ++ combinedAssmGuarParams.elements

            val sortedParams = GumboXRustUtil.sortParams(combinedAssmGuarParams.elements)

            caseCallsCombined = caseCallsCombined :+ st"$methodName(${(for (p <- sortedParams) yield p.name, ", ")})"
            caseParts = caseParts :+ GumboXContractPart(s"case ${ccase.id}", caseCallsCombined(caseCallsCombined.lastIndex))

            // each side reads an absent event's value as false (GumboXRustUtil.presenceGuarded): a
            // case whose assumption reads one doesn't apply, a guarantee that reads one is violated
            val guardedGuar = GumboXRustUtil.presenceGuarded(rGuar, ggGuar.params.elements)
            val pred: ST =
              if (rAssm.nonEmpty)
                st"""implies!(
                    |  ${GumboXRustUtil.presenceGuarded(rAssm.get, combinedAssumGuarParams.elements)},
                    |  $guardedGuar)"""
              else guardedGuar
            CEP_T_Case__methods = CEP_T_Case__methods :+ RAST.FnImpl(
              comments = ISZ(RAST.CommentST(
                st"""/** guarantee ${ccase.id}
                    |  ${GumboRustUtil.processDescriptor(ccase.descriptor, "*   ")}
                    |  ${(paramsToComment(sortedParams), "\n")}
                    |  */"""
              )),
              sig = RAST.FnSig(
                ident = RAST.IdentString(methodName),
                fnDecl = RAST.FnDecl(
                  inputs = for (p <- sortedParams) yield p.toRustParam,
                  outputs = RAST.FnRetTyImpl(MicrokitTypeUtil.rustBoolType)),
                verusHeader = None(), fnHeader = RAST.FnHeader(F), generics = None()),
              attributes = ISZ(), visibility = RAST.Visibility.Public,
              verusAttributeSyntax = options.verusAttributeSyntax, contract = None(),
              body = Some(RAST.MethodBody(ISZ(RAST.BodyItemST(pred)))),
              meta = ISZ())
          } // end for

          val sorted_CEP_T_Case_Params = sortParams(CEP_T_Case_Params.elements)
          val CEP_T_Case_MethodName = GumboXRustUtil.getCompute_CEP_T_Case_MethodName
          val rp = freshPrefix("r", sorted_CEP_T_Case_Params)
          CEP_T_Case__methods = CEP_T_Case__methods :+ RAST.FnImpl(
            comments = ISZ(RAST.CommentST(
              st"""/** CEP-T-Case: Top-Level case contracts for ${thread.identifier}'s compute entrypoint
                  |  *
                  |  ${(paramsToComment(sorted_CEP_T_Case_Params), "\n")}
                  |  */"""
            )),
            sig = RAST.FnSig(
              ident = RAST.IdentString(CEP_T_Case_MethodName),
              fnDecl = RAST.FnDecl(
                inputs = for (p <- sorted_CEP_T_Case_Params) yield p.toRustParam,
                outputs = RAST.FnRetTyImpl(MicrokitTypeUtil.rustBoolType)),
              verusHeader = None(), fnHeader = RAST.FnHeader(F), generics = None()),
            attributes = ISZ(), visibility = RAST.Visibility.Public,
            verusAttributeSyntax = options.verusAttributeSyntax, contract = None(),
            body = Some(RAST.MethodBody(ISZ(RAST.BodyItemST(
              st"""${(for (i <- 0 until caseCallsCombined.size) yield st"let $rp$i: bool = ${caseCallsCombined(i)};", "\n")}
                  |
                  |return ${(for (i <- 0 until caseCallsCombined.size) yield s"$rp$i", " && ")};""")))),
            meta = ISZ())
        } // end processing general cases

        if (compute.handlers.nonEmpty) {
          halt("Need to handle compute handlers")
        }

      case _ =>

    } // done processing compute clauses


    { // CEP-Pre

      var I_Assm_Guar_Params: Set[GGParam] = Set.empty
      var I_Assm_Guar: ISZ[ST] = ISZ()
      var iAssmParts: ISZ[GumboXContractPart] = ISZ()
      for (entry <- integrationConstraints.entries) {
        assert (entry._2.size <= 2, entry._2.size.string)
        val port = thread.getPortByPath(entry._1).get
        if (GumboXRustUtil.isInPort(port)) {
          val aadlType = MicrokitTypeUtil.getPortType(port)
          val param = GGPortParam(port, aadlType.classifier, crustTypeProvider.getTypeNameProvider(aadlType))
          I_Assm_Guar_Params = I_Assm_Guar_Params + param

          // only make a call to the final method (if it's an event port then this shoul be the guard method)
          val fn = entry._2(entry._2.lastIndex)
          I_Assm_Guar = I_Assm_Guar :+ st"${fn.ident.prettyST}(${param.name})"
          iAssmParts = iAssmParts :+ GumboXContractPart(integrationPartName(subclauseInfoOpt, port), I_Assm_Guar(I_Assm_Guar.lastIndex))
        }
      }

      // the in ports' D-Inv (plan step 5); the state variables' is CEP_Pre_StateDInv below
      val D_Inv_Guards: ISZ[ST] = dInvChecks(sortParams(CEP_Pre_Params.elements),
        ISZ(SymbolKind.ApiVarInData, SymbolKind.ApiVarInEventData), types, crustTypeProvider, store)

      { // CEP_Pre_StateDInv
        val stateParams: ISZ[GGParam] = for (p <- sortParams(CEP_Pre_Params.elements) if p.kind == SymbolKind.StateVarPre &&
          dInvChecks(ISZ(p), ISZ(SymbolKind.StateVarPre), types, crustTypeProvider, store).nonEmpty) yield p
        if (stateParams.nonEmpty) {
          val checks = dInvChecks(stateParams, ISZ(SymbolKind.StateVarPre), types, crustTypeProvider, store)
          CEP_Pre_StateDInv = Some(RAST.FnImpl(
            comments = ISZ(RAST.CommentST(
              st"""/** D-Inv of ${thread.identifier}'s pre-state state variables (kept out of CEP-Pre: a test that
                  |  * generates them rejects a value that fails, one that takes them from initialize fails)
                  |  *
                  |  ${(paramsToComment(stateParams), "\n")}
                  |  */""")),
            sig = RAST.FnSig(
              ident = RAST.IdentString(GumboXRustPlugin.CEP_Pre_StateDInv_MethodName),
              fnDecl = RAST.FnDecl(
                inputs = for (p <- stateParams) yield p.toRustParam,
                outputs = RAST.FnRetTyImpl(MicrokitTypeUtil.rustBoolType)),
              verusHeader = None(), fnHeader = RAST.FnHeader(F), generics = None()),
            attributes = ISZ(), visibility = RAST.Visibility.Public, meta = ISZ(),
            verusAttributeSyntax = options.verusAttributeSyntax, contract = None(),
            body = Some(RAST.MethodBody(ISZ(RAST.BodyItemST(st"${(checks, " &&\n")}"))))))
        }
      }

      { // CEP_Pre_InputsDInv
        val kinds: ISZ[SymbolKind.Type] = ISZ(SymbolKind.ApiVarInData, SymbolKind.ApiVarInEventData, SymbolKind.StateVarPre)
        val inputParams: ISZ[GGParam] = for (p <- sortParams(CEP_Pre_Params.elements) if
          dInvChecks(ISZ(p), kinds, types, crustTypeProvider, store).nonEmpty) yield p
        if (inputParams.nonEmpty) {
          val checks = dInvChecks(inputParams, kinds, types, crustTypeProvider, store)
          CEP_Pre_InputsDInv = Some(RAST.FnImpl(
            comments = ISZ(RAST.CommentST(
              st"""/** D-Inv of ${thread.identifier}'s in ports and pre-state state variables (the runtime
                  |  * observers don't evaluate CEP-Post on inputs that broke them)
                  |  *
                  |  ${(paramsToComment(inputParams), "\n")}
                  |  */""")),
            sig = RAST.FnSig(
              ident = RAST.IdentString(GumboXRustPlugin.CEP_Pre_InputsDInv_MethodName),
              fnDecl = RAST.FnDecl(
                inputs = for (p <- inputParams) yield p.toRustParam,
                outputs = RAST.FnRetTyImpl(MicrokitTypeUtil.rustBoolType)),
              verusHeader = None(), fnHeader = RAST.FnHeader(F), generics = None()),
            attributes = ISZ(), visibility = RAST.Visibility.Public, meta = ISZ(),
            verusAttributeSyntax = options.verusAttributeSyntax, contract = None(),
            body = Some(RAST.MethodBody(ISZ(RAST.BodyItemST(st"${(checks, " &&\n")}"))))))
        }
      }

      if (I_Assm_Guar.nonEmpty || CEP_T_Assm__methods.nonEmpty || D_Inv_Guards.nonEmpty) {
        // create CEP-Pre

        val CEP_Assm_call: ISZ[ST] =
          if (CEP_T_Assm__methods.nonEmpty) {
            val lst = CEP_T_Assm__methods(CEP_T_Assm__methods.lastIndex)
            val args: ISZ[ST] = for (p <- lst.sig.fnDecl.inputs) yield p.ident.prettyST
            ISZ(st"${lst.ident.prettyST}(${(args, ", ")})")
          } else {
            ISZ()
          }

        // create CEP-Pre that:
        //   - calls I-Assm-Guar for each input port
        //   - calls D-Inv-Guar for each type used by an input port
        //   - call CEP-Assm

        var count = 0
        val rp = freshPrefix("r", sortParams(CEP_Pre_Params.elements))

        def opt(sts: ISZ[ST], desc: String): ST = {
          val ret = (st"""// $desc
                         |${(for (i <- 0 until sts.size) yield st"let $rp${i + count}: bool = ${sts(i)};", "\n")}""")
          count = count + sts.size
          return ret
        }

        val sorted_Cep_Pre_Params = sortParams(CEP_Pre_Params.elements)

        var bodySegments: ISZ[ST] = ISZ()
        if (D_Inv_Guards.nonEmpty) {
          bodySegments = bodySegments :+ dInvEarlyReturn(D_Inv_Guards, s"Datatype invariants for the types associated with ${thread.identifier}'s incoming ports")
        }
        if (I_Assm_Guar.nonEmpty) {
          bodySegments = bodySegments :+ opt(I_Assm_Guar, s"I-Assm-Guard: Integration constraints for ${thread.identifier}'s incoming ports")
        }
        if (CEP_Assm_call.nonEmpty) {
          bodySegments = bodySegments :+ opt(CEP_Assm_call, s"CEP-Assm: assume clauses of ${thread.identifier}'s compute entrypoint")
        }

        CEP_Pre = Some(RAST.FnImpl(
          comments = ISZ(RAST.CommentST(
            st"""/** CEP-Pre: Compute Entrypoint Pre-Condition for ${thread.identifier}
                |  *
                |  ${(paramsToComment(sorted_Cep_Pre_Params), "\n")}
                |  */"""
          )),
          sig = RAST.FnSig(
            ident = RAST.IdentString(GumboXRustUtil.getCompute_CEP_Pre_MethodName),
            fnDecl = RAST.FnDecl(
              inputs = for (p <- sorted_Cep_Pre_Params) yield p.toRustParam,
              outputs = RAST.FnRetTyImpl(MicrokitTypeUtil.rustBoolType)),
            verusHeader = None(), fnHeader = RAST.FnHeader(F), generics = None()),
          attributes = ISZ(), visibility = RAST.Visibility.Public,  meta = ISZ(),
          verusAttributeSyntax = options.verusAttributeSyntax, contract = None(),
          body = Some(RAST.MethodBody(ISZ(RAST.BodyItemST(
            st"""${(bodySegments, "\n\n")}
                |
                |return ${if (count == 0) "true" else st"${(for (i <- 0 until count) yield s"$rp$i", " && ")}".render};"""))))))
        CEP_Pre_Failing = Some(failingFn(name = s"${GumboXRustUtil.getCompute_CEP_Pre_MethodName}_failing", site = "CEP-Pre",
          params = sorted_Cep_Pre_Params, dInvChecks = D_Inv_Guards,
          groups = ISZ(GumboXPartGroup(iAssmParts ++ assumeParts, F)), options = options))
      }
    }

    { // CEP_Post
      var I_Guar_Guard_Params: Set[GGParam] = Set.empty
      var I_Guar_Guard: ISZ[ST] = ISZ()
      var iGuarParts: ISZ[GumboXContractPart] = ISZ()
      for (entry <- integrationConstraints.entries) {
        val port = thread.getPortByPath(entry._1).get
        assert (entry._2.size <= 2, entry._2.size.string)
        if (GumboXRustUtil.isOutPort(port)) {
          val aadlType = MicrokitTypeUtil.getPortType(port)
          val param = GGPortParam(port, aadlType.classifier, crustTypeProvider.getTypeNameProvider(aadlType))
          I_Guar_Guard_Params = I_Guar_Guard_Params + param

          // only make a call to the final method (if it's an event port then this should be the guard method)
          val fn = entry._2(entry._2.lastIndex)
          I_Guar_Guard = I_Guar_Guard :+ st"${fn.ident.prettyST}(${param.name})"
          iGuarParts = iGuarParts :+ GumboXContractPart(integrationPartName(subclauseInfoOpt, port), I_Guar_Guard(I_Guar_Guard.lastIndex))
        }
      }

      // the post-state state variables' and out ports' D-Inv (plan step 5); Slang's CEP-Post also
      // checks the in ports and pre-state, which CEP-Pre already did
      val D_Inv_Guards: ISZ[ST] = dInvChecks(sortParams(CEP_Post_Params.elements),
        ISZ(SymbolKind.StateVar, SymbolKind.ApiVarOutData, SymbolKind.ApiVarOutEventData), types, crustTypeProvider, store)

      if (I_Guar_Guard.nonEmpty || CEP_T_Guar__methods.nonEmpty || CEP_T_Case__methods.nonEmpty || D_Inv_Guards.nonEmpty) {
        // Create CEP-Post

        // create call to the top level guarantee statements
        val CEP_Guar_call: Option[ST] =
          if (CEP_T_Guar__methods.nonEmpty) {
            val cep_t_guar_fn = CEP_T_Guar__methods(CEP_T_Guar__methods.lastIndex)
            val args: ISZ[ST] = for (a <- cep_t_guar_fn.sig.fnDecl.inputs) yield a.ident.prettyST
            Some(st"${cep_t_guar_fn.ident.prettyST}(${(args, ", ")})")
          } else {
            None()
          }

        // create call to the top level case contracts
        // TODO
        val CEP_T_Case_call: Option[ST] =
          if (CEP_T_Case__methods.nonEmpty) {
            val cep_t_case_fn = CEP_T_Case__methods(CEP_T_Case__methods.lastIndex)
            val args: ISZ[ST] = for (a <- cep_t_case_fn.sig.fnDecl.inputs) yield a.ident.prettyST
            Some(st"${cep_t_case_fn.ident.prettyST}(${(args, ", ")})")
          } else {
            None()
          }

        // create call to the top level handler contracts
        // TODO
        val CEP_T_Handler_calls: ISZ[ST] = ISZ()
        if (CEP_T_Handler_calls.nonEmpty) {
          halt("Need to handle compute handlers")
        }

        // create CEP-Post that:
        //  - calls I-Guar-Guard for each output port
        //  - calls D-Inv-Guar for each type used by an output port
        //  - calls CEP-Guar
        //  - calls CEP-T-Case
        //  - calls CEP-T-Handlers

        var count = 0
        val rp = freshPrefix("r", GumboXRustUtil.sortParams(CEP_Post_Params.elements))

        def opts(sts: ISZ[ST], desc: String): ST = {
          val ret = (st"""// $desc
                         |${(for (i <- 0 until sts.size) yield st"let $rp${i + count}: bool = ${sts(i)};", "\n")}""")
          count = count + sts.size
          return ret
        }

        val sorted_Cep_Post_Params = GumboXRustUtil.sortParams(CEP_Post_Params.elements)

        var segments: ISZ[ST] = ISZ()
        if (D_Inv_Guards.nonEmpty) {
          segments = segments :+ dInvEarlyReturn(D_Inv_Guards, s"Datatype invariants for the types associated with ${thread.identifier}'s state variables and outgoing ports")
        }
        if (I_Guar_Guard.nonEmpty) {
          segments = segments :+ opts(I_Guar_Guard, s"I-Guar-Guard: Integration constraints for ${thread.identifier}'s outgoing ports")
        }
        if (CEP_Guar_call.nonEmpty) {
          segments = segments :+ opts(ISZ(CEP_Guar_call.get), s"CEP-Guar: guarantee clauses of ${thread.identifier}'s compute entrypoint")
        }
        if (CEP_T_Case_call.nonEmpty) {
          segments = segments :+ opts(ISZ(CEP_T_Case_call.get), s"CEP-T-Case: case clauses of ${thread.identifier}'s compute entrypoint")
        }
        if (CEP_T_Handler_calls.nonEmpty) {
          segments = segments :+ opts(CEP_T_Handler_calls, s"CEP-T-Handlers: handler clauses of ${thread.identifier}'s compute entrypoint")
        }

        CEP_Post = Some(RAST.FnImpl(
          comments = ISZ(RAST.CommentST(
            st"""/** CEP-Post: Compute Entrypoint Post-Condition for ${thread.identifier}
                |  *
                |  ${(paramsToComment(sorted_Cep_Post_Params), "\n")}
                |  */""")),
          sig = RAST.FnSig(
            ident = RAST.IdentString(GumboXRustUtil.getCompute_CEP_Post_MethodName),
            fnDecl = RAST.FnDecl(
              inputs = for (p <- sorted_Cep_Post_Params) yield p.toRustParam,
              outputs = RAST.FnRetTyImpl(MicrokitTypeUtil.rustBoolType)),
            verusHeader = None(), fnHeader = RAST.FnHeader(F), generics = None()),
          attributes = ISZ(), visibility = RAST.Visibility.Public, meta = ISZ(),
          verusAttributeSyntax = options.verusAttributeSyntax, contract = None(),
          body = Some(RAST.MethodBody(ISZ(RAST.BodyItemST(
            st"""${(segments, "\n\n")}
                |
                |return ${if (count == 0) "true" else st"${(for (i <- 0 until count) yield s"$rp$i", " && ")}".render};"""))))))
        CEP_Post_Failing = Some(failingFn(name = s"${GumboXRustUtil.getCompute_CEP_Post_MethodName}_failing", site = "CEP-Post",
          params = sorted_Cep_Post_Params, dInvChecks = D_Inv_Guards,
          groups = ISZ(GumboXPartGroup(iGuarParts ++ guaranteeParts ++ caseParts, F)), options = options))
      }
    }

    return GumboXComputeContributions(
      CEP_T_Assum__methods = CEP_T_Assm__methods,
      CEP_T_Guar__methods = CEP_T_Guar__methods,
      CEP_T_Case__methods = CEP_T_Case__methods,

      CEP_Pre_Params = CEP_Pre_Params.elements,
      CEP_Pre = CEP_Pre,

      CEP_Post_Params = CEP_Post_Params.elements,
      CEP_Post = CEP_Post,
      CEP_Pre_StateDInv = CEP_Pre_StateDInv,
      CEP_Pre_InputsDInv = CEP_Pre_InputsDInv,
      CEP_Pre_DInvFailure =
        if (CEP_Pre.nonEmpty)
          dInvFailureFn(name = s"${GumboXRustUtil.getCompute_CEP_Pre_MethodName}_DInv_failure", site = "CEP-Pre",
            params = sortParams(CEP_Pre_Params.elements),
            kinds = ISZ(SymbolKind.ApiVarInData, SymbolKind.ApiVarInEventData), types = types,
            crustTypeProvider = crustTypeProvider, store = store, options = options)
        else None(),
      CEP_Pre_State_DInvFailure =
        if (CEP_Pre_StateDInv.nonEmpty)
          dInvFailureFn(name = s"${GumboXRustPlugin.CEP_Pre_StateDInv_MethodName}_failure", site = "the pre-state",
            params = sortParams(CEP_Pre_Params.elements),
            kinds = ISZ(SymbolKind.StateVarPre), types = types,
            crustTypeProvider = crustTypeProvider, store = store, options = options)
        else None(),
      CEP_Post_DInvFailure =
        if (CEP_Post.nonEmpty)
          dInvFailureFn(name = s"${GumboXRustUtil.getCompute_CEP_Post_MethodName}_DInv_failure", site = "CEP-Post",
            params = sortParams(CEP_Post_Params.elements),
            kinds = ISZ(SymbolKind.StateVar, SymbolKind.ApiVarOutData, SymbolKind.ApiVarOutEventData), types = types,
            crustTypeProvider = crustTypeProvider, store = store, options = options)
        else None(),
      CEP_Pre_Failing = CEP_Pre_Failing,
      CEP_Post_Failing = CEP_Post_Failing)
  }

  @pure def buildGumboxTestMethods(thread: AadlThread,
                                   initializeContributions: GumboXInitializeContributions,
                                   computeContributions: GumboXComputeContributions,
                                   subclauseInfoOpt: Option[GclAnnexClauseInfo],
                                   options: HamrCli.CodegenOption,
                                   crustTypeProvider: CRustTypeProvider, types: AadlTypes, localStore: Store, reporter: Reporter
                                  ): (ISZ[RAST.Item], ISZ[RAST.Item], ISZ[RAST.Item]) = {
    assert(thread.isPeriodic(), s"Need to handle sporadic threads: ${thread.classifierAsString}")

    var cb_api_Items: ISZ[RAST.Item] = ISZ()
    var tests_rs_Items: ISZ[ST] = ISZ()

    // plan step 7: a component with data invariants names the value and clause that failed; a
    // generated input or state that breaks its D-Inv is rejected with that reason (RejectedDInv)
    val hasDInvFailure: B = initializeContributions.IEP_Post_DInvFailure.nonEmpty ||
      computeContributions.CEP_Pre_DInvFailure.nonEmpty || computeContributions.CEP_Pre_State_DInvFailure.nonEmpty ||
      computeContributions.CEP_Post_DInvFailure.nonEmpty
    val rejectedDInv: ISZ[RAST.EnumValue] =
      if (hasDInvFailure) ISZ(RAST.EnumValue(RAST.Visibility.Private, RAST.IdentString("RejectedDInv(String)"), None()))
      else ISZ()
    // the macros' arm for it: proptest counts rejections by reason
    val rejectedDInvArm: Option[ST] =
      if (hasDInvFailure)
        Some(
          st"""$$crate::test::util::cb_apis::HarnessResult::RejectedDInv(reason) => {
              |  return Err(proptest::test_runner::TestCaseError::reject(reason))
              |}""")
      else None()
    val initRejectedDInvArm: Option[ST] =
      if (hasDInvFailure)
        Some(
          st"""$$crate::test::util::cb_apis::HarnessResult::RejectedDInv(_) => {
              |  unreachable!("This branch is infeasible")
              |}""")
      else None()

    // a rejected precondition carries its reason (the false parts CEP-Pre's `_failing` companion names),
    // which proptest groups rejections by
    cb_api_Items = cb_api_Items :+ RAST.EnumDef(
      attributes = ISZ(),
      visibility = RAST.Visibility.Public,
      ident = RAST.IdentString("HarnessResult"),
      items = ISZ[RAST.EnumValue](
        RAST.EnumValue(RAST.Visibility.Private, RAST.IdentString("RejectedPrecondition(String)"), None())) ++ rejectedDInv ++ ISZ[RAST.EnumValue](
        RAST.EnumValue(RAST.Visibility.Private, RAST.IdentString("FailedPostcondition(TestCaseError)"), None()),
        RAST.EnumValue(RAST.Visibility.Private, RAST.IdentString("Passed"), None())))

    cb_api_Items = cb_api_Items :+ RAST.ItemST(
      st"""/** `<what>: <part> is false` / `<what>: <part>, <part> are false`: the false parts a `_failing`
          |  * companion names, or `<what>: <fallback>` if it names none
          |  */
          |fn failing_message(what: &str, names: &[&'static str], fallback: &str) -> String {
          |  match names.len() {
          |    0 => format!("{}: {}", what, fallback),
          |    1 => format!("{}: {} is false", what, names[0]),
          |    _ => format!("{}: {} are false", what, names.join(", ")),
          |  }
          |}""")

    // The harness fetches each post-state state variable into a local of its own name (`let x = get_x();`):
    // one named like a helper (a state variable `get_o` beside an out port `o`) would shadow it for the
    // calls after it, so then every helper is called through the module (`self::get_o()`; name audit F1)
    val helper: String =
      if (ops.ISZOps(initializeContributions.IEP_Post_Params ++ computeContributions.CEP_Post_Params).exists(p =>
        p.kind == SymbolKind.StateVar && (ops.StringOps(p.name).startsWith("get_") || ops.StringOps(p.name).startsWith("put_")))) "self::"
      else ""

    val testInitializeCB = "testInitializeCB"
    val testComputeCB = "testComputeCB"
    val testComputeCBwGSV = "testComputeCBwGSV"

    { // testInitialiseCB
      val sorted_iep_post_param = GumboXRustUtil.sortParams(initializeContributions.IEP_Post_Params)

      val postStateFetchOpt: Option[ST] =
        if (initializeContributions.IEP_Guarantee.nonEmpty)
          Some(
            st"""// [RetrieveOutState]: retrieve values of the output ports via get operations and GUMBO declared local state variable
                |${(for (p <- sorted_iep_post_param) yield st"let ${p.name} = ${helper}get_${p.originName}();", "\n")}
                |""")
        else None()

      val postOpt: Option[ST] =
        if (initializeContributions.IEP_Guarantee.nonEmpty) {
          val iep_post = initializeContributions.IEP_Guarantee(initializeContributions.IEP_Guarantee.lastIndex)
          assert(iep_post.sig.ident.string == GumboXRustUtil.getInitialize_IEP_Post_MethodName)
          Some(
            st"""// [CheckPost]: invoke the oracle function
                |if !GUMBOX::${iep_post.sig.ident.string} (${(for (p <- sorted_iep_post_param) yield p.name, ", ")}) {
                |  return HarnessResult::FailedPostcondition(
                |    ${postFailure(initializeContributions.IEP_Post_DInvFailure, initializeContributions.IEP_Post_Failing, "Postcondition failed", "incorrect output behavior")}
                |  );
                |}
                |""")
        } else {
          None()
        }

      val initBody: ST =
        st"""// [InvokeEntryPoint]: Invoke the entry point
            |crate::${MicrokitUtil.getComponentIdPath(thread)}_initialize();
            |
            |$postStateFetchOpt
            |$postOpt
            |return HarnessResult::Passed"""
      val testInitialize = RAST.FnImpl(
        visibility = RAST.Visibility.Public,
        sig = RAST.FnSig(
          ident = RAST.IdentString(testInitializeCB),
          fnHeader = RAST.FnHeader(F),
          fnDecl = RAST.FnDecl(
            inputs = ISZ(),
            outputs = RAST.FnRetTyImpl(RAST.TyFixMe(st"HarnessResult"))),
          verusHeader = None(), generics = None()),
        body = Some(RAST.MethodBody(ISZ(RAST.BodyItemST(initBody)))),
        comments = ISZ(RAST.CommentST(
          st"""/** Contract-based test harness for the initialize entry point
              |  */""")),
        attributes = ISZ(), meta = ISZ(),
        verusAttributeSyntax = options.verusAttributeSyntax, contract = None())

      cb_api_Items = cb_api_Items :+ testInitialize
    }

    { // testInitialize_macro
      var inputs: ISZ[RAST.Param] = ISZ()
      inputs = inputs :+ RAST.ParamImpl(RAST.IdentString("$test_name"), RAST.TyPath(ISZ(ISZ("ident")), None()))
      inputs = inputs :+ RAST.ParamImpl(RAST.IdentString("config"), RAST.TyPath(ISZ(ISZ("$config:expr")), None()))

      val body =
        st"""proptest!{
            |  #![proptest_config($$config)]
            |  #[test]
            |  #[serial]
            |  fn $$test_name(empty in ::proptest::strategy::Just(())) {
            |    match $$crate::test::util::cb_apis::${testInitializeCB}() {
            |      $$crate::test::util::cb_apis::HarnessResult::RejectedPrecondition(_) => {
            |        unreachable!("This branch is infeasible")
            |      }
            |      $initRejectedDInvArm
            |      $$crate::test::util::cb_apis::HarnessResult::FailedPostcondition(e) => {
            |        return Err(e)
            |      }
            |      $$crate::test::util::cb_apis::HarnessResult::Passed => { }
            |    }
            |  }
            |}"""
      val testInitialize_CB_macro = RAST.MacroImpl(
        attributes = ISZ(RAST.AttributeST(inner = F, content = st"macro_export")),
        ident = RAST.IdentString(s"${testInitializeCB}_macro"),
        inputs = inputs,
        comments = ISZ(),
        body = Some(body))

      cb_api_Items = cb_api_Items :+ testInitialize_CB_macro


      tests_rs_Items = tests_rs_Items :+
        st"""${testInitializeCB}_macro! {
            |  prop_${testInitializeCB}_macro, // test name
            |  config: ProptestConfig { // proptest configuration, built by overriding fields from default config
            |    cases: numValidComputeTestCases,
            |    max_global_rejects: numValidComputeTestCases * computeRejectRatio,
            |    verbose: verbosity,
            |    ..ProptestConfig::default()
            |  }
            |}"""
    }


    val sorted_Pre_State_Params = GumboXRustUtil.sortParams(computeContributions.CEP_Pre_Params)
    val sorted_Post_State_Params = GumboXRustUtil.sortParams(computeContributions.CEP_Post_Params)

    val assumeIntervals: HashSMap[String, GumboXRustUtil.AssumeInterval] =
      GumboXRustUtil.deriveAssumeIntervals(
        thread = thread,
        subclauseInfoOpt = subclauseInfoOpt,
        types = types,
        slangTypesToAadlTypes = GclResolver.getSlangTypeToAadlType(localStore),
        crustTypeProvider = crustTypeProvider)

    // skeleton proptest strategy for a harness parameter: a range derived from the component's
    // GUMBO assume clauses when one is available, otherwise the type's default (full-range)
    // generator, with a TODO note when the full range risks exhausting the rejection budget
    def strategyEntry(p: GGParam): ST = {
      val rustName: String = st"${(p.typeNameProvider.qualifiedRustNameS, "::")}".render
      var commentOpt: Option[ST] = None()
      var d: ST = st"generators::${(p.typeNameProvider.qualifiedRustNameS, "_")}_strategy_default()"
      if (GumboXRustUtil.isRustIntPrimitive(rustName)) {
        assumeIntervals.get(p.name) match {
          case Some(iv) =>
            if (!(iv.lo.nonEmpty && iv.hi.nonEmpty && iv.lo.get > iv.hi.get)) {
              val lo: ST = if (iv.lo.nonEmpty) st"${iv.lo.get}$rustName" else st"$rustName::MIN"
              val hi: ST = if (iv.hi.nonEmpty) st"${iv.hi.get}$rustName" else st"$rustName::MAX"
              d = st"($lo..=$hi)"
              commentOpt = Some(st"// range derived from GUMBO assume clause(s) constraining ${p.originName}")
            }
          case _ =>
            if (computeContributions.CEP_Pre.nonEmpty) {
              commentOpt = Some(
                st"""// TODO: full-range default; if ${p.originName} is constrained by a GUMBO assume clause then
                    |//       narrow this strategy (e.g. generators::${rustName}_strategy_cust(lo$rustName..=hi$rustName))
                    |//       to avoid exhausting the proptest rejection budget""")
            }
        }
      } else {
        // record-typed parameter: derive per-field ranges from assume clauses constraining
        // <param>.<field>, falling back to each field type's default generator
        types.getTypeByPathOpt(p.aadlType) match {
          case Some(paramType) =>
            crustTypeProvider.getRepresentativeType(paramType) match {
              case r: RecordType =>
                var fieldStrategies: ISZ[ST] = ISZ()
                var haveFieldInterval = F
                for (f <- r.fields.entries) {
                  val fieldNp = crustTypeProvider.getTypeNameProvider(crustTypeProvider.getRepresentativeType(f._2))
                  val fieldRustName = st"${(fieldNp.qualifiedRustNameS, "::")}".render
                  var fieldStrategy = st"generators::${(fieldNp.qualifiedRustNameS, "_")}_strategy_default()"
                  if (GumboXRustUtil.isRustIntPrimitive(fieldRustName)) {
                    assumeIntervals.get(s"${p.name}.${f._1}") match {
                      case Some(iv) =>
                        if (!(iv.lo.nonEmpty && iv.hi.nonEmpty && iv.lo.get > iv.hi.get)) {
                          val lo: ST = if (iv.lo.nonEmpty) st"${iv.lo.get}$fieldRustName" else st"$fieldRustName::MIN"
                          val hi: ST = if (iv.hi.nonEmpty) st"${iv.hi.get}$fieldRustName" else st"$fieldRustName::MAX"
                          fieldStrategy = st"($lo..=$hi)"
                          haveFieldInterval = T
                        }
                      case _ =>
                    }
                  }
                  fieldStrategies = fieldStrategies :+ fieldStrategy
                }
                if (haveFieldInterval) {
                  d = st"""generators::${(p.typeNameProvider.qualifiedRustNameS, "_")}_strategy_cust(
                          |  ${(fieldStrategies, ",\n")})"""
                  commentOpt = Some(st"// field range(s) derived from GUMBO assume clause(s) constraining ${p.originName}")
                }
              case _ =>
            }
          case _ =>
        }
      }
      if (p.isOptional) {
        d = st"generators::option_strategy_default($d)"
      }
      commentOpt match {
        case Some(c) =>
          return st"""$c
                     |${p.name}: $d"""
        case _ =>
          return st"${p.name}: $d"
      }
    }

    val preOpt: Option[ST] =
      if (computeContributions.CEP_Pre.nonEmpty)
        Some(
          st"""// [CheckPre]: check/filter based on pre-condition.
              |if !GUMBOX::${computeContributions.CEP_Pre.get.sig.ident.prettyST} (${(for (p <- sorted_Pre_State_Params) yield p.name, ", ")}) {
              |  ${preDInvReject(computeContributions.CEP_Pre_DInvFailure)}
              |  return HarnessResult::RejectedPrecondition(${failingMessage(computeContributions.CEP_Pre_Failing, "Precondition failed", "invalid input combination")});
              |}
              |""")
      else None()

    val inPorts = sorted_Pre_State_Params.filter(p => p.isInPort)
    val putInPortOpts: Option[ST] =
      if (inPorts.nonEmpty)
        Some(
          st"""// [PutInPorts]: Set values on the input ports
              |${(for (p <- inPorts) yield st"${helper}put_${p.originName}(${p.name});", "\n")}
              |""")
      else None()

    val onlyOutState = sorted_Post_State_Params.filter(p => p.isOutPort || p.kind == SymbolKind.StateVar)
    val postStateFetchOpt: Option[ST] =
      if (computeContributions.CEP_Post.nonEmpty) Some(
        st"""// [RetrieveOutState]: retrieve values of the output ports via get operations and GUMBO declared local state variable
            |${(for (p <- onlyOutState) yield st"let ${p.name} = ${helper}get_${p.originName}();", "\n")}
            |""")
      else None()

    val postOpt: Option[ST] =
      if (computeContributions.CEP_Post.nonEmpty)
        Some(
          st"""// [CheckPost]: invoke the oracle function
              |if !GUMBOX::${computeContributions.CEP_Post.get.sig.ident.prettyST}(${(for (p <- sorted_Post_State_Params) yield p.name, ", ")}) {
              |  return HarnessResult::FailedPostcondition(${postFailure(computeContributions.CEP_Post_DInvFailure, computeContributions.CEP_Post_Failing, "Postcondition failed", "incorrect output behavior")});
              |}
              |""")
      else None()

    { // testComputeCB
      val sorted_pre_without_state_vars = sorted_Pre_State_Params.filter(p => p.isInPort)

      val state_vars = sorted_Pre_State_Params.filter(p => p.isStateVar)
      var svs: ISZ[ST] = ISZ()
      for (s <- state_vars) {
        svs = svs :+ st"let ${s.name}: ${s.typeNameProvider.qualifiedRustName} = ${helper}get_${s.originName}();"
      }
      val saveInLocalOpt: Option[ST] =
        if (state_vars.nonEmpty)
          Some(
            st"""// [SaveInLocal]: retrieve and save the current (input) values of GUMBO-declared local state variables as retrieved
                |//                from the component state
                |${(svs, "\n")}
                |""")
        else None()

      // the state variables initialize left must satisfy their D-Inv (plan step 5)
      val stateDInvFailOpt: Option[ST] = computeContributions.CEP_Pre_StateDInv match {
        case Some(fn) =>
          Some(
            st"""// [CheckStateDInv]: the state variables initialize produced must satisfy their data invariants
                |if !GUMBOX::${fn.sig.ident.prettyST}(${(for (i <- fn.sig.fnDecl.inputs) yield i.ident.prettyST, ", ")}) {
                |  return HarnessResult::FailedPostcondition(${stateAfterInitFailure(computeContributions.CEP_Pre_State_DInvFailure)});
                |}
                |""")
        case _ => None()
      }

      val computeCBBody: ST =
        st"""// Initialize the app
            |crate::${MicrokitUtil.getComponentIdPath(thread)}_initialize();
            |
            |$saveInLocalOpt
            |$stateDInvFailOpt
            |$preOpt
            |$putInPortOpts
            |// [InvokeEntryPoint]: Invoke the entry point
            |crate::${MicrokitUtil.getComponentIdPath(thread)}_timeTriggered();
            |
            |$postStateFetchOpt
            |$postOpt
            |return HarnessResult::Passed"""

      val computeCBBodyContainer: ST =
        st"""return $testComputeCB(${(for (p <- sorted_pre_without_state_vars) yield st"container.${p.name}", ", ")})"""

      val testComputeWithoutStateVars = RAST.FnImpl(
        visibility = RAST.Visibility.Public,
        sig = RAST.FnSig(
          ident = RAST.IdentString(testComputeCB),
          fnHeader = RAST.FnHeader(F),
          fnDecl = RAST.FnDecl(
            inputs = for (p <- sorted_pre_without_state_vars) yield p.toRustParam,
            outputs = RAST.FnRetTyImpl(RAST.TyFixMe(st"HarnessResult"))),
          verusHeader = None(), generics = None()),
        body = Some(RAST.MethodBody(ISZ(RAST.BodyItemST(computeCBBody)))),
        comments = ISZ(RAST.CommentST(
          st"""/** Contract-based test harness for the compute entry point
              |  *
              |  ${(paramsToComment(sorted_pre_without_state_vars), "\n")}
              |  */""")),
        attributes = ISZ(), meta = ISZ(),
        verusAttributeSyntax = options.verusAttributeSyntax, contract = None())

      cb_api_Items = cb_api_Items :+ testComputeWithoutStateVars


      val testComputeContainerWithoutStateVars = RAST.FnImpl(
        visibility = RAST.Visibility.Public,
        sig = RAST.FnSig(
          ident = RAST.IdentString(s"${testComputeCB}_container"),
          fnHeader = RAST.FnHeader(F),
          fnDecl = RAST.FnDecl(
            inputs = ISZ(RAST.ParamImpl(
              ident = RAST.IdentString("container"),
              kind = RAST.TyPath(ISZ(ISZ("PreStateContainer")), None()))),
            outputs = RAST.FnRetTyImpl(RAST.TyFixMe(st"HarnessResult"))),
          verusHeader = None(), generics = None()),
        body = Some(RAST.MethodBody(ISZ(RAST.BodyItemST(computeCBBodyContainer)))),
        comments = ISZ(RAST.CommentST(
          st"""/** Contract-based test harness for the compute entry point
              |  */""")),
        attributes = ISZ(), meta = ISZ(),
        verusAttributeSyntax = options.verusAttributeSyntax, contract = None())

      cb_api_Items = cb_api_Items :+ testComputeContainerWithoutStateVars
    }

    { // test_compute_CB_macro
      var inputs: ISZ[RAST.Param] = ISZ()
      inputs = inputs :+ RAST.ParamImpl(RAST.IdentString("$test_name"), RAST.TyPath(ISZ(ISZ("ident")), None()))
      inputs = inputs :+ RAST.ParamImpl(RAST.IdentString("config"), RAST.TyPath(ISZ(ISZ("$config:expr")), None()))

      val sorted_pre_without_state_vars = sorted_Pre_State_Params.filter(p => p.isInPort)

      for (p <- sorted_pre_without_state_vars) {
        inputs = inputs :+ RAST.ParamImpl(
          ident = RAST.IdentString(p.name),
          kind = RAST.TyPath(ISZ(ISZ(s"$$${p.name}_strat:expr")), None())
        )
      }

      val app: ST =
        if (sorted_pre_without_state_vars.isEmpty) st"empty in ::proptest::strategy::Just(())"
        else GumboXRustPlugin.makeProptestTupleApp(
          for (p <- sorted_pre_without_state_vars) yield p.name,
          for (p <- sorted_pre_without_state_vars) yield s"$$${p.name}_strat"
        )

      val body =
        st"""proptest!{
            |  #![proptest_config($$config)]
            |  #[test]
            |  #[serial]
            |  fn $$test_name(
            |    $app
            |  ) {
            |    match$$crate::test::util::cb_apis::${testComputeCB}(${(for (p <- sorted_pre_without_state_vars) yield p.name, ", ")}) {
            |      $$crate::test::util::cb_apis::HarnessResult::RejectedPrecondition(reason) => {
            |        return Err(proptest::test_runner::TestCaseError::reject(reason))
            |      }
            |      $rejectedDInvArm
            |      $$crate::test::util::cb_apis::HarnessResult::FailedPostcondition(e) => {
            |        return Err(e)
            |      }
            |      $$crate::test::util::cb_apis::HarnessResult::Passed => { }
            |    }
            |  }
            |}"""
      val test_compute_CB_macro = RAST.MacroImpl(
        attributes = ISZ(RAST.AttributeST(inner = F, content = st"macro_export")),
        ident = RAST.IdentString(s"${testComputeCB}_macro"),
        inputs = inputs,
        comments = ISZ(),
        body = Some(body))

      cb_api_Items = cb_api_Items :+ test_compute_CB_macro

      val strategiesOpt: Option[ST] =
        if (sorted_pre_without_state_vars.nonEmpty) {
          Some(
            st"""// strategies for generating each component input
                |${(for (p <- sorted_pre_without_state_vars) yield strategyEntry(p), ",\n")}""")
        } else {
          None()
        }
      tests_rs_Items = tests_rs_Items :+
        st"""${testComputeCB}_macro! {
            |  prop_${testComputeCB}_macro, // test name
            |  config: ProptestConfig { // proptest configuration, built by overriding fields from default config
            |    cases: numValidComputeTestCases,
            |    max_global_rejects: numValidComputeTestCases * computeRejectRatio,
            |    verbose: verbosity,
            |    ..ProptestConfig::default()
            |  }${if (strategiesOpt.nonEmpty) "," else ""}
            |  $strategiesOpt
            |}"""
    }

    val stateVars = sorted_Pre_State_Params.filter(p => p.isStateVar)
    if (stateVars.nonEmpty) { // test_compute_CBwL
      val putStateVarOpts: Option[ST] =
        if (stateVars.nonEmpty)
          Some(
            st"""// [SetInStateVars]: set the pre-state values of state variables
                |${(for (p <- stateVars) yield st"${helper}put_${p.originName}(${p.name});", "\n")}
                |""")
        else None()

      // generated state-variable values must satisfy their D-Inv (plan step 5)
      val stateDInvRejectOpt: Option[ST] = computeContributions.CEP_Pre_StateDInv match {
        case Some(fn) =>
          Some(
            st"""// [CheckStateDInv]: filter generated state-variable values on their data invariants
                |if !GUMBOX::${fn.sig.ident.prettyST}(${(for (i <- fn.sig.fnDecl.inputs) yield i.ident.prettyST, ", ")}) {
                |  ${preDInvReject(computeContributions.CEP_Pre_State_DInvFailure)}
                |  return HarnessResult::RejectedPrecondition("Precondition failed: a state variable breaks its data invariant".to_string());
                |}
                |""")
        case _ => None()
      }

      val computeCBwLBody: ST =
        st"""// Initialize the app
            |crate::${MicrokitUtil.getComponentIdPath(thread)}_initialize();
            |
            |$stateDInvRejectOpt
            |$preOpt
            |$putInPortOpts
            |$putStateVarOpts
            |// [InvokeEntryPoint]: Invoke the entry point
            |crate::${MicrokitUtil.getComponentIdPath(thread)}_timeTriggered();
            |
            |$postStateFetchOpt
            |$postOpt
            |return HarnessResult::Passed"""

      val computeCBwLBodyContainer: ST =
        st"""return $testComputeCBwGSV(${(for (p <- sorted_Pre_State_Params) yield st"container.${p.name}", ", ")})"""

      val testComputeWithStateVars = RAST.FnImpl(
        visibility = RAST.Visibility.Public,
        sig = RAST.FnSig(
          ident = RAST.IdentString(testComputeCBwGSV),
          fnHeader = RAST.FnHeader(F),
          fnDecl = RAST.FnDecl(
            inputs = for (p <- sorted_Pre_State_Params) yield p.toRustParam,
            outputs = RAST.FnRetTyImpl(RAST.TyFixMe(st"HarnessResult"))),
          verusHeader = None(), generics = None()),
        body = Some(RAST.MethodBody(ISZ(RAST.BodyItemST(computeCBwLBody)))),
        comments = ISZ(RAST.CommentST(
          st"""/** Contract-based test harness for the compute entry point
              |  *
              |  ${(paramsToComment(sorted_Pre_State_Params), "\n")}
              |  */""")),
        attributes = ISZ(), meta = ISZ(),
        verusAttributeSyntax = options.verusAttributeSyntax, contract = None())

      cb_api_Items = cb_api_Items :+ testComputeWithStateVars

      val testComputeWithStateVarsContainer = RAST.FnImpl(
        visibility = RAST.Visibility.Public,
        sig = RAST.FnSig(
          ident = RAST.IdentString(s"testComputeCBwGSV_container"),
          fnHeader = RAST.FnHeader(F),
          fnDecl = RAST.FnDecl(
            inputs = ISZ(RAST.ParamImpl(
              ident = RAST.IdentString("container"),
              kind = RAST.TyPath(ISZ(ISZ("PreStateContainer_wGSV")), None()))),
            outputs = RAST.FnRetTyImpl(RAST.TyFixMe(st"HarnessResult"))),
          verusHeader = None(), generics = None()),
        body = Some(RAST.MethodBody(ISZ(RAST.BodyItemST(computeCBwLBodyContainer)))),
        comments = ISZ(RAST.CommentST(
          st"""/** Contract-based test harness for the compute entry point
              |  */""")),
        attributes = ISZ(), meta = ISZ(),
        verusAttributeSyntax = options.verusAttributeSyntax, contract = None())

      cb_api_Items = cb_api_Items :+ testComputeWithStateVarsContainer
    }

    if (stateVars.nonEmpty) { // test_compute_CBwL_macro
      var inputs: ISZ[RAST.Param] = ISZ()
      inputs = inputs :+ RAST.ParamImpl(RAST.IdentString("$test_name"), RAST.TyPath(ISZ(ISZ("ident")), None()))
      inputs = inputs :+ RAST.ParamImpl(RAST.IdentString("config"), RAST.TyPath(ISZ(ISZ("$config:expr")), None()))

      for (p <- sorted_Pre_State_Params) {
        inputs = inputs :+ RAST.ParamImpl(
          ident = RAST.IdentString(p.name),
          kind = RAST.TyPath(ISZ(ISZ(s"$$${p.name}_strat:expr")), None())
        )
      }

      val app: ST =
        if (sorted_Pre_State_Params.isEmpty) st"empty in ::proptest::strategy::Just(())"
        else GumboXRustPlugin.makeProptestTupleApp(
          for (p <- sorted_Pre_State_Params) yield p.name,
          for (p <- sorted_Pre_State_Params) yield s"$$${p.name}_strat"
        )
      val body =
        st"""proptest!{
            |  #![proptest_config($$config)]
            |  #[test]
            |  #[serial]
            |  fn $$test_name(
            |    $app
            |  ) {
            |    match $$crate::test::util::cb_apis::${testComputeCBwGSV}(${(for (p <- sorted_Pre_State_Params) yield p.name, ", ")}) {
            |      $$crate::test::util::cb_apis::HarnessResult::RejectedPrecondition(reason) => {
            |        return Err(proptest::test_runner::TestCaseError::reject(reason))
            |      }
            |      $rejectedDInvArm
            |      $$crate::test::util::cb_apis::HarnessResult::FailedPostcondition(e) => {
            |        return Err(e)
            |      }
            |      $$crate::test::util::cb_apis::HarnessResult::Passed => { }
            |    }
            |  }
            |}"""
      val test_compute_CBwL_macro = RAST.MacroImpl(
        attributes = ISZ(RAST.AttributeST(inner = F, content = st"macro_export")),
        ident = RAST.IdentString(s"${testComputeCBwGSV}_macro"),
        inputs = inputs,
        comments = ISZ(),
        body = Some(body))

      cb_api_Items = cb_api_Items :+ test_compute_CBwL_macro

      val strategiesOpt: Option[ST] =
        if (sorted_Pre_State_Params.nonEmpty) {
          Some(
            st"""// strategies for generating each component input
                |${(for (p <- sorted_Pre_State_Params) yield strategyEntry(p), ",\n")}""")
        } else {
          None()
        }
      tests_rs_Items = tests_rs_Items :+
        st"""${testComputeCBwGSV}_macro! {
            |  prop_${testComputeCBwGSV}_macro, // test name
            |  config: ProptestConfig { // proptest configuration, built by overriding fields from default config
            |    cases: numValidComputeTestCases,
            |    max_global_rejects: numValidComputeTestCases * computeRejectRatio,
            |    verbose: verbosity,
            |    ..ProptestConfig::default()
            |  }${if (strategiesOpt.nonEmpty) "," else ""}
            |  $strategiesOpt
            |}"""
    }

    val lvMacroOpt: Option[ST] =
      if (stateVars.nonEmpty) Some(st"  use crate::testComputeCBwGSV_macro;")
      else None()

    val testrsMod =
      st"""mod GUMBOX_tests {
          |  use serial_test::serial;
          |  use proptest::prelude::*;
          |
          |  use crate::test::util::*;
          |  use crate::testInitializeCB_macro;
          |  use crate::testComputeCB_macro;
          |  $lvMacroOpt
          |
          |  // number of valid (i.e., non-rejected) test cases that must be executed for the compute method.
          |  const numValidComputeTestCases: u32 = 100;
          |
          |  // how many total test cases (valid + rejected) that may be attempted.
          |  //   0 means all inputs must satisfy the precondition (if present),
          |  //   5 means at most 5 rejected inputs are allowed per valid test case
          |  const computeRejectRatio: u32 = 5;
          |
          |  const verbosity: u32 = 2;
          |
          |  ${(tests_rs_Items, "\n\n")}
          |}"""

    return (cb_api_Items, ISZ(), ISZ(RAST.ItemST(testrsMod)))
  }

  @pure override def finalizeMicrokit(model: Aadl, options: HamrCli.CodegenOption,
                                      types: AadlTypes, symbolTable: SymbolTable, store: Store, reporter: Reporter): (Store, ISZ[Resource]) = {
    var localStore = store
    var resources: ISZ[Resource] = ISZ()

    for (entry <- GumboXRustPlugin.getGumboXContributions(localStore).get.componentContributions.entries) {
      val thread = symbolTable.componentMap.get(entry._1).get.asInstanceOf[AadlThread]
      val threadId = MicrokitUtil.getComponentIdPath(thread)

      val testDir = s"${CRustComponentPlugin.componentCrateDirectory(thread, options, store)}/src/test"
      val testUtilDir = s"$testDir/util"

      { // the gumbox module
        val apiDirectory = CRustApiPlugin.apiDirectory(thread, options, store)
        val content = GumboXRustPlugin.generateGumboxModuleContent(entry._2)
        val path = s"$apiDirectory/${threadId}_GUMBOX.rs"
        resources = resources :+ ResourceUtil.createResource(path, content, T)
      }

      { // cb_api
        val content =
          st"""${CommentTemplate.doNotEditComment_slash}
              |
              |use data::*;
              |
              |use proptest::prelude::*;
              |
              |use super::test_apis::*;
              |
              |use crate::bridge::${threadId}_GUMBOX as GUMBOX;
              |
              |${(for (e <- entry._2.cb_apis) yield e.prettyST, "\n\n")}
              |"""
        val path = s"$testUtilDir/cb_apis.rs"
        resources = resources :+ ResourceUtil.createResource(path, content, T)
      }
    }
    return (localStore + s"FINALIZED_$name" ~> BoolValue(T), resources)
  }
}

@datatype class DefaultGumboXPlugin extends GumboXRustPlugin {
  @strictpure override def name: String = "DefaultGumboXPlugin"
}