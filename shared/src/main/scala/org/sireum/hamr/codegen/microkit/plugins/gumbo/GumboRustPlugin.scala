// #Sireum
package org.sireum.hamr.codegen.microkit.plugins.gumbo

import org.sireum._
import org.sireum.hamr.codegen.microkit.plugins.testing.TestSchedulerPlugin
import org.sireum.hamr.codegen.common.CommonUtil._
import org.sireum.hamr.codegen.common.containers.{Marker, RelocateMove, RelocateResource, Resource}
import org.sireum.hamr.codegen.common.resolvers.GclResolver
import org.sireum.hamr.codegen.common.symbols._
import org.sireum.hamr.codegen.common.types.{AadlType, AadlTypes}
import org.sireum.hamr.codegen.common.util.{HamrCli, ResourceUtil}
import SlangExpUtil.{Context, TargetLanguage}
import org.sireum.hamr.codegen.common.templates.CommentTemplate
import org.sireum.hamr.codegen.microkit.plugins.linters.MicrokitLinterPlugin
import org.sireum.hamr.codegen.microkit.plugins.rust.apis.{CRustApiPlugin, CRustApiUtil}
import org.sireum.hamr.codegen.microkit.plugins.rust.component.CRustComponentPlugin
import org.sireum.hamr.codegen.microkit.plugins.rust.testing.CRustTestingPlugin
import org.sireum.hamr.codegen.microkit.plugins.rust.types.{CRustTypePlugin, CRustTypeProvider}
import org.sireum.hamr.codegen.microkit.plugins.{MicrokitFinalizePlugin, MicrokitInitPlugin, MicrokitPlugin, StoreUtil}
import org.sireum.hamr.codegen.microkit.util.{MakefileTarget, MakefileUtil, MicrokitUtil, RustUtil}
import org.sireum.hamr.codegen.microkit.{MicrokitCodegen, rust => RAST}
import org.sireum.hamr.ir._
import org.sireum.lang.{ast => SAST}
import org.sireum.message.{Level, Message, Reporter}

object GumboRustPlugin {
  val KEY_GumboRustPlugin: String = "KEY_GumboRustPlugin"
  val KEY_twc: String = s"${KEY_GumboRustPlugin}_threads_with_contracts"
  val KEY_dwc: String = s"${KEY_GumboRustPlugin}_datatypes_with_contracts"
  val KEY_ctwc: String = s"${KEY_GumboRustPlugin}_c_threads_with_contracts"

  @strictpure def getGumboRustContributions(store: Store): Option[GumboRustContributions] = store.get(KEY_GumboRustPlugin).asInstanceOf[Option[GumboRustContributions]]
  @strictpure def getThreadsWithContracts(store: Store): ISZ[ThreadIdPath] = store.getOrElse(KEY_twc, ISZValue[ThreadIdPath](ISZ())).asInstanceOf[ISZValue[ThreadIdPath]].elements
  @strictpure def getDatatypesWithContracts(store: Store): ISZ[DataIdPath] = store.getOrElse(KEY_dwc, ISZValue[DataIdPath](ISZ())).asInstanceOf[ISZValue[DataIdPath]].elements
  /** Threads implemented in C that have a GUMBO subclause.  They get no Rust crate, so no
    * Verus contracts or component test harness, but their contracts are still checked at
    * run time -- by the monitors and the test controller, through crates/observers --
    * from the executable GUMBOX predicates GumboXRustPlugin generates for them. */
  @strictpure def getCThreadsWithContracts(store: Store): ISZ[ThreadIdPath] = store.getOrElse(KEY_ctwc, ISZValue[ThreadIdPath](ISZ())).asInstanceOf[ISZValue[ThreadIdPath]].elements

  @strictpure def putGumboRustContributions(contributions: GumboRustContributions, store: Store): Store = store + KEY_GumboRustPlugin ~> contributions
  @strictpure def putThreadsWithContracts(i: ISZ[ThreadIdPath], store: Store): Store = store + KEY_twc ~> ISZValue(i)
  @strictpure def putDatatypesWithContracts(i: ISZ[DataIdPath], store: Store): Store = store + KEY_dwc ~> ISZValue(i)

  @strictpure def getGclLibraryAnnexes(symbolTable: SymbolTable): ISZ[GclAnnexLibInfo] =
    symbolTable.annexLibInfos.filter(p => p.isInstanceOf[GclAnnexLibInfo]).asInstanceOf[ISZ[GclAnnexLibInfo]]


  @datatype class LibraryAnnex(val rustItems: ISZ[RAST.Item],

                               val verusItems: ISZ[RAST.Item],
                               val verusDeveloperItems: ISZ[RAST.Item],

                               // the other GUMBO library crates this library's functions call
                               // (libraryDependencies), each a path dependency in its Cargo.toml
                               val crateDeps: ISZ[String])

  /** Collects the other GUMBO libraries that the code it scans references: every resolved
    * method of an object `<package>::GUMBO__Library` other than `selfOwner`, by package. A
    * call is rendered as `<package>::<fn>(..)` in the calling library's crate
    * (`SlangExpUtil`), so each such package is a crate it depends on. */
  @record class LibraryDepScan(val selfOwner: ISZ[String]) extends org.sireum.hamr.ir.MTransformer {
    var deps: Set[String] = Set.empty

    override def pre_langastResolvedInfoMethod(o: SAST.ResolvedInfo.Method): org.sireum.hamr.ir.MTransformer.PreResult[SAST.ResolvedInfo] = {
      o.owner match {
        case ISZ(pkg, obj) if obj == GclResolver.GUMBO__Library && o.owner != selfOwner =>
          deps = deps + pkg
        case _ =>
      }
      return org.sireum.hamr.ir.MTransformer.PreResult(T, MNone[SAST.ResolvedInfo]())
    }
  }

  /** The packages of the other GUMBO libraries whose functions `lib`'s functions (bodies and
    * contracts) reference: the crates `lib`'s crate depends on. */
  @pure def libraryDependencies(lib: GclLib): Set[String] = {
    val scan = LibraryDepScan(lib.containingPackage.name :+ GclResolver.GUMBO__Library)
    for (m <- lib.methods) {
      m match {
        case s: GclSpecMethod => scan.transform_langastStmt(s.method)
        case b: GclBodyMethod => scan.transform_langastStmt(b.method)
        case _ =>
      }
    }
    return scan.deps
  }

  /** A cycle in `deps` (library -> libraries it depends on), as the libraries along it with
    * the first repeated at the end, or None. Cargo rejects cyclic crate dependencies. */
  @pure def libraryDependencyCycle(libs: ISZ[String], deps: Map[String, Set[String]]): Option[ISZ[String]] = {
    var done: Set[String] = Set.empty
    var found: Option[ISZ[String]] = None()
    def visit(lib: String, path: ISZ[String]): Unit = {
      if (found.nonEmpty || done.contains(lib)) {
        return
      }
      val i = ops.ISZOps(path).indexOf(lib)
      if (i < path.size) {
        found = Some(ops.ISZOps(path).slice(i, path.size) :+ lib)
        return
      }
      for (d <- deps.get(lib).getOrElse(Set.empty[String]).elements) {
        visit(d, path :+ lib)
      }
      done = done + lib
    }
    for (l <- libs) {
      visit(l, ISZ())
    }
    return found
  }

  /** The libraries `libs` in an order where each comes after the libraries it calls (`deps`);
    * the libraries of a cycle (an error, see libraryDependencyCycle) come last, in `libs` order. */
  @pure def libraryOrder(libs: ISZ[String], deps: Map[String, Set[String]]): ISZ[String] = {
    var placed: ISZ[String] = ISZ()
    var progress: B = T
    while (progress) {
      progress = F
      for (l <- libs if !ops.ISZOps(placed).contains(l)) {
        val ds: Set[String] = deps.get(l).getOrElse(Set.empty[String])
        if (ops.ISZOps(ds.elements).forall((d: String) => !ops.ISZOps(libs).contains(d) || ops.ISZOps(placed).contains(d))) {
          placed = placed :+ l
          progress = T
        }
      }
    }
    return placed ++ (for (l <- libs if !ops.ISZOps(placed).contains(l)) yield l)
  }

  val developerVerusSuffix: String = "__developer_verus"
  val developerGumboxSuffix: String = "__developer_gumbox"

  /** The GUMBO spec method a developer function `<f><suffix>` realizes: `f` */
  @pure def developerMethodName(item: RAST.Item, suffix: String): String = {
    item match {
      case f: RAST.FnImpl if ops.StringOps(f.ident.string).endsWith(suffix) =>
        return ops.StringOps(f.ident.string).substring(0, f.ident.string.size - suffix.size)
      case _ => halt(s"Infeasible: not a developer function ending in $suffix")
    }
  }

  /** The preserved file of a library's `<method>__developer_gumbox`, in its crate's `src` */
  @strictpure def developerGumboxFile(method: String): String = s"$method.developer_gumbox.rs"

  /** Whether `item` is a developer function `<f><suffix>` */
  @pure def isDeveloperFn(item: RAST.Item, suffix: String): B = {
    item match {
      case f: RAST.FnImpl => return ops.StringOps(f.ident.string).endsWith(suffix)
      case _ => return F
    }
  }

  /** Lets verified code call a GUMBO library function's executable version.
    *
    * A library crate's executable functions (`rustItems`, from GUMBOX) are plain Rust
    * outside `verus!`, so Verus rejects a call to one from verified component code ("is
    * not supported"). For each executable function whose spec twin `<name>_spec` is among
    * `verusItems`, this emits, for the crate's `verus!` block,
    *
    * {{{
    * pub assume_specification[ name ](a: A, ..) -> (res: R)
    *   ensures res == name_spec(a, ..);
    * }}}
    *
    * (the result is `res`, with underscores appended while a parameter has that name), so
    * Verus reasons about a call through the spec. Only the functions in `withSpecs`
    * (`libraryFnsWithExecSpecs`) get one; the others are listed in a comment.
    *
    * For a GUMBO function with a body this is trusted, not proved: the executable body is
    * GUMBOX's rendering of the GUMBO expression (non-short-circuit `&`/`|`, quantifiers as
    * loops), which Verus could not verify against the spec in general. The trust is that
    * the two renderings of the same expression agree, which GUMBOX's run-time checks already
    * rely on. Arithmetic is where they could not be relied on to agree (machine integers
    * against mathematical ones, e.g. on overflow), so a function using it gets no
    * specification. For a GUMBO spec
    * function the executable wrapper only delegates to the developer's
    * `<name>__developer_gumbox`, which is itself verified to equal
    * `<name>__developer_verus`, the spec twin's definition. The executable functions stay
    * outside `verus!`, where the crate's existing marker layout puts them, so a project
    * regenerated in place keeps a valid layout.
    */
  @pure def libraryExecSpecs(rustItems: ISZ[RAST.Item], verusItems: ISZ[RAST.Item], withSpecs: Set[String]): ISZ[RAST.Item] = {
    var specNames: Set[String] = Set.empty
    for (i <- verusItems) {
      i match {
        case f: RAST.Fn => specNames = specNames + f.ident.string
        case _ =>
      }
    }
    var ret: ISZ[RAST.Item] = ISZ()
    var without: ISZ[String] = ISZ()
    for (i <- rustItems) {
      i match {
        case f: RAST.FnImpl if specNames.contains(s"${f.ident.string}_spec") && !withSpecs.contains(f.ident.string) =>
          without = without :+ f.ident.string
        case f: RAST.FnImpl if specNames.contains(s"${f.ident.string}_spec") =>
          f.sig.fnDecl.outputs match {
            case RAST.FnRetTyImpl(retTy) =>
              val paramNames: ISZ[String] = for (p <- f.sig.fnDecl.inputs) yield p.ident.string
              // the result's name must differ from every parameter's (Verus rejects a
              // collision), so append underscores to `res` until it does
              var resName: String = "res"
              while (ops.ISZOps(paramNames).contains(resName)) {
                resName = s"${resName}_"
              }
              ret = ret :+ RAST.ItemST(
                st"""pub assume_specification[ ${f.ident.string} ](${(for (p <- f.sig.fnDecl.inputs) yield p.prettyST, ", ")}) -> ($resName: ${retTy.prettyST})
                    |  ensures $resName == ${f.ident.string}_spec(${(paramNames, ", ")});""")
            case _ =>
          }
        case _ =>
      }
    }
    if (without.nonEmpty) {
      ret = ret :+ RAST.ItemST(
        st"""// No assume_specification, so not callable from verified code: ${(without, ", ")}.
            |// Each uses arithmetic or calls something outside this library (such as a conversion
            |// or another library's function), directly or through a function of this library it
            |// calls, where the executable version (machine integers) and the spec version
            |// (mathematical integers) can disagree.""")
    }
    return ret
  }

  val libraryArithmeticOps: ISZ[String] = ISZ("+", "-", "*", "/", "%", "<<", ">>", ">>>")

  /** What in a GUMBO library function's body could make its executable and spec versions
    * disagree: arithmetic (`libraryArithmeticOps`, or negating anything but a literal),
    * which GUMBOX computes in machine integers and Verus in mathematical ones, and calls to
    * anything other than the library's own functions, such as conversions or another
    * library's functions. A callee is identified by its resolved method, owner and name:
    * a function of this library resolves to a method of `libOwner`
    * (`<package>::GUMBO__Library`) named in `libraryFns`, so a same-named function of
    * another library does not pass for it. Calls are found wherever a method is referenced:
    * a positional or named invocation, or a parameterless reference (`Ident` / `Select`).
    * An invocation whose callee did not resolve to a method counts as another call. The
    * library functions it calls are collected in `calls`. */
  @record class LibraryBodyScan(val libOwner: ISZ[String], val libraryFns: Set[String]) extends org.sireum.hamr.ir.MTransformer {
    var hasArithmetic: B = F
    var hasOtherCall: B = F
    var calls: Set[String] = Set.empty

    override def pre_langastExpBinary(o: SAST.Exp.Binary): org.sireum.hamr.ir.MTransformer.PreResult[SAST.Exp] = {
      if (ops.ISZOps(libraryArithmeticOps).contains(o.op)) {
        hasArithmetic = T
      }
      return org.sireum.hamr.ir.MTransformer.PreResult(T, MNone[SAST.Exp]())
    }

    override def pre_langastExpUnary(o: SAST.Exp.Unary): org.sireum.hamr.ir.MTransformer.PreResult[SAST.Exp] = {
      if (o.op == SAST.Exp.UnaryOp.Minus) {
        o.exp match {
          case _: SAST.Exp.LitZ => // a negative constant
          case _: SAST.Exp.StringInterpolate => // a negative typed constant, e.g. s32"5"
          case _ => hasArithmetic = T
        }
      }
      return org.sireum.hamr.ir.MTransformer.PreResult(T, MNone[SAST.Exp]())
    }

    /** Records a call of the method `res` resolved to: one of this library's functions, or
      * anything else (including an unresolved callee, `None`). */
    def noteCallee(res: Option[SAST.ResolvedInfo]): Unit = {
      res match {
        case Some(m: SAST.ResolvedInfo.Method) if m.owner == libOwner && libraryFns.contains(m.id) =>
          calls = calls + m.id
        case _ =>
          hasOtherCall = T
      }
    }

    /** The resolved callee of an invocation: the invocation's own, else its name's. */
    @strictpure def calleeOf(attr: SAST.ResolvedAttr, ident: SAST.Exp.Ident): Option[SAST.ResolvedInfo] =
      if (attr.resOpt.nonEmpty) attr.resOpt else ident.attr.resOpt

    override def pre_langastExpInvoke(o: SAST.Exp.Invoke): org.sireum.hamr.ir.MTransformer.PreResult[SAST.Exp] = {
      noteCallee(calleeOf(o.attr, o.ident))
      return org.sireum.hamr.ir.MTransformer.PreResult(T, MNone[SAST.Exp]())
    }

    override def pre_langastExpInvokeNamed(o: SAST.Exp.InvokeNamed): org.sireum.hamr.ir.MTransformer.PreResult[SAST.Exp] = {
      noteCallee(calleeOf(o.attr, o.ident))
      return org.sireum.hamr.ir.MTransformer.PreResult(T, MNone[SAST.Exp]())
    }

    // a method referenced without an argument list, and the name of an invocation (which
    // resolves to the same method as the invocation, so it adds nothing new there)
    override def pre_langastExpIdent(o: SAST.Exp.Ident): org.sireum.hamr.ir.MTransformer.PreResult[SAST.Exp] = {
      o.attr.resOpt match {
        case Some(_: SAST.ResolvedInfo.Method) => noteCallee(o.attr.resOpt)
        case _ =>
      }
      return org.sireum.hamr.ir.MTransformer.PreResult(T, MNone[SAST.Exp]())
    }

    override def pre_langastExpSelect(o: SAST.Exp.Select): org.sireum.hamr.ir.MTransformer.PreResult[SAST.Exp] = {
      o.attr.resOpt match {
        case Some(_: SAST.ResolvedInfo.Method) => noteCallee(o.attr.resOpt)
        case _ =>
      }
      return org.sireum.hamr.ir.MTransformer.PreResult(T, MNone[SAST.Exp]())
    }
  }

  /** The functions of GUMBO library `lib` whose executable versions get an
    * `assume_specification` (`libraryExecSpecs`). A spec function always does: its
    * executable wrapper delegates to the developer's verified `__developer_gumbox`. A
    * function with a body does when `LibraryBodyScan` finds neither arithmetic nor a call
    * of anything outside `lib` in it (callees are matched by resolved owner and name, so a
    * same-named function of another library does not count as `lib`'s), and every function
    * of `lib` it calls also qualifies, so that its executable and spec versions compute the
    * same value. */
  @pure def libraryFnsWithExecSpecs(lib: GclLib): Set[String] = {
    var libraryFns: Set[String] = Set.empty
    for (m <- lib.methods) {
      libraryFns = libraryFns + m.id
    }
    // the object a call of one of this library's own functions resolves to
    val libOwner: ISZ[String] = lib.containingPackage.name :+ GclResolver.GUMBO__Library
    var ok: Set[String] = Set.empty
    var candidates: ISZ[(String, ISZ[String])] = ISZ() // body functions that pass the scan, with their library calls
    for (m <- lib.methods) {
      m match {
        case s: GclSpecMethod => ok = ok + s.id
        case b: GclBodyMethod =>
          val scan = LibraryBodyScan(libOwner, libraryFns)
          b.method.bodyOpt match {
            case Some(body) =>
              for (stmt <- body.stmts) {
                scan.transform_langastStmt(stmt)
              }
            case _ =>
          }
          if (!scan.hasArithmetic && !scan.hasOtherCall) {
            candidates = candidates :+ ((b.id, scan.calls.elements))
          }
        case _ =>
      }
    }
    // a candidate qualifies once every library function it calls has (a fixpoint, since
    // library functions may call each other in any order)
    var changed: B = T
    while (changed) {
      changed = F
      for (c <- candidates if !ok.contains(c._1)) {
        var allOk: B = T
        for (callee <- c._2 if !ok.contains(callee)) {
          allOk = F
        }
        if (allOk) {
          ok = ok + c._1
          changed = T
        }
      }
    }
    return ok
  }
}

@sig trait GumboRustContributions extends StoreValue {
  @pure def datatypeInvariants: Map[DataIdPath, ISZ[RAST.Fn]]

  @pure def getTheLibraryAnnexes: Map[String, GumboRustPlugin.LibraryAnnex]

  @pure def setTheLibraryAnnexes(m: Map[String, GumboRustPlugin.LibraryAnnex]): GumboRustContributions
}

@datatype class DefaultGumboRustContributions(val datatypeInvariants: Map[DataIdPath, ISZ[RAST.Fn]],
                                              val libraryAnnexes: Map[String, GumboRustPlugin.LibraryAnnex]) extends GumboRustContributions {

  @strictpure override def getTheLibraryAnnexes: Map[String, GumboRustPlugin.LibraryAnnex] = libraryAnnexes

  @strictpure override def setTheLibraryAnnexes(m: Map[String, GumboRustPlugin.LibraryAnnex]): GumboRustContributions =
    DefaultGumboRustContributions(datatypeInvariants, m)
}

@sig trait GumboRustPlugin extends MicrokitInitPlugin with MicrokitPlugin with MicrokitFinalizePlugin {

  @pure override def init(model: Aadl, options: HamrCli.CodegenOption, types: AadlTypes, symbolTable: SymbolTable, store: Store, reporter: Reporter): Store = {
    if (isDisabled(store)) {
      return store
    }
    var localStore = store
    if (options.platform != HamrCli.CodegenHamrPlatform.Microkit ||
      !ops.ISZOps(symbolTable.getThreads()).exists(p => MicrokitUtil.isRusty(p))) {
      return localStore
    }
    var threadsWithContracts: ISZ[ThreadIdPath] = ISZ()
    var cThreadsWithContracts: ISZ[ThreadIdPath] = ISZ()
    var datatypesWithContracts: ISZ[DataIdPath] = ISZ()
    for (t <- symbolTable.getThreads()) {
      if(ops.ISZOps(t.annexes()).exists(p => p.clause.isInstanceOf[GclSubclause])) {
        if (MicrokitUtil.isRusty(t)) {
          threadsWithContracts = threadsWithContracts :+ t.path
        } else if (!t.toVirtualMachine(symbolTable)) {
          cThreadsWithContracts = cThreadsWithContracts :+ t.path
        }
      }
    }

    val touchedTypes = MicrokitLinterPlugin.getTouchedTypes(localStore)
    var errorMsgs: ISZ[Message] = ISZ()
    for (typeName <- touchedTypes.orderedDependencies) {
      val v = types.typeMap.get(typeName).get
      if (typeName == "Base_Types::Float" || typeName == "Base_Types::Float_32" || typeName == "Base_Types::Float_64") {
        errorMsgs = errorMsgs :+ Message(Level.Error, v.container.get.identifier.pos, MicrokitCodegen.toolName, "Model contains contract and uses floats/reals that are not supported by Verus")
      }
      if (ops.ISZOps(v.container.get.annexes).exists(a => a.clause.isInstanceOf[GclSubclause])) {
        datatypesWithContracts = datatypesWithContracts :+ v.classifier
      }
    }

    // if gumbo contracts will be integrated then disallow models that touch floats/reals
    // (probably more efficient to lint gumbo contracts here rather than implementing a gumbo lint plugin)
    if (threadsWithContracts.nonEmpty || datatypesWithContracts.nonEmpty) {
      reporter.reports(errorMsgs)
    }

    // C threads' contracts are checked through Rust predicates, which the float restriction
    // above applies to as well; rather than fail a model whose Rust side is fine, leave them
    // unchecked when it bites.
    if (errorMsgs.nonEmpty) {
      cThreadsWithContracts = ISZ()
    }
    localStore = localStore + GumboRustPlugin.KEY_ctwc ~> ISZValue(cThreadsWithContracts)

    return (
      GumboRustPlugin.putThreadsWithContracts(threadsWithContracts,
        GumboRustPlugin.putDatatypesWithContracts(datatypesWithContracts, localStore)))
  }

  @strictpure override def canHandle(model: Aadl, options: HamrCli.CodegenOption, types: AadlTypes, symbolTable: SymbolTable, store: Store, reporter: Reporter): B =
    options.platform == HamrCli.CodegenHamrPlatform.Microkit &&
      !isDisabled(store) &&
      !store.contains(GumboRustPlugin.KEY_GumboRustPlugin) &&
      // may need the app contributions if we need to insert method-level contracts so
      // wait until that phase is done.  The component plugin depends on the typing and
      // api plugins so we can also add datatype invariants and/or integration constraints
      // if needed
      CRustComponentPlugin.hasCRustComponentContributions(store) /* &&

      NOTE: gumbo placeholder markers are now emitted for any missing GUMBO contract artifact

      (GumboRustPlugin.getThreadsWithContracts(store).nonEmpty ||
       GumboRustPlugin.getDatatypesWithContracts(store).nonEmpty ||
       GumboRustPlugin.getGclLibraryAnnexes(symbolTable).nonEmpty)
      */


  @strictpure def alreadyFinalized(store: Store): B = store.contains(s"FINALIZED_$name")

  @pure override def canFinalizeMicrokit(model: Aadl, options: HamrCli.CodegenOption, types: AadlTypes, symbolTable: SymbolTable, store: Store, reporter: Reporter): B = {
    val hasLibraryAnnexes: B = GumboRustPlugin.getGumboRustContributions(store) match {
      case Some(c) => c.getTheLibraryAnnexes.nonEmpty
      case _ => F
    }

    return (options.platform == HamrCli.CodegenHamrPlatform.Microkit &&
      !reporter.hasError &&
      !isDisabled(store) &&
      !alreadyFinalized(store) &&
      hasLibraryAnnexes)
  }


  @pure override def handle(model: Aadl,
                            options: HamrCli.CodegenOption,
                            types: AadlTypes,
                            symbolTable: SymbolTable,
                            store: Store,
                            reporter: Reporter): (Store, ISZ[Resource]) = {
    var localStore = store

    // GUMBOX's executable datatype invariants: none yet (plan step 5).  The spec predicates are
    // in the data_inv crate (GumboRustDataInv) and recorded apart from this map.
    var datatypeInvariants: Map[DataIdPath, ISZ[RAST.Fn]] = Map.empty

    // The GUMBO libraries' spec functions and the developer's realizations of their spec methods
    // live in data_inv (plan step 8, O10), rendered with data_inv's paths for calls of other
    // libraries; the library crates re-export them for Verus
    var libraryAnnexes: Map[String, GumboRustPlugin.LibraryAnnex] = Map.empty
    var librarySpecs: ISZ[GumboRustDataInv.LibrarySpecs] = ISZ()
    for (gclLib <- GumboRustPlugin.getGclLibraryAnnexes(symbolTable)) {
      assert(gclLib.name.size == 2 && gclLib.name(1) == "GUMBO__Library", gclLib.name.string)
      val name = gclLib.name(0)

      val (verusLibFuns, developerVerusUifs): (ISZ[RAST.Item], ISZ[RAST.Item]) = handleGclLibrary(
        gclLib, options, symbolTable, types,
        SlangExpUtil.withLibraryPaths(SlangExpUtil.dataInvLibraryPaths, localStore), reporter)

      librarySpecs = librarySpecs :+ GumboRustDataInv.LibrarySpecs(
        name = name,
        posOpt = gclLib.annex.posOpt,
        specFns = for (f <- verusLibFuns) yield f.prettyST,
        developerFns = for (d <- developerVerusUifs) yield
          (GumboRustPlugin.developerMethodName(d, GumboRustPlugin.developerVerusSuffix), d.prettyST))

      libraryAnnexes = libraryAnnexes + name ~> GumboRustPlugin.LibraryAnnex(
        rustItems = ISZ(),

        verusItems = verusLibFuns,
        verusDeveloperItems = developerVerusUifs,
        crateDeps = ISZ())
    }

    val (dataInvStore, dataInvResources, hasDataInv): (Store, ISZ[Resource], B) =
      GumboRustDataInv.generate(
        touchedTypes = MicrokitLinterPlugin.getTouchedTypes(localStore).orderedDependencies,
        libraries = librarySpecs,
        types = types,
        symbolTable = symbolTable,
        tp = CRustTypePlugin.getCRustTypeProvider(localStore).get,
        options = options,
        store = localStore,
        reporter = reporter)
    localStore = dataInvStore

    // data_inv's lemmas prove the witness defaults, and verifying data checks their Defaults'
    // `ensures` (plan step 2; nothing else verifies data, a plain Cargo dependency)
    val hasWitnesses: B = GumboRustWitness.getWitnesses(localStore) match {
      case Some(ws) => ws.witnesses.nonEmpty
      case _ => F
    }
    // the executable checkers, verified against data_inv's specs (plan step 5)
    val dataInvExecResources: ISZ[Resource] = GumboRustDataInv.getDataInv(localStore) match {
      case Some(dis) if hasDataInv =>
        GumboRustDataInvExec.generate(
          infos = dis.types,
          types = types,
          symbolTable = symbolTable,
          tp = CRustTypePlugin.getCRustTypeProvider(localStore).get,
          options = options,
          store = localStore,
          reporter = reporter)
      case _ => ISZ()
    }
    val hasDataInvExec: B = dataInvExecResources.nonEmpty

    var makefileVerusItems: ISZ[ST] =
      (if (hasWitnesses) ISZ[ST](st"make -C $${CRATES_DIR}/data verus") else ISZ[ST]()) ++
        (if (hasDataInv) ISZ[ST](st"make -C $${CRATES_DIR}/${GumboRustDataInv.crateName} verus") else ISZ[ST]()) ++
        (if (hasDataInvExec) ISZ[ST](st"make -C $${CRATES_DIR}/${GumboRustDataInvExec.crateName} verus") else ISZ[ST]())

    // A library whose functions call another library's needs that library's crate as a
    // dependency; listed in the order the libraries' crates are, so the output is stable.
    var libraryDeps: Map[String, Set[String]] = Map.empty
    var libraryPos: Map[String, Option[org.sireum.message.Position]] = Map.empty
    for (gclLib <- GumboRustPlugin.getGclLibraryAnnexes(symbolTable)) {
      libraryDeps = libraryDeps + gclLib.name(0) ~> GumboRustPlugin.libraryDependencies(gclLib.annex)
      libraryPos = libraryPos + gclLib.name(0) ~> gclLib.annex.posOpt
    }
    GumboRustPlugin.libraryDependencyCycle(libraryAnnexes.keys, libraryDeps) match {
      case Some(cycle) =>
        reporter.error(libraryPos.get(cycle(0)).get, MicrokitCodegen.toolName,
          st"GUMBO libraries call each other in a cycle: ${(cycle, " -> ")}. Each library is a Rust crate, and Cargo does not allow crates that depend on each other; move the functions they share into one library".render)
      case _ =>
    }
    for (k <- libraryAnnexes.keys) {
      val deps: Set[String] = libraryDeps.get(k).getOrElse(Set.empty[String])
      libraryAnnexes = libraryAnnexes + k ~> libraryAnnexes.get(k).get(
        crateDeps = for (d <- libraryAnnexes.keys if deps.contains(d)) yield d)
    }

    val crateDeps: ISZ[ST] = for (k <- libraryAnnexes.keys) yield st"""$k = { path = "../$k" }"""

    // the library crates verify their Verus items (plan step 8), after data_inv and each after the
    // libraries it calls
    for (k <- GumboRustPlugin.libraryOrder(libraryAnnexes.keys, libraryDeps)) {
      makefileVerusItems = makefileVerusItems :+ st"make -C $${CRATES_DIR}/$k verus"
    }

    // the D-Inv contract scaffolding (manifest region, notify markers) only in models with data
    // invariants (G5; plan step 3)
    val modelHasDInv: B = GumboRustDInvContracts.modelHasDInv(localStore)

    for (thread <- symbolTable.getThreads() if MicrokitUtil.isRusty(thread)) {
      var markers: ISZ[Marker] = ISZ()
      val threadPath = thread.path
      // Components whose policy is non-Verus (e.g. fully-generated monitors) skip
      // all Verus weaving here -- no struct/impl #[verus_verify], no entry-point
      // requires/ensures contracts -- so the emitted app is plain Rust.
      val genVerus: B = StoreUtil.getComponentGenProfile(threadPath, localStore).verusVerified
      val subclauseInfo = GumboRustUtil.getGumboSubclauseOrDummy(threadPath, symbolTable)
      val componentContributions = CRustComponentPlugin.getCRustComponentContributions(localStore)
      val threadContributions = componentContributions.componentContributions.get(threadPath).get
      var appUses = threadContributions.appUses
      var structDef = threadContributions.appStructDef
      var structImpl = threadContributions.appStructImpl.asInstanceOf[RAST.ImplBase]
      var r2u2SpecDef = threadContributions.appR2U2SpecDef
      var r2u2MonitorMethods = threadContributions.appR2U2MonitorMethods
      var moduleLevelEntries = threadContributions.moduleLevelEntries
      val crateDependencies = threadContributions.crateDependencies ++ crateDeps

      // the in ports' integration assumes as compute `requires` (B1, plan step 4)
      val integrationAssumes: ISZ[RAST.Expr] =
        if (genVerus && subclauseInfo.annex.integration.nonEmpty) integrationComputeAssumes(
          thread = thread,
          subclauseInfo = subclauseInfo,
          types = types,
          tp = CRustTypePlugin.getCRustTypeProvider(localStore).get,
          store = localStore,
          reporter = reporter)
        else ISZ()

      // whether the thread's GUMBOX and test generators check a D-Inv (plan step 5): a port or
      // state variable of a type with one, whether or not Verus verifies the component
      val usesDInvTypes: B = GumboRustDInvContracts.usesDInvTypes(
        thread = thread,
        stateVars = subclauseInfo.annex.state,
        types = types,
        tp = CRustTypePlugin.getCRustTypeProvider(localStore).get,
        store = localStore)

      // the thread's data-invariant clauses (plan step 3), for Verus-verified components only
      val dinv: GumboRustDInvContracts.ThreadDInv =
        if (genVerus) GumboRustDInvContracts.threadDInv(
          thread = thread,
          stateVars = subclauseInfo.annex.state,
          types = types,
          tp = CRustTypePlugin.getCRustTypeProvider(localStore).get,
          store = localStore)
        else GumboRustDInvContracts.emptyThreadDInv

      appUses = appUses :+ RAST.Use(ISZ(), RAST.IdentString("vstd::prelude::*"))

      // Only Verus-decorate the struct/impl for components whose policy says so;
      // fully-generated monitors (verusVerified=F) stay plain Rust.
      if (options.verusAttributeSyntax && genVerus) {
        val verusVerify = RAST.AttributeST(inner = F, content = st"verus_verify")
        structDef = structDef(attributes = structDef.attributes :+ verusVerify)
        structImpl = structImpl(attributes = structImpl.attributes :+ verusVerify)
      }

      var optStateVarInits: ISZ[RAST.Item] = ISZ()
      if (subclauseInfo.annex.state.nonEmpty) {
        val typeProvider = CRustTypePlugin.getCRustTypeProvider(localStore).get

        { // add testing apis to get/set the state variables
          var testingApis: ISZ[RAST.Item] = ISZ()
          for (sv <- subclauseInfo.annex.state) {
            val aadlType = typeProvider.getRepresentativeType(types.typeMap.get(sv.classifier).get)
            val np = typeProvider.getTypeNameProvider(aadlType)
            testingApis = testingApis :+ RAST.FnImpl(
              comments = ISZ(RAST.CommentRustDoc(ISZ(st"getter for GUMBO State Variable"))),
              visibility = RAST.Visibility.Public,
              sig = RAST.FnSig(
                ident = RAST.IdentString(s"get_${sv.name}"),
                fnHeader = RAST.FnHeader(F),
                fnDecl = RAST.FnDecl(
                  inputs = ISZ(),
                  outputs = RAST.FnRetTyImpl(RAST.TyPath(items = ISZ(np.qualifiedRustNameS), aadlType = Some(aadlType.classifier)))
                ),
                verusHeader = None(), generics = None()),
              attributes = ISZ(), meta =  ISZ(),
              verusAttributeSyntax = options.verusAttributeSyntax, contract = None(),
              body = Some(RAST.MethodBody(ISZ(RAST.BodyItemST(
                st"""unsafe {
                    |  match &crate::app {
                    |    Some(inner) => inner.${sv.name},
                    |    None => panic!("The app is None")
                    |  }
                    |}""" )))))

            val typ = RAST.TyPath(items = ISZ(np.qualifiedRustNameS), aadlType = Some(aadlType.classifier))
            testingApis = testingApis :+ RAST.FnImpl(
              comments = ISZ(RAST.CommentRustDoc(ISZ(st"setter for GUMBO State Variable"))),
              visibility = RAST.Visibility.Public,
              sig = RAST.FnSig(
                ident = RAST.IdentString(s"put_${sv.name}"),
                fnHeader = RAST.FnHeader(F),
                fnDecl = RAST.FnDecl(
                  inputs = ISZ(RAST.ParamImpl(ident = RAST.IdentString("value"), kind = typ)),
                  outputs = RAST.FnRetTyDefault()),
                verusHeader = None(), generics = None()),
              attributes = ISZ(), meta =  ISZ(),
              verusAttributeSyntax = options.verusAttributeSyntax, contract = None(),
              body = Some(RAST.MethodBody(ISZ(RAST.BodyItemST(
                st"""unsafe {
                    |  match &mut crate::app {
                    |    Some(inner) => inner.${sv.name} = value,
                    |    None => panic!("The app is None")
                    |  }
                    |}""" )))))
          }

          val testingContributions = CRustTestingPlugin.getCRustTestingContributions(localStore).get.testingContributions
          val existing = testingContributions.get(thread.path).get
          localStore = CRustTestingPlugin.putCRustTestingContributions(
            CRustTestingPlugin.CRustTestingContributions(
              testingContributions + thread.path ~> existing(testApiEntries = existing.testApiEntries ++ testingApis)),
            localStore
          )
        }

        { // add a Rust field to the struct definition for each state variable
          var stateVars: ISZ[RAST.StructField] = ISZ()
          for (sv <- subclauseInfo.annex.state) {
            val i = GumboRustUtil.processStateVariable(sv, types, typeProvider)
            stateVars = stateVars :+ i._1
            optStateVarInits = optStateVarInits :+ RAST.ItemST(i._2)
          }
          val m = Marker.createSlashMarker(GumboRustUtil.GumboMarkers.stateVar)
          markers = markers :+ m
          structDef = structDef(items = structDef.items :+ RAST.MarkerWrap(m, stateVars.asInstanceOf[ISZ[RAST.Item]], "\n", None()))
        }
      } else {
        val m = Marker.createSlashPlaceholderMarker(GumboRustUtil.GumboMarkers.stateVar)
        markers = markers :+ m
        structDef = structDef(items = structDef.items :+ RAST.MarkerPlaceholder(m))
      }

      if (subclauseInfo.annex.methods.nonEmpty) {

        var verusFuns: ISZ[RAST.Item] = ISZ()
        var developerUifFuns: ISZ[RAST.Item] = ISZ()
        for (m <- subclauseInfo.annex.methods) {
          m match {
            case g: GclSpecMethod =>
              val (gumboFunction, developerFunction) = GumboRustUtil.processGumboSpecMethod(
                m = g,

                owner = thread.classifier,
                optComponent = Some(thread),
                isLibraryMethod = F,

                target = TargetLanguage.verus,
                options = options,

                aadlTypes = types,
                tp = CRustTypePlugin.getCRustTypeProvider(localStore).get,
                gclSymbolTable = subclauseInfo.gclSymbolTable,
                store = localStore,
                reporter = reporter
              )

              verusFuns = verusFuns :+ gumboFunction
              developerUifFuns = developerUifFuns :+ developerFunction

            case g: GclBodyMethod =>
              verusFuns = verusFuns :+ GumboRustUtil.processGumboBodyMethod(
                m = g,

                owner = thread.classifier,
                optComponent = Some(thread),
                isLibraryMethod = F,

                target = TargetLanguage.verus,
                options = options,

                aadlTypes = types,
                tp = CRustTypePlugin.getCRustTypeProvider(localStore).get,
                gclSymbolTable = subclauseInfo.gclSymbolTable,
                store = localStore,
                reporter = reporter)
          }
        }

        val m = Marker.createSlashMarker(GumboRustUtil.GumboMarkers.gumboMethods)
        markers = markers :+ m
        val marked = RAST.MarkerWrap(m, verusFuns, "\n\n", None())


        val items: ISZ[RAST.Item] = if (options.verusAttributeSyntax) {
          // gumbo and uif functions use 'open', 'spec', etc so need to be wrapped in verus macro
          ISZ(RAST.MacCall(macName = "verus", items = ISZ[RAST.Item](marked) ++ developerUifFuns))
        } else {
          marked +: developerUifFuns
        }

        moduleLevelEntries = moduleLevelEntries ++ items

      } else {
        val m = Marker.createSlashPlaceholderMarker(GumboRustUtil.GumboMarkers.gumboMethods)
        markers = markers :+ m
        moduleLevelEntries = moduleLevelEntries :+ RAST.MarkerPlaceholder(m)
      }

      if (subclauseInfo.annex.integration.nonEmpty) {
        val (requires, ensures) = handleIntegrationConstraints(
          thread = thread,
          subclauseInfo = subclauseInfo,

          types = types,
          tp = CRustTypePlugin.getCRustTypeProvider(localStore).get,
          store = localStore,
          reporter = reporter)

        val crustApiContributions = CRustApiPlugin.getCRustApiContributions(localStore).get
        val componentApiContributions = crustApiContributions.apiContributions.get(threadPath).get

        var updatedPutApis: ISZ[RAST.Item] = ISZ()
        for (u <- componentApiContributions.appApiDefaultPutters) {
          u match {
            case fn: RAST.FnImpl =>
              val portId = ops.StringOps(fn.ident.string).replaceAllLiterally("put_", "")
              if (requires.contains(portId)) {
                val require = requires.get(portId).get
                updatedPutApis = updatedPutApis :+
                  fn(contract = Some(fn.contract.get(requires = fn.contract.get.requires :+ require)))
              } else {
                updatedPutApis = updatedPutApis :+ fn
              }
            case _ => updatedPutApis = updatedPutApis :+ u
          }
        }

        var updatedUnverifiedGetApis: ISZ[RAST.Item] = ISZ()
        for (u <- componentApiContributions.unverifiedGetApis) {
          u match {
            case fn: RAST.FnImpl =>
              val portId = ops.StringOps(fn.ident.string).replaceAllLiterally("unverified_get_", "")
              if (ensures.contains(portId)) {
                val ensure = ensures.get(portId).get
                updatedUnverifiedGetApis = updatedUnverifiedGetApis :+
                  fn(contract = Some(fn.contract.get(ensures = fn.contract.get.ensures :+ ensure)))
              } else {
                updatedUnverifiedGetApis = updatedUnverifiedGetApis :+ fn
              }
            case _ => updatedUnverifiedGetApis = updatedUnverifiedGetApis :+ u
          }
        }

        var updatedGetApis: ISZ[RAST.Item] = ISZ()
        for (u <- componentApiContributions.appApiDefaultGetters) {
          u match {
            case fn: RAST.FnImpl =>
              val portId = ops.StringOps(fn.ident.string).replaceAllLiterally("get_", "")
              if (ensures.contains(portId)) {
                val ensure = ensures.get(portId).get
                updatedGetApis = updatedGetApis :+
                  fn(contract = Some(fn.contract.get(ensures = fn.contract.get.ensures :+ ensure)))
              } else {
                updatedGetApis = updatedGetApis :+ fn
              }
            case _ => updatedGetApis = updatedGetApis :+ u
          }
        }

        val con = crustApiContributions.addApiContributions(threadPath,
          componentApiContributions(
            unverifiedGetApis = updatedUnverifiedGetApis,
            appApiDefaultPutters = updatedPutApis,
            appApiDefaultGetters = updatedGetApis))

        localStore = CRustApiPlugin.putCRustApiContributions(con, localStore)
      }

      if (subclauseInfo.annex.monitor.nonEmpty) {
        val crustApiContributions = CRustApiPlugin.getCRustApiContributions(localStore).get
        val componentApiContributions = crustApiContributions.apiContributions.get(threadPath).get
        val peekContributions = GumboR2U2Util.peekApiContributions(
          thread = thread,
          tp = CRustTypePlugin.getCRustTypeProvider(localStore).get,
          store = localStore)
        val updated = crustApiContributions.addApiContributions(
          threadPath,
          componentApiContributions.combine(peekContributions))
        localStore = CRustApiPlugin.putCRustApiContributions(updated, localStore)
      }

      // the D-Inv clauses of the getters, input peeks and setters, after the integration
      // constraints' and once the peeks exist (Codex step 3 review)
      if (dinv.getterEnsures.nonEmpty || dinv.putterRequires.nonEmpty) {
        val crustApiContributions = CRustApiPlugin.getCRustApiContributions(localStore).get
        val updated = crustApiContributions.addApiContributions(threadPath,
          GumboRustDInvContracts.weaveApi(crustApiContributions.apiContributions.get(threadPath).get, dinv))
        localStore = CRustApiPlugin.putCRustApiContributions(updated, localStore)
      }

      var updatedImplItems: ISZ[RAST.Item] = ISZ()
      for (i <- structImpl.items) {
        i match {
          case f: RAST.FnImpl =>
            if (f.ident.string == "new") {
              var b: Option[RAST.MethodBody] = None()
              if (optStateVarInits.nonEmpty) {
                b = f.body match {
                  case Some(RAST.MethodBody(ISZ(self: RAST.BodyItemSelf))) =>
                    val m = Marker.createSlashMarker(GumboRustUtil.GumboMarkers.stateVarInit)
                    markers = markers :+ m
                    val wrapper = RAST.MarkerWrap(m, optStateVarInits, ",\n", Some(","))
                    Some(RAST.MethodBody(ISZ(self(items = self.items :+ wrapper.prettyST))))
                  case _ => halt("Not expecting new to contain anything other than Self {...}")
                }
              } else{
                b = f.body match {
                  case Some(RAST.MethodBody(ISZ(self: RAST.BodyItemSelf))) =>
                    val m = Marker.createSlashPlaceholderMarker(GumboRustUtil.GumboMarkers.stateVarInit)
                    markers = markers :+ m
                    Some(RAST.MethodBody(ISZ(self(items = self.items :+ RAST.MarkerPlaceholder(m).prettyST))))
                  case _ => halt("Not expecting new to contain anything other than Self {...}")
                }
              }
              updatedImplItems = updatedImplItems :+ f(body = b)
            }
            else if (f.ident.string == "initialize" && genVerus) {
              val init: (Marker, RAST.FnImpl) = if (subclauseInfo.annex.initializes.nonEmpty) {
                handleInitialize(
                  fn = f,
                  thread = thread,
                  subclauseInfo = subclauseInfo,
                  dInvEnsures = dinv.initializeEnsures,
                  types = types,
                  tp = CRustTypePlugin.getCRustTypeProvider(localStore).get,
                  symbolTable = symbolTable,
                  store = localStore,
                  reporter = reporter)
              } else {
                handleInitializePlaceholder(f, initializationPutEnsures(thread, localStore) ++ dinv.initializeEnsures)
              }
              markers = markers :+ init._1
              val guarantees: ISZ[GclGuarantee] = subclauseInfo.annex.initializes match {
                case Some(inits) => inits.guarantees
                case _ => ISZ()
              }
              val stubPuts = initializeStubPuts(thread, guarantees, types,
                CRustTypePlugin.getCRustTypeProvider(localStore).get, localStore)
              val initFn: RAST.FnImpl = init._2.body match {
                case Some(body) if stubPuts.nonEmpty => init._2(body = Some(body(items = body.items ++ stubPuts)))
                case _ => init._2
              }
              updatedImplItems = updatedImplItems :+ initFn
            } else if (f.ident.string == "timeTriggered" && genVerus) {
              val compute: (ISZ[Marker], RAST.FnImpl) = if (subclauseInfo.annex.compute.nonEmpty) {
                handleCompute(
                  fn = f,
                  thread = thread,
                  subclauseInfo = subclauseInfo,
                  integrationAssumes = integrationAssumes,
                  dinv = dinv,
                  types = types,
                  tp = CRustTypePlugin.getCRustTypeProvider(localStore).get,
                  symbolTable = symbolTable,
                  store = localStore,
                  reporter = reporter)
              } else {
                handleComputePlaceholder(f, thread, subclauseInfo, integrationAssumes, dinv)
              }
              markers = markers ++ compute._1

              var timeTriggered: RAST.FnImpl = compute._2
              if (subclauseInfo.annex.monitor.nonEmpty) {
                val (monitorMethods, spec, monitorTimeTriggered) = handleComputeMonitor(
                  fn = compute._2,
                  thread = thread,
                  subclauseInfo = subclauseInfo,
                  dinv = dinv,
                  types = types,
                  tp = CRustTypePlugin.getCRustTypeProvider(localStore).get,
                  store = localStore,
                  reporter = reporter)
                r2u2SpecDef = Some(spec)
                r2u2MonitorMethods = monitorMethods
                timeTriggered = monitorTimeTriggered
              } else {
                r2u2MonitorMethods = ISZ()
              }
              updatedImplItems = updatedImplItems :+ timeTriggered
            } else if (f.ident.string == "notify" && genVerus && modelHasDInv) {
              // notify may change state variables between dispatches, so it keeps their D-Inv
              // (Codex step 3 review); the markers only in models with data invariants (G5)
              val (notifyMarkers, notifyFn) = handleNotify(f, dinv)
              markers = markers ++ notifyMarkers
              updatedImplItems = updatedImplItems :+ notifyFn
            } else {
              updatedImplItems = updatedImplItems :+ i
            }
          case _ => updatedImplItems = updatedImplItems :+ i
        }
      }

      var annotatedModuleLevelItems: ISZ[RAST.Item] = ISZ()
      val externalBodyAttr: ST =
        if (options.verusAttributeSyntax) st"verus_verify(external_body)"
        else st"verifier::external_body"
      for (f <- moduleLevelEntries) {
        f match {
          case (fi: RAST.FnImpl) if genVerus && (fi.ident.string == "log_info" || fi.ident.string == "log_warn_channel") =>
            val attrs = fi.attributes
            annotatedModuleLevelItems = annotatedModuleLevelItems :+ fi(
              attributes =  attrs :+ RAST.AttributeST(F, externalBodyAttr))
          case _ =>
            annotatedModuleLevelItems = annotatedModuleLevelItems :+ f
        }
      }
      moduleLevelEntries = annotatedModuleLevelItems

      localStore = CRustComponentPlugin.putComponentContributions(
        componentContributions.replaceComponentContributions(
          componentContributions.componentContributions + threadPath ~>
            threadContributions(
              markers = markers,
              requiresVerus = genVerus,
              requiresR2U2 = subclauseInfo.annex.monitor.nonEmpty,
              appUses = appUses,
              appStructDef = structDef,
              appStructImpl = structImpl(items = updatedImplItems),
              appR2U2SpecDef = r2u2SpecDef,
              appR2U2MonitorMethods = r2u2MonitorMethods,
              moduleLevelEntries = annotatedModuleLevelItems,
              crateDependencies = crateDependencies,
              gumboCrateDependencies =
                if (!modelHasDInv) None()
                else Some(
                  (if (dinv.needsDataInv || usesDInvTypes) ISZ[ST](st"""${GumboRustDataInv.crateName} = { path = "../${GumboRustDataInv.crateName}" }""") else ISZ[ST]()) ++
                    (if (usesDInvTypes && hasDataInvExec) ISZ[ST](st"""${GumboRustDataInvExec.crateName} = { path = "../${GumboRustDataInvExec.crateName}" }""") else ISZ[ST]())))),
        localStore)

      // the test controller has no contracts to verify, and is not part of the shipped build
      if (thread.path != TestSchedulerPlugin.controllerThreadPath(symbolTable.rootSystem.path)) {
        makefileVerusItems = makefileVerusItems :+ st"make -C $${CRATES_DIR}/${CRustComponentPlugin.componentCrateName(thread, localStore)} verus"
      }
    } // end processing thread's contracts

    localStore = MakefileUtil.addMakefileTargets(ISZ("system.mk"), ISZ(MakefileTarget(name = "verus", allowMultiple = F, dependencies = ISZ(), body = makefileVerusItems)), localStore)
    localStore = MakefileUtil.addMakefileTargets(ISZ("Makefile"), ISZ(MakefileTarget(name = "verus", allowMultiple = F, dependencies = ISZ(st"$${TOP_BUILD_DIR}/Makefile"), body = ISZ(st"$${MAKE} -C $${TOP_BUILD_DIR} verus"))), localStore)

    return (GumboRustPlugin.putGumboRustContributions(
      DefaultGumboRustContributions(datatypeInvariants, libraryAnnexes), localStore), dataInvResources ++ dataInvExecResources)
  }

  @pure def handleGclLibrary(gclLib: GclAnnexLibInfo,
                             options: HamrCli.CodegenOption,
                             symbolTable: SymbolTable,
                             types: AadlTypes,
                             store: Store,
                             reporter: Reporter): (ISZ[RAST.Item], ISZ[RAST.Item]) = {
    val GclAnnexLibInfo(annex, name, gclSymbolTable) = gclLib
    var gumboFuns: ISZ[RAST.Fn] = ISZ()
    var developerUifFuns: ISZ[RAST.Fn] = ISZ()

    for(m <- annex.methods) {
      m match {
        case g: GclSpecMethod =>
          val (libFun, developerLibFun) = GumboRustUtil.processGumboSpecMethod(
            m = g,

            owner = gclLib.name,
            optComponent = None(),
            isLibraryMethod = T,

            target = TargetLanguage.verus,
            options = options,

            aadlTypes = types,
            tp = CRustTypePlugin.getCRustTypeProvider(store).get,
            gclSymbolTable = gclSymbolTable,
            store = store,
            reporter = reporter)

          gumboFuns = gumboFuns :+ libFun
          developerUifFuns = developerUifFuns :+ developerLibFun

        case g: GclBodyMethod =>
          gumboFuns = gumboFuns :+ GumboRustUtil.processGumboBodyMethod(
            m = g,

            owner = gclLib.name,
            optComponent = None(),
            isLibraryMethod = T,

            target = TargetLanguage.verus,
            options = options,

            aadlTypes = types,
            tp = CRustTypePlugin.getCRustTypeProvider(store).get,
            gclSymbolTable = gclSymbolTable,
            store = store,
            reporter = reporter)
      }
    }

    return (gumboFuns.asInstanceOf[ISZ[RAST.Item]], developerUifFuns.asInstanceOf[ISZ[RAST.Item]])
  }

  @pure def handleIntegrationConstraints(thread: AadlThread,
                                         subclauseInfo: GclAnnexClauseInfo,

                                         types: AadlTypes,
                                         tp: CRustTypeProvider,
                                         store: Store,
                                         reporter: Reporter): (Map[String, RAST.Expr], Map[String, RAST.Expr]) = {
    var requires: Map[String, RAST.Expr] = Map.empty
    var ensures: Map[String, RAST.Expr] = Map.empty

    for (p <- thread.getPorts()) {
      subclauseInfo.gclSymbolTable.integrationMap.get(p) match {
        case Some(spec) =>
          // integration constraints restrict a port's payload, so GclResolver only
          // allows them on payload-carrying ports; pure event ports the thread owns
          // never appear in integrationMap and are simply skipped by this loop
          val isEvent: B = p match {
            case i: AadlEventDataPort => T
            case i: AadlDataPort => F
            case x => halt(s"Infeasible: integration constraints cannot be applied to ${x.identifier} which is not a data or event data port")
          }
          spec match {
            case a: GclAssume =>
              // assume integration clauses can only be applied to incoming ports.  The api therefore
              // ensures that the getter's return value will satisfy the assume clause.

              val subs = Map.empty[String, String] + p.identifier ~>
                s"${CRustApiPlugin.apiResultName}${if (isEvent) ".unwrap()" else ""}"

              val rspec: RAST.Expr = GumboRustUtil.processGumboSpecH(
                spec = a,
                component = thread,
                context = Context.integration_constraint,
                substitutions = subs,
                isAssumeRequires = F,
                // becomes a postcondition of the port's `&mut self` getter
                isGuaranteeEnsures = T,
                types = types,
                tp = tp,
                gclSymbolTable = subclauseInfo.gclSymbolTable,
                store = store,
                reporter = reporter)

              if (isEvent) {
                ensures = ensures + p.identifier ~> RAST.ExprST(
                  st"""(res.is_none() ||
                      |  ${rspec.prettyST})""")
              } else {
                ensures = ensures + p.identifier ~> rspec
              }

            case g: GclGuarantee =>
              // guarantee integration clauses can only be applied to outgoing ports.  They become
              // requirements on the param value passed to the api -- the param's name will always be 'value'

              val subs = Map.empty[String, String] + p.identifier ~> s"${CRustApiPlugin.apiParameterName}"
              requires = requires + p.identifier ~> GumboRustUtil.processGumboSpecH(
                spec = g,
                component = thread,
                context = Context.integration_constraint,

                substitutions = subs,

                isAssumeRequires = F,

                isGuaranteeEnsures = F,

                types = types,
                tp = tp,
                gclSymbolTable = subclauseInfo.gclSymbolTable,
                store = store,
                reporter = reporter)
          }
        case _ =>
      }
    }
    return (requires, ensures)
  }

  // B1 (GumboVerusInvariants-design.md §5.2, plan step 4): each in port's integration assume
  // also becomes a compute `requires` on the port's ghost state, `old(api).p` (an event data
  // port: none, or the assume of its value), so contracts that name the port without calling its
  // getter can rely on it.  Sound for the same reason as the getter's `ensures`: sys-VC treats
  // integration assumes as dispatch premises, discharged per connection.
  @pure def integrationComputeAssumes(thread: AadlThread,
                                      subclauseInfo: GclAnnexClauseInfo,
                                      types: AadlTypes,
                                      tp: CRustTypeProvider,
                                      store: Store,
                                      reporter: Reporter): ISZ[RAST.Expr] = {
    var ret: ISZ[RAST.Expr] = ISZ()
    for (p <- thread.getPorts() if p.direction == Direction.In) {
      subclauseInfo.gclSymbolTable.integrationMap.get(p) match {
        case Some(a: GclAssume) =>
          val isEvent: B = p.isInstanceOf[AadlEventDataPort]
          val ghost = s"old(api).${p.identifier}"
          val rspec: RAST.Expr = GumboRustUtil.processGumboSpecH(
            spec = a,
            component = thread,
            context = Context.integration_constraint,
            // as for the getter's `ensures`: an integration constraint names only its port, which
            // the substitution replaces (with isAssumeRequires the renderer would take the port
            // for a state variable, old(self).p, before substituting)
            isAssumeRequires = F,
            isGuaranteeEnsures = T,
            substitutions = Map.empty[String, String] + p.identifier ~> s"$ghost${if (isEvent) ".unwrap()" else ""}",
            types = types,
            tp = tp,
            gclSymbolTable = subclauseInfo.gclSymbolTable,
            store = store,
            reporter = reporter)
          ret = ret :+ (
            if (isEvent) RAST.ExprST(
              st"""($ghost.is_none() ||
                  |  ${rspec.prettyST})""")
            else rspec)
        case _ =>
      }
    }
    return ret
  }

  @pure def handleInitialize(fn: RAST.FnImpl,
                             thread: AadlThread,
                             subclauseInfo: GclAnnexClauseInfo,
                             // the D-Inv of the state variables and out data ports at exit (plan step 3)
                             dInvEnsures: ISZ[RAST.Expr],

                             types: AadlTypes,
                             tp: CRustTypeProvider,
                             symbolTable: SymbolTable,
                             store: Store,
                             reporter: Reporter): (Marker, RAST.FnImpl) = {
    assert (fn.contract.isEmpty, "who filled this in already?")

    val ensures: ISZ[RAST.Expr] = for (g <- subclauseInfo.annex.initializes.get.guarantees) yield
      GumboRustUtil.processGumboSpec(
        spec = g,
        component = thread,
        context = Context.initialize_clause,

        isAssumeRequires = F,
        isGuaranteeEnsures = T,

        types = types,
        tp = tp,
        gclSymbolTable = subclauseInfo.gclSymbolTable,
        store = store,
        reporter = reporter)


    val ensuresMarker = Marker.createSlashMarker(GumboRustUtil.GumboMarkers.initializationEnsures)
    return (ensuresMarker, fn(contract = Some(RAST.FnContract(
      optRequiresMarker = None(),
      requires = ISZ(),
      optEnsuresMarker = Some(ensuresMarker),
      ensures = ensures ++ initializationPutEnsures(thread, store) ++ dInvEnsures))))
  }

  // For a component without GUMBO initialize guarantees: just the put obligations and the
  // D-Inv of its out data ports (and state variables), or a placeholder marker if there are none
  @pure def handleInitializePlaceholder(fn: RAST.FnImpl, putEnsures: ISZ[RAST.Expr]): (Marker, RAST.FnImpl) = {
    val m: Marker =
      if (putEnsures.isEmpty) Marker.createSlashPlaceholderMarker(GumboRustUtil.GumboMarkers.initializationEnsures)
      else Marker.createSlashMarker(GumboRustUtil.GumboMarkers.initializationEnsures)
    return (m, fn(contract = Some(RAST.FnContract(
      optRequiresMarker = None(),
      requires = ISZ(),
      optEnsuresMarker = Some(m),
      ensures = putEnsures))))
  }

  // AADL requires a component to put every output data port in its initialize entry point:
  // one ensures clause per application output data port, on the port's put flag (O3,
  // GumboVerusInvariants-design.md).  Synthetic state-variable ports are not application ports.
  @pure def initializationPutEnsures(thread: AadlThread, store: Store): ISZ[RAST.Expr] = {
    var r: ISZ[RAST.Expr] = ISZ()
    for (p <- thread.getPorts() if CRustApiUtil.hasPutFlag(p) && !StoreUtil.isSynthetic(p.path, store)) {
      r = r :+ RAST.ExprST(
        st"""// AADL: initialize puts output data port ${p.identifier}
            |final(api).${CRustApiUtil.putFlagName(p)}""")
    }
    return r
  }

  // The generated initialize stub's puts (O3): for each application output data port, a put of
  // the value a GUMBO initialize guarantee fixes -- a conjunct `api.<p> == <e>` (either way
  // round) whose <e> mentions no port or state variable -- else a TODO.  These are only stub
  // lines: the body is written once, into the developer's file (decided 2026-12-18).
  @pure def initializeStubPuts(thread: AadlThread,
                               guarantees: ISZ[GclGuarantee],
                               types: AadlTypes,
                               tp: CRustTypeProvider,
                               store: Store): ISZ[RAST.BodyItem] = {
    val outPorts: ISZ[AadlPort] =
      thread.getPorts().filter((p: AadlPort) => CRustApiUtil.hasPutFlag(p) && !StoreUtil.isSynthetic(p.path, store))
    if (outPorts.isEmpty) {
      return ISZ()
    }

    @pure def conjuncts(e: SAST.Exp): ISZ[SAST.Exp] = {
      e match {
        case b: SAST.Exp.Binary if b.op == SAST.Exp.BinaryOp.And || b.op == SAST.Exp.BinaryOp.CondAnd =>
          return conjuncts(b.left) ++ conjuncts(b.right)
        case _ => return ISZ(e)
      }
    }

    // the output data port `api.<p>` that e names, if any
    @pure def portOf(e: SAST.Exp): Option[String] = {
      e match {
        case s: SAST.Exp.Select =>
          s.receiverOpt match {
            case Some(r: SAST.Exp.Ident) if r.id.value == "api" &&
              ops.ISZOps(outPorts).exists((p: AadlPort) => p.identifier == s.id.value) =>
              return Some(s.id.value)
            case _ => return None()
          }
        case _ => return None()
      }
    }

    // Only values that are executable in a verified initialize body: literals, names (enum
    // elements, constants), selects of them, operators other than implication, and if.  Calls
    // (component GUMBO functions are spec-only), quantifiers and implications (rendered as
    // Verus macros) get a TODO instead (Codex 0c review, P2).
    @pure def isSimpleValue(e: SAST.Exp): B = {
      e match {
        case _: SAST.Lit => return T
        case i: SAST.Exp.StringInterpolate => return i.args.isEmpty
        case _: SAST.Exp.Ident => return T
        case s: SAST.Exp.Select =>
          s.receiverOpt match {
            case Some(r) => return isSimpleValue(r)
            case _ => return T
          }
        case u: SAST.Exp.Unary => return isSimpleValue(u.exp)
        case b: SAST.Exp.Binary =>
          return b.op != SAST.Exp.BinaryOp.Imply && b.op != SAST.Exp.BinaryOp.CondImply &&
            isSimpleValue(b.left) && isSimpleValue(b.right)
        case i: SAST.Exp.If => return isSimpleValue(i.cond) && isSimpleValue(i.thenExp) && isSimpleValue(i.elseExp)
        case _ => return F
      }
    }

    // the exec Rust rendering of e, if e is a simple value that mentions no port or state
    // variable (their Verus renderings are old(..)/final(..) references) and translates
    // without errors
    @pure def constantValue(e: SAST.Exp): Option[ST] = {
      if (!isSimpleValue(e)) {
        return None()
      }
      val r = Reporter.create
      val asSpec = SlangExpUtil.rewriteExp(e, thread.classifier, Some(thread), Context.initialize_clause,
        F, T, TargetLanguage.verus, tp, types, store, r).render
      if (ops.StringOps(asSpec).stringIndexOf("final(") >= 0 || ops.StringOps(asSpec).stringIndexOf("old(") >= 0) {
        return None()
      }
      val asExec = SlangExpUtil.rewriteExp(e, thread.classifier, Some(thread), Context.initialize_clause,
        F, F, TargetLanguage.rust, tp, types, store, r)
      return if (r.hasError) None() else Some(asExec)
    }

    var fixed: Map[String, (String, ST)] = Map.empty // port -> (guarantee id, exec value)
    for (g <- guarantees; c <- conjuncts(g.exp)) {
      c match {
        case b: SAST.Exp.Binary if b.op == SAST.Exp.BinaryOp.Eq =>
          val (portOpt, valueExp): (Option[String], SAST.Exp) =
            if (portOf(b.left).nonEmpty) (portOf(b.left), b.right) else (portOf(b.right), b.left)
          portOpt match {
            case Some(p) if !fixed.contains(p) =>
              constantValue(valueExp) match {
                case Some(v) => fixed = fixed + p ~> ((g.id, v))
                case _ =>
              }
            case _ =>
          }
        case _ =>
      }
    }

    var items: ISZ[RAST.BodyItem] = ISZ(RAST.BodyItemST(
      st"""
          |// AADL requires initialize to put every output data port (Verus checks it)"""))
    for (p <- outPorts) {
      fixed.get(p.identifier) match {
        case Some((id, v)) =>
          items = items :+ RAST.BodyItemST(st"api.put_${p.identifier}($v); // initial value from GUMBO guarantee $id")
        case _ =>
          items = items :+ RAST.BodyItemST(st"// TODO: put an initial value on output data port ${p.identifier}")
      }
    }
    return items
  }

  @pure def handleCompute(fn: RAST.FnImpl,
                          thread: AadlThread,
                          subclauseInfo: GclAnnexClauseInfo,
                          // the in ports' integration assumes (B1, plan step 4), after the GUMBO assumes
                          integrationAssumes: ISZ[RAST.Expr],
                          // the D-Inv clauses (plan step 3), after those
                          dinv: GumboRustDInvContracts.ThreadDInv,

                          types: AadlTypes,
                          tp: CRustTypeProvider,
                          symbolTable: SymbolTable,
                          store: Store,
                          reporter: Reporter): (ISZ[Marker], RAST.FnImpl) = {
    assert (fn.contract.isEmpty, "who filled this in already?")

    // general assumes clauses
    val requires: ISZ[RAST.Expr] = getAadlRequires(thread) ++
      (for (r <- subclauseInfo.annex.compute.get.assumes) yield
        GumboRustUtil.processGumboSpec(
          spec = r,
          component = thread,
          context = Context.compute_clause,
          isAssumeRequires = T,
          isGuaranteeEnsures = F,
          types = types,
          tp = tp,
          gclSymbolTable = subclauseInfo.gclSymbolTable,
          store = store,
          reporter = reporter)) ++ integrationAssumes ++ dinv.computeRequires

    val ensures: ISZ[RAST.Expr] = {
      // general ensures clauses
      (for (r <- subclauseInfo.annex.compute.get.guarantees) yield
        GumboRustUtil.processGumboSpec(
          spec = r,
          component = thread,
          context = Context.compute_clause,
          isAssumeRequires = F,
          isGuaranteeEnsures = T,
          types = types,
          tp = tp,
          gclSymbolTable = subclauseInfo.gclSymbolTable,
          store = store,
          reporter = reporter)) ++
        // gumbo compute cases clauses
        (for (c <- subclauseInfo.annex.compute.get.cases) yield
          GumboRustUtil.processGumboCase(
            c = c,
            component = thread,
            store = store,
            aadlTypes = types ,
            tp = tp,
            gclSymbolTable = subclauseInfo.gclSymbolTable,
            reporter = reporter)) ++ getAlertEnsures(subclauseInfo) ++ dinv.computeEnsures
    }

    var optEnsuresMarker: Option[Marker] = None()
    var optRequiresMarker: Option[Marker] = None()
    var markers: ISZ[Marker] = ISZ()

    if (requires.nonEmpty) {
      val m = Marker.createSlashMarker(GumboRustUtil.GumboMarkers.timeTriggeredRequires)
      markers = markers :+ m
      optRequiresMarker = Some(m)
    } else {
      val p = Marker.createSlashPlaceholderMarker(GumboRustUtil.GumboMarkers.timeTriggeredRequires)
      markers = markers :+ p
      optRequiresMarker = Some(p)
    }

    if (ensures.nonEmpty) {
      val m = Marker.createSlashMarker(GumboRustUtil.GumboMarkers.timeTriggeredEnsures)
      markers = markers :+ m
      optEnsuresMarker = Some(m)
    } else {
      val p = Marker.createSlashPlaceholderMarker(GumboRustUtil.GumboMarkers.timeTriggeredEnsures)
      markers = markers :+ p
      optEnsuresMarker = Some(p)
    }

    return (markers,
      fn(contract = Some(RAST.FnContract(
        optRequiresMarker = optRequiresMarker,
        requires = requires,
        optEnsuresMarker = optEnsuresMarker,
        ensures = ensures))))
  }

  // Require outgoing event ports to be empty before user code runs.
  @pure def getAadlRequires(thread: AadlThread): ISZ[RAST.Expr] = {
    val outputPorts: ISZ[ST] = for (port <- thread.getPorts()
                                    if !port.isInstanceOf[AadlDataPort] &&
                                      port.direction == Direction.Out) yield
      st"old(api).${port.identifier}.is_none()"
    if (outputPorts.nonEmpty) {
      return ISZ(RAST.ExprST(st"""// assume AADL_Requirement
                                    |//   All outgoing event ports must be empty
                                    |${(outputPorts, ",\n")}"""))
    }
    return ISZ()
  }

  // Reserve alert ports for verdicts published by the R2U2 monitor.
  @pure def getAlertEnsures(subclauseInfo: GclAnnexClauseInfo): ISZ[RAST.Expr] = {
    subclauseInfo.annex.monitor match {
      case Some(monitor) if monitor.alerts.nonEmpty =>
        val alertPorts: ISZ[ST] = for (alert <- monitor.alerts) yield
          st"old(api).${alert.portId} == final(api).${alert.portId}"
        return ISZ(RAST.ExprST(st"""// guarantee Monitor_Requirement
                                   |//   Alert ports are reserved for the monitor
                                   |${(alertPorts, ",\n")}"""))
      case _ => return ISZ()
    }
  }

  @pure def handleComputePlaceholder(fn: RAST.FnImpl,
                                     thread: AadlThread,
                                     subclauseInfo: GclAnnexClauseInfo,
                                     integrationAssumes: ISZ[RAST.Expr],
                                     dinv: GumboRustDInvContracts.ThreadDInv): (ISZ[Marker], RAST.FnImpl) = {
    // don't add the AADL requirements (i.e. outgoing ports are empty) when there is no monitor or gumbo
    // compute clause in the model; the in ports' integration assumes (B1, plan step 4) and the
    // D-Inv clauses (plan step 3) whenever there are any
    val requires: ISZ[RAST.Expr] =
      (if (subclauseInfo.annex.monitor.nonEmpty) getAadlRequires(thread) else ISZ[RAST.Expr]()) ++
        integrationAssumes ++ dinv.computeRequires
    val requiresMarker: Marker = if (requires.nonEmpty) {
      Marker.createSlashMarker(GumboRustUtil.GumboMarkers.timeTriggeredRequires)
    } else {
      Marker.createSlashPlaceholderMarker(GumboRustUtil.GumboMarkers.timeTriggeredRequires)
    }
    val ensures: ISZ[RAST.Expr] = getAlertEnsures(subclauseInfo) ++ dinv.computeEnsures
    val ensuresMarker: Marker = if (ensures.nonEmpty) {
      Marker.createSlashMarker(GumboRustUtil.GumboMarkers.timeTriggeredEnsures)
    } else {
      Marker.createSlashPlaceholderMarker(GumboRustUtil.GumboMarkers.timeTriggeredEnsures)
    }
    val markers: ISZ[Marker] = ISZ(requiresMarker, ensuresMarker)
    return (markers,
      fn(contract = Some(RAST.FnContract(
        optRequiresMarker = Some(requiresMarker),
        requires = requires,
        optEnsuresMarker = Some(ensuresMarker),
        ensures = ensures))))
  }

  // notify's contract (plan step 3): it may change state variables between dispatches, so it
  // assumes and keeps their D-Inv.  Placeholders when the component has none.
  @pure def handleNotify(fn: RAST.FnImpl, dinv: GumboRustDInvContracts.ThreadDInv): (ISZ[Marker], RAST.FnImpl) = {
    val requiresMarker: Marker =
      if (dinv.stateRequires.nonEmpty) Marker.createSlashMarker(GumboRustUtil.GumboMarkers.notifyRequires)
      else Marker.createSlashPlaceholderMarker(GumboRustUtil.GumboMarkers.notifyRequires)
    val ensuresMarker: Marker =
      if (dinv.stateEnsures.nonEmpty) Marker.createSlashMarker(GumboRustUtil.GumboMarkers.notifyEnsures)
      else Marker.createSlashPlaceholderMarker(GumboRustUtil.GumboMarkers.notifyEnsures)
    return (ISZ(requiresMarker, ensuresMarker),
      fn(contract = Some(RAST.FnContract(
        optRequiresMarker = Some(requiresMarker),
        requires = dinv.stateRequires,
        optEnsuresMarker = Some(ensuresMarker),
        ensures = dinv.stateEnsures))))
  }

  @pure def handleComputeMonitor(fn: RAST.FnImpl,
                                 thread: AadlThread,
                                 subclauseInfo: GclAnnexClauseInfo,
                                 // the verdict handler runs after compute and may change state, so it
                                 // keeps the D-Inv (Codex step 3 review)
                                 dinv: GumboRustDInvContracts.ThreadDInv,
                                 types: AadlTypes,
                                 tp: CRustTypeProvider,
                                 store: Store,
                                 reporter: Reporter): (ISZ[RAST.Item], RAST.R2U2SpecDef, RAST.FnImpl) = {
    var specs = RAST.R2U2SpecDef(structs = ISZ(), enums = ISZ(), inputs = ISZ(), defines = ISZ(), ftspecs = ISZ(), ptspecs = ISZ())
    var monitorInputs: Map[String, GumboR2U2Util.R2U2MonitorInput] = Map.empty

    for (guarantee <- subclauseInfo.annex.monitor.get.guarantees) {
      val (c2poSpec, tense, inputs) = GumboRustUtil.processGumboSpecR2U2(
        spec = guarantee,
        component = thread,
        context = Context.monitor_clause,
        isAssumeRequires = F,
        types = types,
        tp = tp,
        stateVars = subclauseInfo.annex.state,
        store = store,
        reporter = reporter)
      tense match {
        case GumboC2POUtil.SpecTense.Future => specs = specs(ftspecs = specs.ftspecs :+ c2poSpec)
        case GumboC2POUtil.SpecTense.Past => specs = specs(ptspecs = specs.ptspecs :+ c2poSpec)
      }
      monitorInputs = monitorInputs ++ inputs.entries
    }

    val expandedInputs: (RAST.R2U2SpecDef, Map[String, GumboR2U2Util.R2U2MonitorInput]) =
      GumboR2U2Util.expandStructInputs(specs, monitorInputs)
    specs = expandedInputs._1
    monitorInputs = expandedInputs._2

    val ports: Map[String, AadlPort] = Map.empty[String, AadlPort] ++
      (thread.getPorts().map((port: AadlPort) => port.identifier ~> port))
    var referencedInputPorts: Set[String] = Set.empty
    var referencedOutputPorts: Set[String] = Set.empty
    for (monitorInput <- monitorInputs.values; portId <- monitorInput.referencedPorts.elements) {
      ports.get(portId) match {
        case Some(port) if port.direction == Direction.In =>
          referencedInputPorts = referencedInputPorts + portId
        case Some(port) if port.direction == Direction.Out =>
          referencedOutputPorts = referencedOutputPorts + portId
        case _ =>
      }
    }

    var preItems: ISZ[RAST.BodyItem] = ISZ()
    var postItems: ISZ[RAST.BodyItem] = ISZ()
    var inputGets: ISZ[RAST.BodyItem] = ISZ()
    for (port <- thread.getPorts().filter(p => p.direction == Direction.In)
         if referencedInputPorts.contains(port.identifier) &&
           !StoreUtil.isSynthetic(port.path, store)) {
      preItems = preItems :+ RAST.BodyItemST(
        st"let ${port.identifier} = api.peek_${port.identifier}();")
      inputGets = inputGets :+ RAST.BodyItemST(
        st"let ${port.identifier} = api.get_${port.identifier}();")
    }
    for (port <- thread.getPorts().filter(p => p.direction == Direction.Out)
         if referencedOutputPorts.contains(port.identifier)) {
      postItems = postItems :+ RAST.BodyItemST(
        st"let ${port.identifier} = api.peek_${port.identifier}();")
    }
    if (preItems.nonEmpty) { preItems = preItems :+ RAST.BodyItemST(st"") }
    if (postItems.nonEmpty) { postItems = postItems :+ RAST.BodyItemST(st"") }
    val monitorInstance = RAST.BodyItemST(
      st"""let r2u2_monitor = unsafe {
          |  R2U2_MONITOR.as_mut().expect("R2U2 monitor used before initialization")
          |};""")
    preItems = preItems :+ monitorInstance :+ RAST.BodyItemST(st"")
    postItems = postItems :+ monitorInstance :+ RAST.BodyItemST(st"")

    var index = 0
    for (entry <- monitorInputs.entries) {
      val name: String = entry._1
      val monitorInput: GumboR2U2Util.R2U2MonitorInput = entry._2
      val typeName: String = monitorInput.enumTypeOpt match {
        case Some(enumType) => // Check if enum type and adjust type name to enum type name
          if (!ops.ISZOps(specs.enums).exists(existing => existing.name == enumType.name)) {
            specs = specs(enums = specs.enums :+ enumType)
          }
          enumType.name
        case _ => monitorInput.arrayTypeOpt match {
          // Check if array type and adjust type name to array syntax
          case Some(arrayType) => s"${arrayType.elementType.string}[${arrayType.size}]"
          case _ => monitorInput.expType.string
        }
      }
      specs = specs(inputs = specs.inputs :+ RAST.R2U2InputDef(
        name, typeName, index, monitorInput.arrayTypeOpt.map(t => t.size)))
      val loadSignal: RAST.BodyItem = monitorInput.expType match {
        case GumboC2POUtil.C2POType.bool =>
          RAST.BodyItemST(st"""r2u2_core::load_bool_signal(&mut r2u2_monitor.monitor, $index, ${monitorInput.exp.prettyST}); // Loading signal $name into index $index""")
        case GumboC2POUtil.C2POType.int =>
          RAST.BodyItemST(st"""r2u2_core::load_int_signal(&mut r2u2_monitor.monitor, $index, (${monitorInput.exp.prettyST}) as i32); // Loading signal $name into index $index""")
        case GumboC2POUtil.C2POType.float =>
          RAST.BodyItemST(st"""r2u2_core::load_float_signal(&mut r2u2_monitor.monitor, $index, (${monitorInput.exp.prettyST}) as f64); // Loading signal $name into index $index""")
        case GumboC2POUtil.C2POType.enumeration =>
          RAST.BodyItemST(st"""r2u2_core::load_int_signal(&mut r2u2_monitor.monitor, $index, ${monitorInput.exp.prettyST} as i32); // Loading enum signal $name into index $index""")
        case GumboC2POUtil.C2POType.array =>
          val arrayType: GumboC2POUtil.C2POArray = monitorInput.arrayTypeOpt.get
          arrayType.elementType match {
            case GumboC2POUtil.C2POType.bool =>
              RAST.BodyItemST(st"""r2u2_core::load_bool_array(&mut r2u2_monitor.monitor, $index, &${monitorInput.exp.prettyST}); // Loading array signal $name into indices $index..${index + arrayType.size - 1}""")
            case GumboC2POUtil.C2POType.int =>
              RAST.BodyItemST(st"""r2u2_core::load_int_array(&mut r2u2_monitor.monitor, $index, &(${monitorInput.exp.prettyST}).map(|value| value as i32)); // Loading array signal $name into indices $index..${index + arrayType.size - 1}""")
            case GumboC2POUtil.C2POType.float =>
              RAST.BodyItemST(st"""r2u2_core::load_float_array(&mut r2u2_monitor.monitor, $index, &(${monitorInput.exp.prettyST}).map(|value| value as f64)); // Loading array signal $name into indices $index..${index + arrayType.size - 1}""")
            case _ => halt("Unsupported R2U2 array element type")
          }
        case GumboC2POUtil.C2POType.struct => halt("R2U2 struct input was not expanded")
      }
      val referencesOutput = ops.ISZOps(monitorInput.referencedPorts.elements).exists(
        portId => referencedOutputPorts.contains(portId))
      // Output ports and current state variables are observed after dispatch.
      if (referencesOutput || monitorInput.isPostStateVar) {
        postItems = postItems :+ loadSignal
      } else {
        preItems = preItems :+ loadSignal
      }
      monitorInput.arrayTypeOpt match {
        case Some(arrayType) => index = index + arrayType.size // Increment mapping index by array size
        case _ => index = index + 1
      }
    }

    if (postItems.nonEmpty) { postItems = postItems :+ RAST.BodyItemST(st"") }
    val orderedSpecs = specs.ftspecs ++ specs.ptspecs
    val outputItems = GumboR2U2Util.processRustOutputs(
      thread = thread,
      orderedSpecs = orderedSpecs,
      alerts = subclauseInfo.annex.monitor.get.alerts)
    postItems = postItems ++ outputItems

    val propertyVariants: ISZ[ST] = for (spec <- orderedSpecs) yield st"${spec.id},"
    val alertSpecNumbers = GumboR2U2Util.getAlertSpecNumbers(
      orderedSpecs, subclauseInfo.annex.monitor.get.alerts)
    var nonAlertHandlerCases: ISZ[ST] = ISZ()
    for (i <- 0 until orderedSpecs.size
         if !ops.ISZOps(alertSpecNumbers.values).contains(i)) {
        val specId = orderedSpecs(i).id
        nonAlertHandlerCases = nonAlertHandlerCases :+ st"""R2U2Property::$specId => {
            |  match verdict {
            |    Some(true) => log_info("$specId is currently True"),
            |    Some(false) => log_info("$specId is currently False"),
            |    None => log_info("$specId is currently unknown"),
            |  }
            |},"""
    }
    val threadId = MicrokitUtil.getComponentIdPath(thread)
    val verdictHandlerMarker = Marker.createSlashMarker(CRustComponentPlugin.MarkerR2U2VerdictHandler)
    val verdictHandler = fn(
      sig = fn.sig(
        ident = RAST.IdentString("handle_r2u2_verdict"),
        fnDecl = fn.sig.fnDecl(
          inputs = fn.sig.fnDecl.inputs ++ ISZ[RAST.Param](
            RAST.ParamFixMe(st"property: R2U2Property"),
            RAST.ParamFixMe(st"verdict: Option<bool>")),
          outputs = RAST.FnRetTyDefault())),
      comments = ISZ(),
      attributes = ISZ(),
      visibility = RAST.Visibility.Public,
      meta = ISZ(),
      verusAttributeSyntax = F,
      contract = Some(RAST.FnContract(
        optRequiresMarker = None(),
        requires = dinv.computeRequires,
        optEnsuresMarker = None(),
        ensures = getAlertEnsures(subclauseInfo) ++ dinv.verdictHandlerEnsures)),
      body = Some(RAST.MethodBody(ISZ(RAST.BodyItemST(
        st"""${verdictHandlerMarker.beginMarker}
            |// Optional implementation placeholder for handling R2U2 verdicts.
            |match property {
            |  ${(nonAlertHandlerCases, "\n")}
            |  _ => {}
            |}
            |${verdictHandlerMarker.endMarker}""")))))
    val monitorApiItems = RAST.ItemST(
      st"""verus! {
          |  #[allow(non_camel_case_types)]
          |  pub enum R2U2Property {
          |    ${(propertyVariants, "\n")}
          |  }
          |
          |  impl $threadId {
          |    ${verdictHandler.prettyST}
          |  }
          |}""")

    var preInputs: ISZ[RAST.Param] = ISZ()
    for (input <- fn.sig.fnDecl.inputs) {
      input match {
        case param: RAST.ParamImpl if param.ident.string == "api" =>
          param.kind match {
            case ty: RAST.TyRef =>
              preInputs = preInputs :+ param(kind = ty(mutty = ty.mutty(mutbl = RAST.Mutability.Not)))
            case _ =>
              preInputs = preInputs :+ param
          }
        case _ =>
          preInputs = preInputs :+ input
      }
    }
    val initializeFn = fn(
      sig = fn.sig(
        ident = RAST.IdentString("r2u2_monitor_initialize"),
        generics = None(),
        fnDecl = fn.sig.fnDecl(inputs = ISZ(RAST.ParamFixMe(st"&mut self")))),
      attributes = ISZ(),
      contract = None(),
      body = Some(RAST.MethodBody(ISZ(RAST.BodyItemST(
        st"""let mut r2u2_monitor = R2U2Monitor::new();
            |r2u2_core::update_binary_file(include_bytes!("spec.bin"), &mut r2u2_monitor.monitor);
            |unsafe { R2U2_MONITOR = Some(r2u2_monitor); }""")))))
    val preFn = fn(
      sig = fn.sig(
        ident = RAST.IdentString("r2u2_monitor_pre_timeTriggered"),
        fnDecl = fn.sig.fnDecl(inputs = preInputs)),
      attributes = ISZ(),
      contract = None(),
      body = Some(RAST.MethodBody(preItems)))
    val postFn = fn(
      sig = fn.sig(ident = RAST.IdentString("r2u2_monitor_post_timeTriggered")),
      attributes = ISZ(),
      contract = None(),
      body = Some(RAST.MethodBody(postItems)))

    val monitorMethods: ISZ[RAST.Item] = ISZ(monitorApiItems, initializeFn, preFn, postFn)
      
    var timeTriggered: RAST.FnImpl = fn
    if (inputGets.nonEmpty) {
      fn.body match {
        case Some(RAST.MethodBody(items)) =>
          timeTriggered = fn(body = Some(RAST.MethodBody(inputGets ++ items)))
        case _ =>
      }
    }
    return (monitorMethods, specs, timeTriggered)
  }

  @pure override def finalizeMicrokit(model: Aadl, options: HamrCli.CodegenOption, types: AadlTypes, symbolTable: SymbolTable, store: Store, reporter: Reporter): (Store, ISZ[Resource]) = {
    GumboRustPlugin.getGumboRustContributions(store) match {
      case Some(c) =>
        // write out any gumbo library annex crates

        assert (c.getTheLibraryAnnexes.nonEmpty)
        var localStore = store
        var resources: ISZ[Resource] = ISZ()

        for (e <- c.getTheLibraryAnnexes.entries) {

          val rootDir = s"${options.sel4OutputDir.get}/crates/${e._1}"

          // the developer's functions (plan step 8): `<f>__developer_verus` went to data_inv, and
          // `<f>__developer_gumbox` (added by GUMBOX) gets a preserved file of its own in this crate
          val verusDevs: ISZ[RAST.Item] =
            for (d <- e._2.verusDeveloperItems if GumboRustPlugin.isDeveloperFn(d, GumboRustPlugin.developerVerusSuffix)) yield d
          val gumboxDevs: ISZ[RAST.Item] =
            for (d <- e._2.verusDeveloperItems if GumboRustPlugin.isDeveloperFn(d, GumboRustPlugin.developerGumboxSuffix)) yield d
          val libPath = s"$rootDir/src/lib.rs"
          val dataInvLibDir =
            s"${options.sel4OutputDir.get}/crates/${GumboRustDataInv.crateName}/src/${GumboRustDataInv.librariesModule}/${e._1}"

          { // crates/<aadl-package-name>/src/lib.rs
            var markers: ISZ[Marker] = ISZ()

            val rustMarker = Marker.createSlashMarker(GumboRustUtil.GumboMarkers.gumboLibRust)
            markers = markers :+ rustMarker

            val gumboxIncludes: ISZ[RAST.Item] =
              if (gumboxDevs.isEmpty) ISZ()
              else RAST.ItemST(
                st"""// the developer's executable realizations of the GUMBO spec functions (preserved files)
                    |${(for (d <- gumboxDevs) yield st"""include!("${GumboRustPlugin.developerGumboxFile(GumboRustPlugin.developerMethodName(d, GumboRustPlugin.developerGumboxSuffix))}");""", "\n")}""") +: ISZ[RAST.Item]()

            val rustSection = RAST.MarkerWrap(
              marker = rustMarker,
              items = e._2.rustItems ++ gumboxIncludes,
              sep = "\n\n",
              optLastItemSep = None())

            val verusMarker = Marker.createSlashMarker(GumboRustUtil.GumboMarkers.gumboLibVerus)
            markers = markers :+ verusMarker

            var withExecSpecs: Set[String] = Set.empty
            for (lib <- GumboRustPlugin.getGclLibraryAnnexes(symbolTable) if lib.name(0) == e._1) {
              withExecSpecs = withExecSpecs ++ GumboRustPlugin.libraryFnsWithExecSpecs(lib.annex).elements
            }

            // the specs live in data_inv; a Verus build sees them here too (an ordinary build
            // erases spec items, so the re-export is ghost-gated)
            var specNames: ISZ[String] = ISZ()
            for (i <- e._2.verusItems ++ verusDevs) {
              i match {
                case f: RAST.Fn => specNames = specNames :+ f.ident.string
                case _ =>
              }
            }
            val reexport: ISZ[RAST.Item] =
              if (specNames.isEmpty) ISZ()
              else ISZ(RAST.ItemST(
                st"""// the library's spec functions, which live in ${GumboRustDataInv.libraryModulePath(e._1)}
                    |#[cfg(verus_keep_ghost)]
                    |pub use ${GumboRustDataInv.libraryModulePath(e._1)}::{
                    |  ${(specNames, ",\n")}};"""))

            val verusSection: ISZ[RAST.Item] = ISZ[RAST.Item] (
              RAST.MarkerWrap(
                marker = verusMarker,
                items = reexport ++ GumboRustPlugin.libraryExecSpecs(e._2.rustItems, e._2.verusItems, withExecSpecs),
                sep = "\n\n",
                optLastItemSep = None()))

            val verusMacro = RAST.MacCall(
              macName = "verus",
              items = verusSection)

            val content =
              st"""#![cfg_attr(not(test), no_std)]
                  |
                  |${RustUtil.defaultCrateLevelAttributes}
                  |
                  |${CommentTemplate.safeToEditComment_slash}
                  |
                  |use data::*;
                  |use vstd::prelude::*;
                  |
                  |${GumboRustUtil.RustImplicationMacros}
                  |
                  |${rustSection.prettyST}
                  |
                  |${verusMacro.prettyST}
                  |"""

            resources = resources :+ ResourceUtil.createResourceWithMarkers(
              path = libPath, content = content, markers = markers, invertMarkers = F, overwrite = F)
          }

          // crates/<aadl-package-name>/src/<f>.developer_gumbox.rs: written once, never overwritten
          for (d <- gumboxDevs) {
            val m = GumboRustPlugin.developerMethodName(d, GumboRustPlugin.developerGumboxSuffix)
            resources = resources :+ ResourceUtil.createResourceH(
              path = s"$rootDir/src/${GumboRustPlugin.developerGumboxFile(GumboRustPlugin.developerMethodName(d, GumboRustPlugin.developerGumboxSuffix))}",
              content =
                st"""${CommentTemplate.safeToEditComment_slash}
                    |
                    |// The developer's executable realization of the GUMBO spec function ${e._1}::$m
                    |// (part of this crate's root module, through lib.rs).  Written once, never overwritten.
                    |
                    |verus! {
                    |
                    |  ${d.prettyST}
                    |
                    |}
                    |""",
              overwrite = F, isDatatype = T)
          }

          // A project generated before plan step 8 has the developer functions in lib.rs: the
          // writer moves them to their files first, or, if it can't, writes none of these
          resources = resources :+ RelocateResource(
            srcPath = libPath,
            moves =
              (for (d <- verusDevs) yield RelocateMove(
                fnName = s"${GumboRustPlugin.developerMethodName(d, GumboRustPlugin.developerVerusSuffix)}${GumboRustPlugin.developerVerusSuffix}",
                dstPath = s"$dataInvLibDir/${GumboRustDataInv.developerVerusFile(GumboRustPlugin.developerMethodName(d, GumboRustPlugin.developerVerusSuffix))}",
                header =
                  st"""${CommentTemplate.safeToEditComment_slash}
                      |
                      |// The developer's Verus realization of the GUMBO spec function ${e._1}::${GumboRustPlugin.developerMethodName(d, GumboRustPlugin.developerVerusSuffix)}
                      |// (part of the module ${GumboRustDataInv.libraryModulePath(e._1)}), moved here from
                      |// crates/${e._1}/src/lib.rs by HAMR codegen.  Never overwritten.""".render,
                otherCrate = T)) ++
              (for (d <- gumboxDevs) yield RelocateMove(
                fnName = s"${GumboRustPlugin.developerMethodName(d, GumboRustPlugin.developerGumboxSuffix)}${GumboRustPlugin.developerGumboxSuffix}",
                dstPath = s"$rootDir/src/${GumboRustPlugin.developerGumboxFile(GumboRustPlugin.developerMethodName(d, GumboRustPlugin.developerGumboxSuffix))}",
                header =
                  st"""${CommentTemplate.safeToEditComment_slash}
                      |
                      |// The developer's executable realization of the GUMBO spec function ${e._1}::${GumboRustPlugin.developerMethodName(d, GumboRustPlugin.developerGumboxSuffix)}
                      |// (part of this crate's root module, through lib.rs), moved here from lib.rs by HAMR
                      |// codegen.  Never overwritten.""".render,
                otherCrate = F)),
            libraries = c.getTheLibraryAnnexes.keys,
            // every file whose new content relies on the moves: the library crate's (its manifest
            // would make the old lib.rs depend on an incomplete data_inv), and data_inv's library
            // module and the module declarations above it (they include the developer files)
            alsoBlocked = ISZ(
              s"$dataInvLibDir/${GumboRustDataInv.libraryHelpersFile}",
              s"$rootDir/Cargo.toml",
              s"$rootDir/Makefile",
              s"${options.sel4OutputDir.get}/crates/${GumboRustDataInv.crateName}/src/${GumboRustDataInv.librariesModule}/${e._1}.rs",
              s"${options.sel4OutputDir.get}/crates/${GumboRustDataInv.crateName}/src/${GumboRustDataInv.librariesModule}.rs",
              s"${options.sel4OutputDir.get}/crates/${GumboRustDataInv.crateName}/src/lib.rs"))

          { // crates/<aadl-package-name>/Cargo.toml
            // data, then (in the region, plan step 8) data_inv, which holds the library's specs,
            // and the other library crates this library's functions call
            val depsMarker = Marker.createHashMarker(CRustComponentPlugin.MarkerGumboCargoDeps)
            val regionDeps: ISZ[RAST.Item] =
              RAST.ItemST(st"""${GumboRustDataInv.crateName} = { path = "../${GumboRustDataInv.crateName}" }""") +:
                (for (d <- e._2.crateDeps) yield RAST.ItemST(st"""$d = { path = "../$d" }""").asInstanceOf[RAST.Item])
            val region = RAST.MarkerWrap(
              marker = depsMarker,
              items = regionDeps,
              sep = "\n",
              optLastItemSep = None())
            val content = st"""${CommentTemplate.safeToEditComment_hash}
                              |
                              |[package]
                              |name = "${e._1}"
                              |version = "0.1.0"
                              |edition = "2021"
                              |
                              |[dependencies]
                              |data = { path="../data" }
                              |${region.prettyST}
                              |
                              |${RustUtil.verusCargoDependencies(store)}
                              |
                              |${RustUtil.commonCargoTomlEntries}
                              |"""
            val cargoTomlPath = s"${rootDir}/Cargo.toml"
            resources = resources :+ ResourceUtil.createResourceWithMarkersH(path = cargoTomlPath, content = content,
              markers = ISZ(depsMarker), invertMarkers = F, overwrite = F, isDatatype = T)
          }

          { // crates/<aadl-package-name>/Makefile: the system `verus` target runs its `verus`
            resources = resources :+ ResourceUtil.createResource(s"$rootDir/Makefile",
              GumboRustDataInv.verusCrateMakefile(e._1, s"the Verus items of the GUMBO library ${e._1}"), T)
          }

          { // crates/<aadl-package-name>/rust-toolchain.toml
            val content = RustUtil.defaultRustToolChainToml(store)

            val rusttoolchain = s"${rootDir}/rust-toolchain.toml"
            resources = resources :+ ResourceUtil.createResourceH(path = rusttoolchain, content = content, overwrite = F, isDatatype = T)

          }
        }

        return (localStore + s"FINALIZED_$name" ~> BoolValue(T), resources)

      case _ => halt("Infeasible")
    }
  }
}

@datatype class DefaultGumboRustPlugin extends GumboRustPlugin {
  @strictpure override def name: String = "DefaultGumboRustPlugin"
}
