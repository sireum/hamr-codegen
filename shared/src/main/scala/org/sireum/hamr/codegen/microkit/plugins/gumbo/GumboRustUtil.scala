// #Sireum
package org.sireum.hamr.codegen.microkit.plugins.gumbo

import org.sireum._
import org.sireum.hamr.codegen.common.CommonUtil.{IdPath, Store}
import org.sireum.hamr.codegen.common.{STUtil, StringUtil}
import org.sireum.hamr.codegen.common.util.HamrCli
import org.sireum.hamr.codegen.common.symbols.{AadlComponent, AadlThread, GclAnnexClauseInfo, GclSymbolTable, SymbolTable}
import org.sireum.hamr.codegen.common.types.{AadlType, AadlTypes, SlangType}
import SlangExpUtil.{Context, TargetLanguage}
import org.sireum.hamr.codegen.microkit.plugins.rust.component.CRustComponentPlugin
import org.sireum.hamr.codegen.microkit.plugins.rust.types.{CRustTypeNameProvider, CRustTypeProvider}
import org.sireum.hamr.codegen.microkit.rust.FnVerusHeader
import org.sireum.hamr.codegen.microkit.types.MicrokitTypeUtil
import org.sireum.hamr.codegen.microkit.util.MicrokitUtil.TAB
import org.sireum.hamr.codegen.microkit.{rust => RAST}
import org.sireum.hamr.ir._
import org.sireum.lang.ast.Stmt.Return
import org.sireum.lang.tipe.TypeHierarchy
import org.sireum.lang.{ast => SAST}
import org.sireum.message.Reporter

object GumboRustUtil {

  object GumboMarkers {
    val stateVar: String = "MARKER STATE VARS"
    val stateVarInit: String = "MARKER STATE VAR INIT"

    val initializationEnsures: String = "MARKER INITIALIZATION ENSURES"

    val timeTriggeredRequires: String = "MARKER TIME TRIGGERED REQUIRES"
    val timeTriggeredEnsures: String = "MARKER TIME TRIGGERED ENSURES"

    // notify's state-variable D-Inv contract (plan step 3), only in models with data invariants
    val notifyRequires: String = "MARKER NOTIFY REQUIRES"
    val notifyEnsures: String = "MARKER NOTIFY ENSURES"

    val gumboMethods: String = "MARKER GUMBO METHODS"

    val gumboLibVerus: String = "MARKER GUMBO VERUS MARKER"
    val gumboLibRust: String = "MARKER GUMBO RUST MARKER"
  }

  val RustImplicationMacros: ST = st"""macro_rules! implies {
                                      |  ($$lhs: expr, $$rhs: expr) => {
                                      |    !$$lhs || $$rhs
                                      |  };
                                      |}
                                      |
                                      |macro_rules! impliesL {
                                      |  ($$lhs: expr, $$rhs: expr) => {
                                      |    !$$lhs | $$rhs
                                      |  };
                                      |}"""

  @pure def getGumboSubclauseOpt(threadId: IdPath, symbolTable: SymbolTable): Option[GclAnnexClauseInfo] = {
    symbolTable.annexClauseInfos.get(threadId) match {
      case Some(clauses) =>
        assert (clauses.size < 2, "gcl's symbol resolver should have only allowed one gcl clause per component")
        return Some(clauses(0).asInstanceOf[GclAnnexClauseInfo])
      case _ => return None()
    }
  }

  @pure def getGumboSubclause(threadId: IdPath, symbolTable: SymbolTable): GclAnnexClauseInfo = {
    return getGumboSubclauseOpt(threadId, symbolTable).get
  }

  @pure def getGumboSubclauseOrDummy(threadId: IdPath, symbolTable: SymbolTable): GclAnnexClauseInfo = {
    getGumboSubclauseOpt(threadId, symbolTable) match {
      case Some(c) => return c
      case _ =>
        return GclAnnexClauseInfo(
          annex = GclSubclause(
            state = ISZ(),
            methods = ISZ(),
            invariants = ISZ(),
            initializes = None(),
            integration = None(),
            compute = None(),
            monitor = None(),
            compositions = ISZ(),
            attr = Attr(None())),
          gclSymbolTable = GclSymbolTable(
            slangTypeHierarchy = TypeHierarchy.empty,
            apiReferences = ISZ(),
            integrationMap = Map.empty,
            computeHandlerPortMap = Map.empty))
    }
  }
  def processDescriptor(descriptor: Option[String], pad: String): Option[ST] = {
    def getPipeLoc(cis: ISZ[C]): Z = {
      var firstNonSpace: Z = 0
      while (cis(firstNonSpace) == ' ' || cis(firstNonSpace) == '\t') {
        firstNonSpace = firstNonSpace + 1
      }
      if (firstNonSpace < cis.size - 1 && cis(firstNonSpace) == '|') {
        return firstNonSpace + 1
      } else {
        return 0
      }
    }

    val ret: Option[ST] = descriptor match {
      case Some(s) =>
        val lines = StringUtil.split_PreserveEmptySegments(s, (c: C) => c == '\n')
        var mLines: ISZ[ST] = ISZ(st"${pad}${lines(0)}")
        if (lines.size > 1) {
          for (i <- 1 until lines.size) {
            val lop = conversions.String.toCis(lines(i))
            val pipeLoc = getPipeLoc(lop)
            val x = conversions.String.fromCis(ops.ISZOps(lop).slice(pipeLoc, lop.size))
            mLines = mLines :+ st"${pad}${x}"
          }
        }
        Some(st"${(mLines, "\n")}")
      case _ => None()
    }
    return ret
  }

  // `isAssumeRequires` and `isGuaranteeEnsures` say which half of the enclosing
  // Verus contract the spec lands in; they are mutually exclusive and both F when
  // it is neither (see SlangExpUtil.rewriteExp).
  @pure def processGumboSpec(spec: GclSpec,

                             component: AadlComponent,
                             context: Context.Type,

                             isAssumeRequires: B,
                             isGuaranteeEnsures: B,

                             types: AadlTypes,
                             tp: CRustTypeProvider,
                             gclSymbolTable: GclSymbolTable,
                             store: Store,
                             reporter: Reporter): RAST.Expr = {
    return processGumboSpecH(spec, component, context, isAssumeRequires, isGuaranteeEnsures, Map.empty, types, tp, gclSymbolTable, store, reporter)
  }

  @pure def processGumboSpecH(spec: GclSpec,

                              component: AadlComponent,
                              context: Context.Type,

                              isAssumeRequires: B,
                              isGuaranteeEnsures: B,

                              substitutions: Map[String, String],

                              types: AadlTypes,
                              tp: CRustTypeProvider,
                              gclSymbolTable: GclSymbolTable,
                              store: Store,
                              reporter: Reporter): RAST.Expr = {
    val typ: String =
      spec match {
        case g: GclInvariant => "invariant"
        case g: GclAssume => "assume"
        case g: GclGuarantee => "guarantee"
        case _ => halt(s"Infeasible: $spec")
      }

    val verusExp =
      SlangExpUtil.rewriteExpH(
        rexp = spec.exp,

        owner = component.classifier,
        optComponent = Some(component),
        context = context,

        inRequires = isAssumeRequires,
        inEnsures = isGuaranteeEnsures,
        target = TargetLanguage.verus,
        substitutions = substitutions,
        aadlTypes = types,
        tp = tp,
        store = store,
        reporter = reporter)
    return RAST.ExprST(
      st"""// $typ ${spec.id}
          |${GumboRustUtil.processDescriptor(spec.descriptor, "//   ")}
          |$verusExp""")
  }

  @pure def processGumboSpecR2U2(spec: GclSpec,

                             component: AadlComponent,
                             context: Context.Type,

                             isAssumeRequires: B,

                             types: AadlTypes,
                             tp: CRustTypeProvider,
                             stateVars: ISZ[GclStateVar],
                             store: Store,
                             reporter: Reporter): (RAST.R2U2Formula, GumboC2POUtil.SpecTense.Type, Map[String, GumboR2U2Util.R2U2MonitorInput]) = {
    val (c2poSpec, tense, variablesInSpec) =
      GumboC2POUtil.processGumboSpec(spec, component, context, isAssumeRequires, types, tp, store, reporter)

    var variablesInSpecExpanded: Map[String, GumboR2U2Util.R2U2MonitorInput] = Map.empty
    for (entry <- variablesInSpec.entries) {
      val varName: String = entry._1
      val varExp: SAST.Exp = entry._2
      variablesInSpecExpanded = variablesInSpecExpanded + varName ~> GumboR2U2Util.lowerRustR2U2Input(
        exp = varExp,
        component = component,
        context = context,
        isAssumeRequires = isAssumeRequires,
        stateVars = stateVars,
        types = types,
        tp = tp,
        store = store,
        reporter = reporter)
    }
    return (c2poSpec, tense, variablesInSpecExpanded)
  }

  @pure def processGumboCase(c: GclCaseStatement,
                             component: AadlComponent,

                             aadlTypes: AadlTypes,
                             tp: CRustTypeProvider,
                             gclSymbolTable: GclSymbolTable,
                             store: Store,
                             reporter: Reporter): RAST.Expr = {
    val requires: Option[ST] =
      if (c.assumes.nonEmpty)
        Some(SlangExpUtil.rewriteExpH(
          rexp = c.assumes.get,

          owner = component.classifier,
          optComponent = Some(component),
          context = Context.compute_clause,

          substitutions = Map.empty,
          inRequires = T,
          inEnsures = F,
          target = TargetLanguage.verus,
          aadlTypes = aadlTypes,
          tp = tp,
          store = store,
          reporter = reporter))
      else None()
    val ensures =
      SlangExpUtil.rewriteExpH(
        rexp = c.guarantees,

        owner = component.classifier,
        optComponent = Some(component),
        context = Context.compute_clause,

        substitutions = Map.empty,
        inRequires = F,
        inEnsures = T,
        target = TargetLanguage.verus,
        aadlTypes = aadlTypes,
        tp = tp,
        store = store,
        reporter = reporter)
    val e: ST =
      if (requires.nonEmpty)
        st"""($requires) ==>
            |  ($ensures)"""
      else ensures
    return RAST.ExprST(
      st"""// case ${c.id}
          |${GumboRustUtil.processDescriptor(c.descriptor, "//   ")}
          |$e""")
  }


  @pure def processStateVariable(sv: GclStateVar, types: AadlTypes, tp: CRustTypeProvider): (RAST.StructField, ST) = {
    val aadlType = tp.getRepresentativeType(types.typeMap.get(sv.classifier).get)
    val np = tp.getTypeNameProvider(aadlType)
    return (RAST.StructField(
      visibility = RAST.Visibility.Public,
        isGhost = F,
        ident = RAST.IdentString(sv.name),
      fieldType = RAST.TyPath(
        items = ISZ(np.qualifiedRustNameS),
        aadlType = Some(aadlType.classifier))),
      st"${sv.name}: ${MicrokitTypeUtil.getCRustTypeDefaultValue(aadlType, tp)}"
    )
  }

  def processGumboBodyMethod(m: GclBodyMethod,

                             owner: IdPath,
                             optComponent: Option[AadlComponent],
                             isLibraryMethod: B,

                             target: TargetLanguage.Type,

                             options: HamrCli.CodegenOption,

                             aadlTypes: AadlTypes,
                             tp: CRustTypeProvider,
                             gclSymbolTable: GclSymbolTable,
                             store: Store,
                             reporter: Reporter): RAST.Fn = {

    def r(t: SAST.Type.Named): CRustTypeNameProvider = {
      val retType: ISZ[String] = for(id <- t.name.ids) yield id.value
      val retAadlType = tp.getRepresentativeType(aadlTypes.getTypeByPath(retType))
      return tp.getTypeNameProvider(retAadlType)
    }

    var inputs: ISZ[RAST.Param] = ISZ()
    for(p <- m.sig.params) {
      inputs = inputs :+ RAST.ParamImpl(
        ident = RAST.IdentString(p.id.value),
        kind = RAST.TyPath(ISZ(r(p.tipe.asInstanceOf[SAST.Type.Named]).qualifiedRustNameS), None()))
    }

    val contractOpt: Option[RAST.FnContract] =
      if (m.method.mcontract.isEmpty) {
        None()
      } else {
        halt("TODO: need to handle method contracts for RUST/Verus")
      }

    val bodyOpt: Option[RAST.MethodBody] = m.method.bodyOpt match {
      case Some(body) =>
        assert(body.stmts.size == 1, s"Currently expecting GUMBO methods to have a single statement")
        val exp: ST = body.stmts(0) match {
          case r: Return =>
            assert(r.expOpt.nonEmpty, "Currently expecting GUMBO methods to return values")

            assert(r.expOpt.get.typedOpt.nonEmpty)

            // For the GUMBO method
            //  def add(a: Base_Types::Integer_32, b: Base_Types::Integer_32): Base_Types::Integer_32 := a + b;
            // verus evaluates a + b in mathematical integers (int), not in the machine type i32, so the
            // return value must be cast back to the declared return type. rewriteExpCoerce handles this the
            // same way call arguments are (castExpToType), including pushing the cast into if/else branches
            // (which a single outer `as` cannot do -- Verus rejects branches that disagree between int and i32).
            SlangExpUtil.rewriteExpCoerce(
              rexp = r.expOpt.get,
              coerceToType = m.sig.returnType.typedOpt.get,

              owner = owner,
              optComponent = optComponent,
              context = if (isLibraryMethod) Context.library_function else Context.subclause_function,

              inRequires = F,
              inEnsures = F,
              target = target,
              tp = tp,
              aadlTypes = aadlTypes,
              store = store,
              reporter = reporter)

          case x =>
            halt(s"Currently expecting GUMBO methods to only have return statements: ${x.prettyST.render}")
        }
        Some(RAST.MethodBody(ISZ(RAST.BodyItemST(exp))))

      case _ => None()
    }

    val id: String = s"${m.sig.id.value}${if (isLibraryMethod && target == TargetLanguage.verus) "_spec" else ""}"

    val fn =
      RAST.FnImpl(
      comments = ISZ(),
      attributes = ISZ(),
      visibility = RAST.Visibility.Public,
      sig = RAST.FnSig(
        ident = RAST.IdentString(id),
        fnDecl = RAST.FnDecl(
          inputs = inputs,
          outputs = RAST.FnRetTyImpl(RAST.TyPath(ISZ(r(m.sig.returnType.asInstanceOf[SAST.Type.Named]).qualifiedRustNameS), None()))
        ),
        verusHeader =
          if (target == TargetLanguage.verus) Some(FnVerusHeader(isOpen = T, kind = RAST.VerusFnKind.spec))
          else None(),
        fnHeader = RAST.FnHeader(F), generics = None()),
      verusAttributeSyntax = options.verusAttributeSyntax,
      contract = contractOpt,
      body = bodyOpt,
      meta = ISZ())

    return fn
  }

  def processGumboSpecMethod(m: GclSpecMethod,
                             owner: ISZ[String],
                             optComponent: Option[AadlThread],
                             isLibraryMethod: B,
                             target: TargetLanguage.Type,
                             options: HamrCli.CodegenOption,
                             aadlTypes: AadlTypes,
                             tp: CRustTypeProvider,
                             gclSymbolTable: GclSymbolTable,
                             store: Store, reporter: Reporter): (RAST.Fn, RAST.Fn) = {
    def r(t: SAST.Type.Named): CRustTypeNameProvider = {
      val retType: ISZ[String] = for(id <- t.name.ids) yield id.value
      val retAadlType = tp.getRepresentativeType(aadlTypes.getTypeByPath(retType))
      return tp.getTypeNameProvider(retAadlType)
    }

    var inputs: ISZ[RAST.Param] = ISZ()
    for(p <- m.sig.params) {
      inputs = inputs :+ RAST.ParamImpl(
        ident = RAST.IdentString(p.id.value),
        kind = RAST.TyPath(ISZ(r(p.tipe.asInstanceOf[SAST.Type.Named]).qualifiedRustNameS), None()))
    }

    val context: String = if (target == TargetLanguage.verus) "Verus" else "GUMBOX"
    val context_lc: String = if (target == TargetLanguage.verus) "verus" else "gumbox"

    val verusFunctionName = s"${m.sig.id.value}__developer_verus"

    val developerFunctionName = s"${m.sig.id.value}__developer_$context_lc"

    val fqDeveloperFunctionName: String = {
      if (target == TargetLanguage.verus) {
        developerFunctionName
      } else if (isLibraryMethod) {
        developerFunctionName
      } else {
        val appModuleName = CRustComponentPlugin.appModuleName(optComponent.get)
        s"crate::component::$appModuleName::$developerFunctionName"
      }
    }

    val developerArgs: ISZ[ST] = for(i <- inputs) yield i.ident.prettyST

    val bodyOpt: Option[RAST.MethodBody] = Some(
      RAST.MethodBody(items = ISZ(RAST.BodyItemST(st"$fqDeveloperFunctionName(${(developerArgs, ", ")})"))))

    val verusId: String = s"${m.sig.id.value}${if (isLibraryMethod && target == TargetLanguage.verus) "_spec" else ""}"

    val retType = RAST.TyPath(ISZ(r(m.sig.returnType.asInstanceOf[SAST.Type.Named]).qualifiedRustNameS), None())

    val verusSig = RAST.FnSig(
      ident = RAST.IdentString(verusId),
      fnDecl = RAST.FnDecl(
        inputs = inputs,
        outputs = RAST.FnRetTyImpl(retType)
      ),
      verusHeader =
        if (target == TargetLanguage.verus) Some(FnVerusHeader(isOpen = T, kind = RAST.VerusFnKind.spec))
        else None(),
      fnHeader = RAST.FnHeader(F), generics = None())


    val developerVerusHeader: RAST.FnVerusHeader =
      if (target == TargetLanguage.verus) RAST.FnVerusHeader(isOpen = T, kind = RAST.VerusFnKind.spec)
      else RAST.FnVerusHeader(isOpen = F, kind = RAST.VerusFnKind.exec)

    val developerFnDecl = verusSig.fnDecl(outputs = RAST.FnNamedRetTyImpl(id = "res", ty = retType))
    val developerSig =
      verusSig(
        ident = RAST.IdentString(developerFunctionName),
        fnDecl = developerFnDecl,
        verusHeader = Some(developerVerusHeader))

    val comments: ISZ[RAST.Comment] = ISZ(RAST.CommentRustDoc(STUtil.splitST(
      st"""$context wrapper for the GUMBO spec function `test` that delegates to the developer-supplied $context
          |specification function that must have the following signature:
          |
          |  pub ${developerSig.prettyST} { ... }
          |
          |The semantics of the GUMBO spec function are entirely defined by the developer-supplied implementation.""")))

    // A library's developer realization may assume the D-Inv of its parameters and must
    // establish that of its result, which the library function it backs requires and ensures
    // (plan step 8b, §5 R9)
    @pure def aadlTypeOf(t: SAST.Type): AadlType = {
      val ids: ISZ[String] = for (id <- t.asInstanceOf[SAST.Type.Named].name.ids) yield id.value
      return tp.getRepresentativeType(aadlTypes.getTypeByPath(ids))
    }
    var developerRequires: ISZ[RAST.Expr] = ISZ()
    var developerEnsures: ISZ[RAST.Expr] = ISZ(RAST.ExprST(st"res == ${verusFunctionName}(${(developerArgs, ", ")})"))
    if (isLibraryMethod) {
      for (p <- m.sig.params) {
        GumboRustDInvContracts.dInvOf(aadlTypeOf(p.tipe), tp, store) match {
          case Some(info) => developerRequires = developerRequires :+ GumboRustDInvContracts.combined(info, p.id.value, s"parameter ${p.id.value}")
          case _ =>
        }
      }
      GumboRustDInvContracts.dInvOf(aadlTypeOf(m.sig.returnType), tp, store) match {
        case Some(info) => developerEnsures = developerEnsures ++ GumboRustDInvContracts.split(info, "res", "result", T, store)
        case _ =>
      }
    }
    val developerContract: Option[RAST.FnContract] = {
      if (target == TargetLanguage.rust)
        Some(RAST.FnContract(
          optRequiresMarker = None(),
          requires = developerRequires,
          optEnsuresMarker = None(),
          ensures = developerEnsures))
      else None()
    }

    val verusFn =
      RAST.FnImpl(
        comments = comments,
        attributes = ISZ(),
        visibility = RAST.Visibility.Public,
        sig = verusSig,
        verusAttributeSyntax = options.verusAttributeSyntax,
        contract = None(),
        body = bodyOpt,
        meta = ISZ())

    val developerComments: ISZ[RAST.Comment] = ISZ(RAST.CommentRustDoc(STUtil.splitST(
      st"""Developer-supplied $context realization of the GUMBO spec function `test`.
          |
          |This function may be freely refined${if (target == TargetLanguage.verus) " as long as it remains a pure Verus `spec fn`" else ""}.""")))

    val bodyComment = RAST.CommentNonDoc(STUtil.splitST(st"""This default implementation returns `true`, which is safe but weak:
                          |* In `assume` contexts, returning `false` may allow $context to prove `false`.
                          |* To obtain meaningful guarantees, developers should strengthen this
                          |  specification to reflect the intended semantics of the GUMBO spec function."""))

    val developerBody = Some(RAST.MethodBody(items = ISZ(RAST.BodyItemST(
      st"""${bodyComment.prettyST}
          |true"""))))

    val developerFn =
      RAST.FnImpl(
        comments = developerComments,
        attributes = ISZ(),
        visibility = RAST.Visibility.Public,
        sig = developerSig,
        verusAttributeSyntax = F, // will have the keyword 'exec' so needs to be in verus wrapper
        contract = developerContract,
        body = developerBody,
        meta = ISZ())

    return (verusFn, developerFn)
  }
}
