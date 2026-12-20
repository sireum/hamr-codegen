// #Sireum
package org.sireum.hamr.codegen.microkit.plugins.rust.testing

import org.sireum._
import org.sireum.hamr.codegen.common.CommonUtil.{BoolValue, IdPath, Store, StoreValue}
import org.sireum.hamr.codegen.common.containers.Resource
import org.sireum.hamr.codegen.common.symbols._
import org.sireum.hamr.codegen.common.templates.CommentTemplate
import org.sireum.hamr.codegen.common.types._
import org.sireum.hamr.codegen.common.util.{HamrCli, ResourceUtil}
import org.sireum.hamr.codegen.microkit.plugins.gumbo.{GumboRustDInvContracts, GumboRustDataInvExec, GumboRustWitness}
import org.sireum.hamr.codegen.microkit.plugins.linters.{MicrokitLinterPlugin, TouchedTypes}
import org.sireum.hamr.codegen.microkit.plugins.rust.component.CRustComponentPlugin
import org.sireum.hamr.codegen.microkit.plugins.rust.types.{CRustTypePlugin, CRustTypeProvider}
import org.sireum.hamr.codegen.microkit.plugins.{MicrokitFinalizePlugin, MicrokitPlugin, StoreUtil}
import org.sireum.hamr.codegen.microkit.types.{MicrokitLayout, MicrokitTypeUtil}
import org.sireum.hamr.codegen.microkit.util.MicrokitUtil
import org.sireum.hamr.codegen.microkit.{MicrokitCodegen, rust => RAST}
import org.sireum.hamr.ir.{Aadl, Direction}
import org.sireum.message.Reporter

object CRustTestingPlugin {
  val KEY_CrustTestingPlugin: String = "KEY_CeustTestingPlugin"

  @strictpure def getCRustTestingContributions(store: Store): Option[CRustTestingContributions] = store.get(KEY_CrustTestingPlugin).asInstanceOf[Option[CRustTestingContributions]]

  @strictpure def putCRustTestingContributions(contributions: CRustTestingContributions, store: Store): Store = store + KEY_CrustTestingPlugin ~> contributions


  @datatype class CRustTestingContributions(val testingContributions: Map[IdPath, CRustTestingContribution]) extends StoreValue

  @datatype class CRustTestingContribution(// items for src/test/mod.rs
                                           val modEntries: ISZ[RAST.Item],

                                           // items for src/test/util/mod.rs
                                           val utilModEntries: ISZ[RAST.Item],

                                           // items for src/test/tests.rs
                                           val testsEntries: ISZ[RAST.Item],

                                           // items for src/test/util/proptest_generators.rs
                                           val proptestEntries: ISZ[RAST.Item],

                                           // items for src/test/util/test_apis.rs
                                           val testApiEntries: ISZ[RAST.Item])
}

@sig trait CRustTestingPlugin extends MicrokitPlugin with MicrokitFinalizePlugin {

  @strictpure def haveHandled(store: Store): B = CRustTestingPlugin.getCRustTestingContributions(store).nonEmpty

  @strictpure def haveFinalized(store: Store): B = store.contains(s"FINALIZED_$name")

  @strictpure override def canHandle(model: Aadl, options: HamrCli.CodegenOption, types: AadlTypes, symbolTable: SymbolTable, store: Store, reporter: Reporter): B =
    options.platform == HamrCli.CodegenHamrPlatform.Microkit &&
      !isDisabled(store) &&
      CRustTypePlugin.hasCRustTypeProvider(store) &&
      !haveHandled(store)

  @pure override def canFinalizeMicrokit(model: Aadl, options: HamrCli.CodegenOption, types: AadlTypes, symbolTable: SymbolTable, store: Store, reporter: Reporter): B = {
    return (
      !reporter.hasError &&
        !isDisabled(store) &&
        haveHandled(store) &&
        !haveFinalized(store))
  }

  @pure override def handle(model: Aadl, options: HamrCli.CodegenOption, types: AadlTypes, symbolTable: SymbolTable, store: Store, reporter: Reporter): (Store, ISZ[Resource]) = {
    var localStore = store
    var resources: ISZ[Resource] = ISZ()

    var ret: Map[IdPath, CRustTestingPlugin.CRustTestingContribution] = Map.empty

    for (thread <- symbolTable.getThreads()
         if MicrokitUtil.isRusty(thread) && StoreUtil.getComponentGenProfile(thread.path, localStore).emitTestHarness) {
      val threadId = MicrokitUtil.getComponentIdPath(thread)

      val crustTypeProvider = CRustTypePlugin.getCRustTypeProvider(localStore).get

      val testEntries = genTestEntries(thread, crustTypeProvider, reporter)

      val testApiEntries =
        genTestApiConcreteInputsEntries(thread, options, crustTypeProvider) ++
          genTestApiGetterSettersEntries(thread, options, crustTypeProvider, localStore) :+
          genTestApiDispatchBoundary(thread, options, localStore)

      val touchedTypes = MicrokitLinterPlugin.getTouchedTypes(localStore)
      val proptestGenerators = genProptestGenerators(touchedTypes, thread, crustTypeProvider, model, options, types, symbolTable, store, reporter)

      ret = ret + thread.path ~> CRustTestingPlugin.CRustTestingContribution(
        modEntries = ISZ(
          RAST.Mod(RAST.Visibility.Public, RAST.IdentString("util")),
          RAST.Mod(RAST.Visibility.Public, RAST.IdentString("tests"))
        ),
        utilModEntries = ISZ(
          RAST.Mod(RAST.Visibility.Public, RAST.IdentString("test_apis")),
        ),
        testsEntries = testEntries,
        proptestEntries = proptestGenerators,
        testApiEntries = testApiEntries)
    }

    return (CRustTestingPlugin.putCRustTestingContributions(CRustTestingPlugin.CRustTestingContributions(ret), localStore), resources)
  }

  @pure def genTestApiGetterSettersEntries(thread: AadlThread, options: HamrCli.CodegenOption, crustTypeProvider: CRustTypeProvider, store: Store): ISZ[RAST.Item] = {
    var ret: ISZ[RAST.Item] = ISZ()
    // synthetic ports (e.g. the sv_ state-variable mirrors a monitor reads) are not
    // part of the component's model interface, so they get no test accessors
    for (p <- thread.getPorts() if !StoreUtil.isSynthetic(p.path, store)) {
      val portType: AadlType = crustTypeProvider.getRepresentativeType(MicrokitTypeUtil.getPortType(p))
      val portTypeNameProvider = crustTypeProvider.getTypeNameProvider(portType)

      val paramKind: String =
        p match {
          case a:AadlDataPort => "DataPort"
          case a:AadlEventDataPort => "EventDataPort"
          case a:AadlEventPort => "EventPort"
        }

      if (p.direction == Direction.In) {
        val varName = s"IN_${p.identifier}"

        val paramType: ISZ[ISZ[String]] = if(p.isEvent) {
          ISZ(ISZ("Option"), portTypeNameProvider.qualifiedRustNameS)
        } else {
          ISZ(portTypeNameProvider.qualifiedRustNameS)
        }

        val testApiBody: ST =
          if (p.isEvent) {
            st"*extern_api::$varName.lock().unwrap_or_else(|e| e.into_inner()) = value"
          } else {
            st"*extern_api::$varName.lock().unwrap_or_else(|e| e.into_inner()) = Some(value)"
          }

        ret = ret :+ RAST.FnImpl(
          attributes = ISZ(),
          visibility = RAST.Visibility.Public,
          sig = RAST.FnSig(
            ident = RAST.IdentString(s"put_${p.identifier}"),
            fnDecl = RAST.FnDecl(
              inputs = ISZ(RAST.ParamImpl(
                ident = RAST.IdentString("value"),
                kind = RAST.TyPath(items = paramType, aadlType = Some(portType.classifier)))),
              outputs = RAST.FnRetTyDefault()),
            verusHeader = None(), fnHeader = RAST.FnHeader(F), generics = None()),
          comments = ISZ(RAST.CommentRustDoc(ISZ(st"setter for IN $paramKind"))),
          verusAttributeSyntax = options.verusAttributeSyntax, contract = None(), meta = ISZ(),
          body = Some(RAST.MethodBody(ISZ(RAST.BodyItemST(testApiBody)))))
      }
      else {
        val varName = s"OUT_${p.identifier}"

        val (testApiBody, retType): (ST, RAST.Ty) = {
          if (p.isEvent) {
            (st"return extern_api::$varName.lock().unwrap_or_else(|e| e.into_inner()).clone()", RAST.TyPath(items = ISZ(ISZ("Option"), portTypeNameProvider.qualifiedRustNameS), aadlType = Some(portType.classifier)))
          } else {
            (st"""return extern_api::$varName.lock().unwrap_or_else(|e| e.into_inner()).expect("outgoing data port '${p.identifier}' has no value: the component did not put one")""", RAST.TyPath(items = ISZ(portTypeNameProvider.qualifiedRustNameS), aadlType = Some(portType.classifier)))
          }
        }

        ret = ret :+ RAST.FnImpl(
          attributes = ISZ(),
          visibility = RAST.Visibility.Public,
          sig = RAST.FnSig(
            ident = RAST.IdentString(s"get_${p.identifier}"),
            fnDecl = RAST.FnDecl(
              inputs = ISZ(),
              outputs = RAST.FnRetTyImpl(retType)),
            verusHeader = None(), fnHeader = RAST.FnHeader(F), generics = None()),
          comments = ISZ(RAST.CommentRustDoc(ISZ(st"getter for OUT $paramKind"))),
          verusAttributeSyntax = options.verusAttributeSyntax, contract = None(), meta = ISZ(),
          body = Some(RAST.MethodBody(ISZ(RAST.BodyItemST(testApiBody)))))
      }
    }

    return ret
  }

  /** The host-test `dispatch_boundary()` helper: what a test calls between two direct calls
    * of the component's entry points, so the second call starts at a dispatch boundary as
    * it would on the target. On the target an event or event-data output is sent when it is
    * put, so every dispatch starts with none pending; the host-test mocks instead keep the
    * last value put until `initialize`. The helper clears the outgoing event and event-data
    * mocks of the model's (not synthetic) ports, and nothing else: component state, data
    * ports and incoming ports are kept. It is generated for every thread, as a no-op when
    * the thread has no such port, so test code can call it uniformly
    * (MicrokitPortSemantics-design.md D2/D5). */
  @pure def genTestApiDispatchBoundary(thread: AadlThread, options: HamrCli.CodegenOption, store: Store): RAST.Item = {
    val clears: ISZ[ST] =
      for (p <- thread.getPorts() if p.direction == Direction.Out && p.isEvent && !StoreUtil.isSynthetic(p.path, store)) yield
        st"*extern_api::OUT_${p.identifier}.lock().unwrap_or_else(|e| e.into_inner()) = None;"
    val body: ST =
      if (clears.isEmpty) st"// no outgoing event or event-data ports, so nothing is pending between dispatches"
      else st"${(clears, "\n")}"
    return RAST.FnImpl(
      attributes = ISZ(),
      visibility = RAST.Visibility.Public,
      sig = RAST.FnSig(
        ident = RAST.IdentString("dispatch_boundary"),
        fnDecl = RAST.FnDecl(inputs = ISZ(), outputs = RAST.FnRetTyDefault()),
        verusHeader = None(), fnHeader = RAST.FnHeader(F), generics = None()),
      comments = ISZ(RAST.CommentRustDoc(ISZ(
        st"Call between two direct entry-point calls in one test, so the next call starts at a",
        st"dispatch boundary as on the target: clears the outgoing event and event-data ports, so",
        st"a dispatch that puts nothing on one leaves its getter returning None rather than the",
        st"previous dispatch's value. Component state, data ports and incoming ports are kept;",
        st"put each incoming event port for the next dispatch (None for no event)."))),
      verusAttributeSyntax = options.verusAttributeSyntax, contract = None(), meta = ISZ(),
      body = Some(RAST.MethodBody(ISZ(RAST.BodyItemST(body)))))
  }

  @pure def genTestApiConcreteInputsEntries(thread: AadlThread, options: HamrCli.CodegenOption, crustTypeProvider: CRustTypeProvider): ISZ[RAST.Item] = {
    var params: ISZ[RAST.Param] = ISZ()
    var structItems: ISZ[RAST.Item] = ISZ()
    var bodyItems: ISZ[ST] = ISZ()
    var containerBodyItems: ISZ[ST] = ISZ()
    for (inPort <- thread.getPorts().filter(p => p.direction == Direction.In)) {
      val portType: AadlType = crustTypeProvider.getRepresentativeType(MicrokitTypeUtil.getPortType(inPort))
      val portTypeNameProvider = crustTypeProvider.getTypeNameProvider(portType)

      val paramType: ISZ[ISZ[String]] = if(inPort.isEvent) {
        ISZ(ISZ("Option"), portTypeNameProvider.qualifiedRustNameS)
      } else {
        ISZ(portTypeNameProvider.qualifiedRustNameS)
      }

      params = params :+ RAST.ParamImpl(
        ident = RAST.IdentString(inPort.identifier),
        kind = RAST.TyPath(items = paramType, aadlType = None()))

      bodyItems = bodyItems :+ st"put_${inPort.identifier}(${inPort.identifier});"
      containerBodyItems = containerBodyItems :+ st"put_${inPort.identifier}(container.api_${inPort.identifier});"

      structItems = structItems :+ RAST.StructField(
        visibility = RAST.Visibility.Public,
        isGhost = F,
        ident = RAST.IdentString(s"api_${inPort.identifier}"),
        fieldType = RAST.TyPath(items = paramType, aadlType = None()))
    }

    val struct = RAST.StructDef(
      comments = ISZ(RAST.CommentRustDoc(ISZ(st"container for component's incoming port values"))),
      attributes = ISZ(),
      visibility = RAST.Visibility.Public,
      ident = RAST.IdentString("PreStateContainer"),
      items = structItems)

    val containerPutter =  RAST.FnImpl(
      comments = ISZ(RAST.CommentRustDoc(ISZ(st"setter for component's incoming port values"))),
      visibility = RAST.Visibility.Public,
      sig = RAST.FnSig(
        ident = RAST.IdentString("put_concrete_inputs_container"),
        fnDecl = RAST.FnDecl(
          inputs = ISZ(RAST.ParamImpl(
            ident = RAST.IdentString("container"),
            kind = RAST.TyPath(items = ISZ(ISZ("PreStateContainer")), aadlType = None()))),
          outputs = RAST.FnRetTyDefault()),
        fnHeader = RAST.FnHeader(F), verusHeader = None(), generics = None()),
      body = Some(RAST.MethodBody(ISZ(RAST.BodyItemST(st"${(containerBodyItems, "\n")}")))),
      meta = ISZ(), attributes = ISZ(),
      verusAttributeSyntax = options.verusAttributeSyntax, contract = None())

    val putter =  RAST.FnImpl(
      comments = ISZ(RAST.CommentRustDoc(ISZ(st"setter for component's incoming port values"))),
      visibility = RAST.Visibility.Public,
      sig = RAST.FnSig(
        ident = RAST.IdentString("put_concrete_inputs"),
        fnDecl = RAST.FnDecl(
          inputs = params,
          outputs = RAST.FnRetTyDefault()),
        fnHeader = RAST.FnHeader(F), verusHeader = None(), generics = None()),
      body = Some(RAST.MethodBody(ISZ(RAST.BodyItemST(st"${(bodyItems, "\n")}")))),
      meta = ISZ(), attributes = ISZ(),
      verusAttributeSyntax = options.verusAttributeSyntax, contract = None())

    return ISZ(struct, containerPutter, putter)
  }

  @pure def propTestOptionMethod(options: HamrCli.CodegenOption): ISZ[RAST.Item] = {
    var generics: ISZ[RAST.GenericParam] = ISZ()
    generics = generics :+ RAST.GenericParam(
      ident = RAST.IdentString("T"),
      attributes = ISZ(),
      bounds = RAST.GenericBoundFixMe(st"Clone + std::fmt::Debug"))
    generics = generics :+ RAST.GenericParam(
      ident = RAST.IdentString("S"),
      attributes = ISZ(),
      bounds = RAST.GenericBoundFixMe(st" Strategy<Value = T>"))

    val defaultStrategy = RAST.FnImpl(
      visibility = RAST.Visibility.Public,
      sig = RAST.FnSig(
        ident = RAST.IdentString("option_strategy_default"),
        fnDecl = RAST.FnDecl(
          inputs = ISZ(
            RAST.ParamImpl(
              ident = RAST.IdentString("base"),
              kind = RAST.TyPath(ISZ(ISZ("S")), None()))),
          outputs = RAST.FnRetTyImpl(
            RAST.TyFixMe(st"impl Strategy<Value = Option<T>>"))),
        generics = Some(RAST.Generics(generics)),
        fnHeader = RAST.FnHeader(F), verusHeader = None()),
      body = Some(RAST.MethodBody(ISZ(RAST.BodyItemST(
        st"""option_strategy_bias(1, base)""")))),
      meta = ISZ(), comments = ISZ(), attributes = ISZ(),
      verusAttributeSyntax = options.verusAttributeSyntax, contract = None())

    val custStrategy = RAST.FnImpl(
      visibility = RAST.Visibility.Public,
      sig = RAST.FnSig(
        ident = RAST.IdentString("option_strategy_bias"),
        fnDecl = RAST.FnDecl(
          inputs = ISZ(
            RAST.ParamImpl(
              ident = RAST.IdentString("bias"),
              kind = RAST.TyPath(ISZ(ISZ("u32")), None())),
            RAST.ParamImpl(
              ident = RAST.IdentString("base"),
              kind = RAST.TyPath(ISZ(ISZ("S")), None()))),
          outputs = RAST.FnRetTyImpl(
            RAST.TyFixMe(st"impl Strategy<Value = Option<T>>"))),
        generics = Some(RAST.Generics(generics)),
        fnHeader = RAST.FnHeader(F), verusHeader = None()),
      body = Some(RAST.MethodBody(ISZ(RAST.BodyItemST(
        st"""prop_oneof![
            |  bias => base.prop_map(Some),
            |  1 => Just(None),
            |]""")))),
      meta = ISZ(), comments = ISZ(), attributes = ISZ(),
      verusAttributeSyntax = options.verusAttributeSyntax,
      contract = None())

    return ISZ(defaultStrategy, custStrategy)
  }

  /** The names of the types `thread`'s test strategies need: the types of its data ports
    * and GUMBO state variables, closed over record fields and array elements (a strategy
    * for a struct or array calls those of its parts). */
  @pure def threadTypeNames(thread: AadlThread, types: AadlTypes, symbolTable: SymbolTable): Set[String] = {
    var names: Set[String] = Set.empty
    var pending: ISZ[AadlType] = ISZ()
    for (p <- thread.getPorts()) {
      p match {
        case d: AadlFeatureData => pending = pending :+ d.aadlType
        case _ =>
      }
    }
    symbolTable.annexClauseInfos.get(thread.path) match {
      case Some(clauses) =>
        for (c <- clauses) {
          c match {
            case g: GclAnnexClauseInfo =>
              for (s <- g.annex.state) {
                types.typeMap.get(s.classifier) match {
                  case Some(t) => pending = pending :+ t
                  case _ =>
                }
              }
            case _ =>
          }
        }
      case _ =>
    }
    while (pending.nonEmpty) {
      val t = pending(pending.size - 1)
      pending = ops.ISZOps(pending).dropRight(1)
      if (!names.contains(t.name)) {
        names = names + t.name
        t match {
          case a: ArrayType => pending = pending :+ a.baseType
          case r: RecordType =>
            for (f <- r.fields.values) {
              pending = pending :+ f
            }
          case _ =>
        }
      }
    }
    return names
  }

  @pure def genProptestGenerators(touchedTypes: TouchedTypes,
                                  thread: AadlThread, cRustTypeProvider: CRustTypeProvider,
                                  model: Aadl, options: HamrCli.CodegenOption,
                                  types: AadlTypes, symbolTable: SymbolTable, store: Store, reporter: Reporter): ISZ[RAST.Item] = {
    var ret: ISZ[RAST.Item] = propTestOptionMethod(options)
    // multiple AADL base types can map to the same Rust primitive (e.g. Character and
    // Unsigned_8 both map to u8), so track which primitives have been emitted
    var emittedPrimitives: Set[String] = Set.empty
    // An event port without data has no AADL type, so it is not among the touched types,
    // but the test harness gives it a value of MicrokitTypeUtil.eventPortType (u8) and
    // calls that type's default strategy -- emit it whenever the thread has such an
    // incoming port that the harness takes (not a synthetic one, as for the harness's
    // own parameters); emittedPrimitives keeps a u8 a data port already uses from being
    // emitted twice.
    val hasPureEventPort: B = ops.ISZOps(thread.getPorts()).exists(p =>
      p.direction == Direction.In && !StoreUtil.isSynthetic(p.path, store) && p.isInstanceOf[AadlEventPort])
    // Only this thread's types, in the system-wide dependency order (so a struct's or array's
    // strategy follows those of its fields and elements): a crate's generators.rs then
    // changes only when its own interface does, not whenever a type is added anywhere.
    val threadTypes: Set[String] = threadTypeNames(thread, types, symbolTable)
    val genTypes: ISZ[AadlType] =
      (for (t <- touchedTypes.orderedDependencies if threadTypes.contains(t)) yield types.typeMap.get(t).get) ++
        (if (hasPureEventPort) ISZ[AadlType](MicrokitTypeUtil.eventPortType) else ISZ[AadlType]())
    // Plan step 5: the default strategy of a record type with a D-Inv generates values that
    // satisfy it, since the GUMBOX harness rejects the others and tests.rs (written once) calls
    // the defaults.  From GumboRustWitness's plans: per alternative, the integer fields (nested
    // ones too) get the bounds of their recognized clauses, tightened through the recognized
    // relations, and enum / bool fields their fixed value; alternatives are chosen with
    // prop_oneof!; each alternative's value is repaired through its recognized relations, and
    // what still fails D-Inv is replaced with the type's witness, so the run can't exhaust
    // proptest's reject budgets (no filter: implementation review).
    val witnesses: HashSMap[String, GumboRustWitness.Witness] = GumboRustWitness.getWitnesses(store) match {
      case Some(ws) => ws.witnesses
      case _ => HashSMap.empty
    }

    @pure def defaultGen(t: AadlType): ST = {
      cRustTypeProvider.getRepresentativeType(t) match {
        case _: BaseType => return st"any::<${MicrokitTypeUtil.translateBaseTypeToRust(t.name)}>()"
        case _ =>
          val npx = cRustTypeProvider.getTypeNameProvider(cRustTypeProvider.getRepresentativeType(t))
          return st"${(npx.qualifiedRustNameS, "_")}_strategy_default()"
      }
    }

    @pure def planStrategy(t: AadlType, path: ISZ[String], plan: HashSMap[String, GumboRustWitness.Leaf]): ST = {
      val rt = cRustTypeProvider.getRepresentativeType(t)
      val key = GumboRustWitness.pathKey(path)
      rt match {
        case bt: BaseType =>
          val rust = MicrokitTypeUtil.translateBaseTypeToRust(bt.name)
          plan.get(key) match {
            case Some(leaf) =>
              if (leaf.b.nonEmpty) {
                return st"Just(${if (leaf.b.get) "true" else "false"})"
              }
              (leaf.lo, leaf.hi, GumboRustWitness.intRange(bt.name)) match {
                case (Some(lo), Some(hi), Some((tlo, thi))) if lo != tlo || hi != thi =>
                  return st"(${lo}$rust..=${hi}$rust)"
                case _ => return defaultGen(t)
              }
            case _ => return defaultGen(t)
          }
        case et: EnumType =>
          plan.get(key) match {
            case Some(leaf) if leaf.lit.nonEmpty =>
              return st"Just(${cRustTypeProvider.getTypeNameProvider(et).qualifiedRustName}::${leaf.lit.get})"
            case _ => return defaultGen(t)
          }
        case rec: RecordType =>
          val prefix = s"$key."
          var constrained: B = path.isEmpty
          for (k <- plan.keys) {
            constrained = constrained || ops.StringOps(k).startsWith(prefix)
          }
          if (!constrained) {
            return defaultGen(t)
          }
          val npr = cRustTypeProvider.getTypeNameProvider(rt)
          val fields: ISZ[ST] = for (f <- rec.fields.entries) yield planStrategy(f._2, path :+ f._1, plan)
          return (
            st"""${(npr.qualifiedRustNameS, "_")}_strategy_cust(
                |  ${(fields, ",\n")}
                |)""")
        case _ => return defaultGen(t)
      }
    }

    // the Rust type of an integer field path of rt
    @pure def leafRustType(rt: AadlType, path: ISZ[String]): String = {
      var cur = cRustTypeProvider.getRepresentativeType(rt)
      for (seg <- path) {
        cur match {
          case r: RecordType => cur = cRustTypeProvider.getRepresentativeType(r.fields.get(seg).get)
          case _ =>
        }
      }
      return MicrokitTypeUtil.translateBaseTypeToRust(cur.name)
    }

    // A value of a plan repaired through the plan's relations, a few rounds so a chain settles:
    // an equality copies the left side to the right, a violated ordering swaps the two (after the
    // plan's tightening both values lie in both ranges, so a swap keeps them in range)
    @pure def relationRepairs(rt: AadlType, rels: ISZ[GumboRustWitness.RelAtom]): Option[ST] = {
      if (rels.isEmpty) {
        return None()
      }
      var stmts: ISZ[ST] = ISZ()
      for (ra <- rels) {
        val l = GumboRustWitness.pathKey(ra.path)
        val r = GumboRustWitness.pathKey(ra.right)
        val lt = leafRustType(rt, ra.path)
        val rtn = leafRustType(rt, ra.right)
        val violated: String =
          if (ra.op == "<=") ">" else if (ra.op == "<") ">=" else if (ra.op == ">=") "<" else if (ra.op == ">") "<=" else ""
        if (ra.op == "==") {
          stmts = stmts :+ st"v.$r = v.$l as $rtn;"
        } else if (violated.size > 0) {
          stmts = stmts :+
            st"""if (v.$l as i128) $violated (v.$r as i128) {
                |  let t = v.$l;
                |  v.$l = v.$r as $lt;
                |  v.$r = t as $rtn;
                |}"""
        }
      }
      return Some(
        st"""  .prop_map(|mut v| {
            |    for _ in 0..${rels.size} {
            |      ${(stmts, "\n")}
            |    }
            |    v
            |  })""")
    }

    // the strategy of plan i, repaired through its relations
    @pure def altStrategy(rt: AadlType, w: GumboRustWitness.Witness, i: Z): ST = {
      val gen = planStrategy(rt, ISZ(), HashSMap.empty[String, GumboRustWitness.Leaf] ++ w.genPlans(i))
      relationRepairs(rt, w.genRels(i)) match {
        case Some(repairs) =>
          return (
            st"""$gen
                |$repairs""")
        case _ => return gen
      }
    }

    @pure def dInvDefaultStrategy(rt: AadlType, custName: ST, plainBody: ST): Option[ST] = {
      (GumboRustDInvContracts.dInvOf(rt, cRustTypeProvider, store), witnesses.get(rt.name)) match {
        case (Some(info), Some(w)) =>
          val alts: ISZ[ST] = for (i <- 0 until w.genPlans.size) yield altStrategy(rt, w, i)
          val base: ST =
            if (alts.isEmpty) plainBody
            else if (alts.size == 1) alts(0)
            else
              st"""prop_oneof![
                  |  ${(alts, ",\n")}
                  |]"""
          val checker = GumboRustDataInvExec.checkerPath(info)
          val restrictedOpt: Option[ST] =
            if (w.genRestricted)
              Some(
                st"""// note: this covers only the alternatives of ${rt.name}'s invariants that codegen recognized;
                    |// use the _strategy_cust generator to test the others""")
            else None()
          // never filtered: a value the plan's ranges and repairs leave invalid becomes the witness,
          // so the run can't exhaust proptest's reject budgets (implementation review)
          return Some(
            st"""// values that satisfy ${rt.name}'s data invariants (plan step 5): the recognized clauses'
                |// ranges, repaired through their relations; what still fails becomes the witness
                |$restrictedOpt
                |$base
                |  .prop_map(|v| if $checker(v) { v } else { ${w.qualifiedConstName} })""")
        case _ => return None()
      }
    }

    for (o <- genTypes) {
      val rep = cRustTypeProvider.getRepresentativeType(o)
      val np = cRustTypeProvider.getTypeNameProvider(rep)

      val defaultIdent = RAST.IdentString(st"${(np.qualifiedRustNameS, "_")}_strategy_default".render)
      val custName = st"${(np.qualifiedRustNameS, "_")}_strategy_cust"

      def getDefaultGenerator(name: String, typ: AadlType): ST = {
        cRustTypeProvider.getRepresentativeType(typ) match {
          case b: BaseType =>
            return st"any::<${MicrokitTypeUtil.translateBaseTypeToRust(typ.name)}>()"
          case _ =>
            val npx = cRustTypeProvider.getTypeNameProvider(typ)
            return st"${(npx.qualifiedRustNameS, "_")}_strategy_default()"
        }
      }

      rep match {
        case b: BaseType =>
          val rustName = st"${(np.qualifiedRustNameS, "::")}".render
          if (!emittedPrimitives.contains(rustName)) {
            emittedPrimitives = emittedPrimitives + rustName

            val defaultStrategy = RAST.FnImpl(
              comments = ISZ(RAST.CommentRustDoc(ISZ(st"default proptest strategy for $rustName: any value of the type"))),
              visibility = RAST.Visibility.Public,
              sig = RAST.FnSig(
                ident = defaultIdent,
                fnDecl = RAST.FnDecl(
                  inputs = ISZ(),
                  outputs = RAST.FnRetTyImpl(RAST.TyFixMe(st"impl Strategy<Value = $rustName>"))),
                fnHeader = RAST.FnHeader(F), generics = None(), verusHeader = None()),
              body = Some(RAST.MethodBody(ISZ(RAST.BodyItemST(st"any::<$rustName>()")))),
              meta = ISZ(), attributes = ISZ(),
              verusAttributeSyntax = options.verusAttributeSyntax, contract = None())

            ret = ret :+ defaultStrategy

            if (rustName != "bool") {
              val custStrategy = RAST.FnImpl(
                comments = ISZ(RAST.CommentRustDoc(ISZ(st"custom proptest strategy for $rustName restricted to an inclusive range"))),
                visibility = RAST.Visibility.Public,
                sig = RAST.FnSig(
                  ident = RAST.IdentString(custName.render),
                  fnDecl = RAST.FnDecl(
                    inputs = ISZ(RAST.ParamImpl(
                      ident = RAST.IdentString("range"),
                      kind = RAST.TyFixMe(st"core::ops::RangeInclusive<$rustName>"))),
                    outputs = RAST.FnRetTyImpl(RAST.TyFixMe(st"impl Strategy<Value = $rustName>"))),
                  fnHeader = RAST.FnHeader(F), generics = None(), verusHeader = None()),
                body = Some(RAST.MethodBody(ISZ(RAST.BodyItemST(st"range")))),
                meta = ISZ(), attributes = ISZ(),
                verusAttributeSyntax = options.verusAttributeSyntax, contract = None())

              ret = ret :+ custStrategy
            }
          }

        case a: ArrayType =>
          val baseRep = cRustTypeProvider.getRepresentativeType(a.baseType)
          val baseNp = cRustTypeProvider.getTypeNameProvider(baseRep)
          val dim = st"${(np.packageRustNames, "::")}::${CRustTypePlugin.getArrayDimName(np, 0)}"

          // A String is valid only when terminated within its bounds: its dequeue drops it
          // otherwise (SharedMemorySafety-design.md, D6), so a generated one always has a NUL at
          // some position before its end -- through shrinking too, as the map applies to every
          // candidate.  The _cust strategy stays unrestricted, for tests that want invalid values.
          val isString: B = o.name == MicrokitLayout.stringTypeName || a.name == MicrokitLayout.stringTypeName
          val defaultBody: ST =
            if (isString)
              st"""($custName(${getDefaultGenerator("base_strategy", baseRep)}), 0..$dim).prop_map(|(mut s, n)| {
                  |  s[n] = 0;
                  |  s
                  |})"""
            else st"""$custName(${getDefaultGenerator("base_strategy", baseRep)})"""

          val defaultStrategy = RAST.FnImpl(
            visibility = RAST.Visibility.Public,
            sig = RAST.FnSig(
              ident = defaultIdent,
              fnDecl = RAST.FnDecl(
                inputs = ISZ(),
                outputs = RAST.FnRetTyImpl(RAST.TyFixMe(st"impl Strategy<Value = ${np.qualifiedRustName}>"))),
              fnHeader = RAST.FnHeader(F), generics = None(), verusHeader = None()),
            body = Some(RAST.MethodBody(ISZ(RAST.BodyItemST(defaultBody)))),
            meta = ISZ(), comments = ISZ(), attributes = ISZ(),
            verusAttributeSyntax = options.verusAttributeSyntax, contract = None())



          val baseStrategyName = st"${(baseNp.qualifiedRustNameS, "_")}_strategy".render
          val baseGeneric =
            RAST.GenericParam(
              ident = RAST.IdentString(baseStrategyName),
              attributes = ISZ(),
              bounds = RAST.GenericBoundFixMe(st"Strategy<Value = ${baseNp.qualifiedRustName}>"))

          val paramName = "base_strategy"
          val param = RAST.ParamImpl(
            ident = RAST.IdentString(paramName),
            kind = RAST.TyPath(items = ISZ(ISZ(baseStrategyName)), aadlType = None()))

          val custStrategy = RAST.FnImpl(
            visibility = RAST.Visibility.Public,
            sig = RAST.FnSig(
              ident = RAST.IdentString(custName.render),
              fnDecl = RAST.FnDecl(
                inputs = ISZ(param),
                outputs = RAST.FnRetTyImpl(
                  RAST.TyFixMe(st"impl Strategy<Value = ${np.qualifiedRustName}>"))),
              generics = Some(RAST.Generics(ISZ(baseGeneric))),
              fnHeader = RAST.FnHeader(F), verusHeader = None()),
            body = Some(RAST.MethodBody(ISZ(RAST.BodyItemST(
              st"""proptest::collection::vec(base_strategy, $dim)
                  |  .prop_map(|v| {
                  |    let boxed: Box<[${baseNp.qualifiedRustName}; $dim]> = v.into_boxed_slice().try_into().unwrap();
                  |    *boxed
                  |})""")))),
            meta = ISZ(), comments = ISZ(), attributes = ISZ(),
            verusAttributeSyntax = options.verusAttributeSyntax, contract = None())

          ret = ret :+ defaultStrategy :+ custStrategy

        case r: RecordType =>
          val items: ISZ[ST] = for(f <- r.fields.entries) yield getDefaultGenerator(f._1, f._2)
          val plainBody: ST =
            st"""$custName(
                |  ${(items, ",\n")}
                |)"""
          val body: ST = dInvDefaultStrategy(rep, custName, plainBody) match {
            case Some(b) => b
            case _ => plainBody
          }

          val defaultStrategy = RAST.FnImpl(
            visibility = RAST.Visibility.Public,
            sig = RAST.FnSig(
              ident = defaultIdent,
              fnDecl = RAST.FnDecl(
                inputs = ISZ(),
                outputs = RAST.FnRetTyImpl(RAST.TyFixMe(st"impl Strategy<Value = ${np.qualifiedRustName}>"))),
              fnHeader = RAST.FnHeader(F), generics = None(), verusHeader = None()),
            body = Some(RAST.MethodBody(ISZ(RAST.BodyItemST(body)))),
            meta = ISZ(), comments = ISZ(), attributes = ISZ(),
            verusAttributeSyntax = options.verusAttributeSyntax, contract = None())

          var strategyNames: ISZ[String] = ISZ()
          var fieldNames: ISZ[String] = ISZ()
          var params: ISZ[RAST.Param] = ISZ()
          var generics: ISZ[RAST.GenericParam] = ISZ()
          for (f <- r.fields.entries) {
            val ft = cRustTypeProvider.getTypeNameProvider(f._2)
            val strategyName = st"${f._1}_strategy".render
            strategyNames = strategyNames :+ strategyName
            fieldNames = fieldNames :+ f._1

            val genericName = st"${f._1}_${(ft.qualifiedRustNameS, "_")}_strategy".render

            generics = generics :+ RAST.GenericParam(
              ident = RAST.IdentString(genericName),
              attributes = ISZ(),
              bounds = RAST.GenericBoundFixMe(st"Strategy<Value = ${ft.qualifiedRustName}>"))
            params = params :+ RAST.ParamImpl(
              ident = RAST.IdentString(strategyName),
              kind = RAST.TyPath(items = ISZ(ISZ(genericName)), aadlType = None()))
          }

          val custStrategy = RAST.FnImpl(
            visibility = RAST.Visibility.Public,
            sig = RAST.FnSig(
              ident = RAST.IdentString(custName.render),
              fnDecl = RAST.FnDecl(
                inputs = params,
                outputs = RAST.FnRetTyImpl(
                  RAST.TyFixMe(st"impl Strategy<Value = ${np.qualifiedRustName}>"))),
              generics = Some(RAST.Generics(generics)),
              fnHeader = RAST.FnHeader(F), verusHeader = None()),
            body = Some(RAST.MethodBody(ISZ(RAST.BodyItemST(
              st"""(${(strategyNames, ", ")}).prop_map(|(${(fieldNames, ", ")})| {
                  |  ${np.qualifiedRustName} { ${(fieldNames, ", ")} }
                  |})""")))),
            meta = ISZ(), comments = ISZ(), attributes = ISZ(),
            verusAttributeSyntax = options.verusAttributeSyntax, contract = None())

          ret = ret :+ defaultStrategy :+ custStrategy

        case e: EnumType =>
          val bias_args: ISZ[Z] = for (v <- e.values) yield 1
          val bias_params: ISZ[RAST.Param] = for (v <- e.values) yield RAST.ParamImpl(
            ident = RAST.IdentString(s"${v}_bias"),
            kind = RAST.TyPath(items = ISZ(ISZ("u32")), aadlType = None()))
          val items: ISZ[ST] = for(v <- e.values) yield st"${v}_bias => Just(${np.qualifiedRustName}::${v})"

          ret = ret :+ RAST.FnImpl(
            visibility = RAST.Visibility.Public,
            sig = RAST.FnSig(
              ident = defaultIdent,
              fnDecl = RAST.FnDecl(
                inputs = ISZ(),
                outputs = RAST.FnRetTyImpl(RAST.TyFixMe(st"impl Strategy<Value = ${np.qualifiedRustName}>"))),
              fnHeader = RAST.FnHeader(F), generics = None(), verusHeader = None()),
            body = Some(RAST.MethodBody(ISZ(RAST.BodyItemST(
              st"$custName(${(bias_args, ", ")})")))),
            meta = ISZ(), comments = ISZ(), attributes = ISZ(),
            verusAttributeSyntax = options.verusAttributeSyntax, contract = None())

          ret = ret :+ RAST.FnImpl(
            visibility = RAST.Visibility.Public,
            sig = RAST.FnSig(
              ident = RAST.IdentString(custName.render),
              fnDecl = RAST.FnDecl(
                inputs = bias_params,
                outputs = RAST.FnRetTyImpl(RAST.TyFixMe(st"impl Strategy<Value = ${np.qualifiedRustName}>"))),
              fnHeader = RAST.FnHeader(F), generics = None(), verusHeader = None()),
            body = Some(RAST.MethodBody(ISZ(RAST.BodyItemST(
              st"""prop_oneof![
                  |  ${(items, ",\n")}
                  |]""")))),
            meta = ISZ(), comments = ISZ(), attributes = ISZ(),
            verusAttributeSyntax = options.verusAttributeSyntax, contract = None())
        case x =>
          halt("Unexpected type: $x")
      }
    }

    return ret
  }

  @pure def genTestEntries(thread: AadlThread, cRustTypeProvider: CRustTypeProvider, reporter: Reporter): ISZ[RAST.Item] = {
    val threadId = MicrokitUtil.getComponentIdPath(thread)

    if (thread.isSporadic()) {
      reporter.error(thread.posOpt, MicrokitCodegen.toolName, "Sporadic Rust threads are not currently supported")
      return ISZ()
    }

    val inDataPortInits: Option[ST] = {
      var ret = ISZ[ST]()
      for (p <- thread.getPorts().filter(p => p.direction == Direction.In && p.isInstanceOf[AadlDataPort])) {
        val d = p.asInstanceOf[AadlDataPort]
        ret = ret :+ st"test_apis::put_${p.identifier}(${MicrokitTypeUtil.getCRustTypeDefaultValue(d.aadlType, cRustTypeProvider)});"
      }
      if (ret.nonEmpty) Some(st"""
                                 |// populate incoming data ports
                                 |${(ret, "\n")}
                                 |""")
      else None()
    }

    return ISZ(RAST.ItemST(
      st"""mod tests {
          |  // NOTE: need to run tests sequentially to prevent race conditions
          |  //       on the app and the testing apis which are static
          |  use serial_test::serial;
          |
          |  use crate::test::util::*;
          |  use ${CRustTypePlugin.usePath};
          |
          |  #[test]
          |  #[serial]
          |  fn test_initialization() {
          |    crate::${threadId}_initialize();
          |  }
          |
          |  #[test]
          |  #[serial]
          |  fn test_compute() {
          |    crate::${threadId}_initialize();
          |    ${(inDataPortInits, "\n")}
          |    crate::${threadId}_timeTriggered();
          |  }
          |}"""))
  }

  @pure override def finalizeMicrokit(model: Aadl, options: HamrCli.CodegenOption, types: AadlTypes, symbolTable: SymbolTable, store: Store, reporter: Reporter): (Store, ISZ[Resource]) = {
    var localStore = store
    var resources: ISZ[Resource] = ISZ()

    for (e <- CRustTestingPlugin.getCRustTestingContributions(store).get.testingContributions.entries) {
      val thread = symbolTable.componentMap.get(e._1).get.asInstanceOf[AadlThread]
      val threadId = MicrokitUtil.getComponentIdPath(thread)

      val componentCrateDir = CRustComponentPlugin.componentCrateDirectory(thread, options, store)
      val componentSrcDir = s"$componentCrateDir/src"
      val componentTestDir = s"$componentSrcDir/test"
      val componentTestUtilDir = s"$componentTestDir/util"

      { // src/test/mod.rs
        val content =
          st"""${CommentTemplate.safeToEditComment_slash}
              |
              |${(for(i <- e._2.modEntries) yield  i.prettyST, "\n\n")}
              |"""
        val path = s"$componentTestDir/mod.rs"
        resources = resources :+ ResourceUtil.createResource(path, content, F)
      }

      { // src/test/tests.rs
        val content =
          st"""${CommentTemplate.safeToEditComment_slash}
              |
              |${(for(i <- e._2.testsEntries) yield i.prettyST, "\n\n")}
              |"""
        val path = s"$componentTestDir/tests.rs"
        resources = resources :+ ResourceUtil.createResource(path, content, F)
      }

      { // src/test/util/mod.rs
        val content =
          st"""${CommentTemplate.doNotEditComment_slash}
              |
              |${(for(i <- e._2.utilModEntries) yield  i.prettyST, "\n\n")}
              |"""
        val path = s"$componentTestUtilDir/mod.rs"
        resources = resources :+ ResourceUtil.createResource(path, content, T)
      }

      { // src/test/util/generators.rs
        // the generators were made in handle, before the data invariants were known
        // (GumboRustPlugin runs later); with any, make them again so the defaults of the types
        // with one generate values that satisfy it (plan step 5)
        val proptestEntries: ISZ[RAST.Item] =
          if (GumboRustDInvContracts.modelHasDInv(store))
            genProptestGenerators(MicrokitLinterPlugin.getTouchedTypes(store), thread,
              CRustTypePlugin.getCRustTypeProvider(store).get, model, options, types, symbolTable, store, reporter)
          else e._2.proptestEntries
        val content =
          st"""${CommentTemplate.doNotEditComment_slash}
              |
              |use data::*;
              |
              |use proptest::prelude::*;
              |
              |${(for(p <- proptestEntries) yield p.prettyST, "\n\n")}
              |"""
        val path = s"$componentTestUtilDir/generators.rs"
        resources = resources :+ ResourceUtil.createResource(path, content, T)
      }

      { // src/test/util/test_apis.rs
        val content =
          st"""${CommentTemplate.doNotEditComment_slash}
              |
              |use crate::bridge::extern_c_api as extern_api;
              |use ${CRustTypePlugin.usePath};
              |
              |use proptest::prelude::*;
              |
              |${(for(i <- e._2.testApiEntries) yield i.prettyST, "\n\n")}
              |"""
        val path = s"$componentTestUtilDir/test_apis.rs"
        resources = resources :+ ResourceUtil.createResource(path, content, T)
      }
    }

    return (localStore + s"FINALIZED_$name" ~> BoolValue(T), resources)
  }

}

@datatype class DefaultCRustTestingPlugin extends CRustTestingPlugin {
  val name: String = "CRustTestingPlugin"
}