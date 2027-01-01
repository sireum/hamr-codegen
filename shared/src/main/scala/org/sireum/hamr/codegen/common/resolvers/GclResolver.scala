// #Sireum
package org.sireum.hamr.codegen.common.resolvers

import org.sireum._
import org.sireum.hamr.codegen.common.CommonUtil
import org.sireum.hamr.codegen.common.CommonUtil.{IdPath, MapValue, Store, TypeIdPath, isInFeature}
import org.sireum.hamr.codegen.common.symbols._
import org.sireum.hamr.codegen.common.types._
import org.sireum.hamr.codegen.common.util.{GclUtil, NameUtil}
import org.sireum.hamr.ir._
import org.sireum.lang.ast.MethodContract.Simple
import org.sireum.lang.ast.{Exp, Purity, ResolvedAttr, ResolvedInfo, TypeParam}
import org.sireum.lang.symbol.Resolver.{NameMap, QName, TypeMap, resolverKind, typeName, typeParamMap}
import org.sireum.lang.symbol.{Info, Resolver, Scope, TypeInfo}
import org.sireum.lang.tipe.{TypeChecker, TypeHierarchy, TypeOutliner}
import org.sireum.lang.{ast => AST}
import org.sireum.message.{Message, Position, Reporter, ReporterImpl}

object GclResolver {

  val KEY_IndexingTypeFingerprints: String = "KEY_IndexingTypeFingerprints"
  @strictpure def getIndexingTypeFingerprints(store: Store): Map[String, TypeIdPath] =
    store.getOrElse(KEY_IndexingTypeFingerprints, MapValue[String, TypeIdPath](Map.empty))
      .asInstanceOf[MapValue[String, TypeIdPath]].map

  @strictpure def putIndexingTypeFingerprints(m: Map[String, TypeIdPath], store: Store): Store =
    store + KEY_IndexingTypeFingerprints ~> MapValue(m)

  val KEY_SlangTypeToAadlType: String = "KEY_SlangTypeToAadlType"
  @strictpure def getSlangTypeToAadlType(store: Store): Map[AST.Typed, TypeIdPath] =
    store.getOrElse(KEY_SlangTypeToAadlType, MapValue[AST.Typed, TypeIdPath](Map.empty))
      .asInstanceOf[MapValue[AST.Typed, TypeIdPath]].map

  @strictpure def putSlangTypeToAadlType(m: Map[AST.Typed, TypeIdPath], store: Store): Store =
    store + KEY_SlangTypeToAadlType ~> MapValue(m)

  val KEY_ResolvedComponentAliasMap: String = "KEY_ResolvedComponentAliasMap"
  @strictpure def getResolvedComponentAliasMap(store: Store): Map[String, IdPath] =
    store.getOrElse(KEY_ResolvedComponentAliasMap, MapValue[String, IdPath](Map.empty))
      .asInstanceOf[MapValue[String, IdPath]].map

  @strictpure def putResolvedComponentAliasMap(m: Map[String, IdPath], store: Store): Store =
    store + KEY_ResolvedComponentAliasMap ~> MapValue(m)

  @sig trait SymbolHolder

  @datatype class AadlSymbolHolder(symbol: AadlSymbol) extends SymbolHolder

  @datatype class GclSymbolHolder(symbol: GclSymbol) extends SymbolHolder

  val toolName: String = "GCL-Resolver"

  def reportError(posOpt: Option[Position], message: String, reporter: Reporter): Unit = {
    reporter.error(posOpt, toolName, s"GclResolver: $message")
  }

  def reportWarn(posOpt: Option[Position], message: String, reporter: Reporter): Unit = {
    reporter.warn(posOpt, toolName, s"GclResolver: $message")
  }

  val GUMBO__Library: String = "GUMBO__Library"

  val uif__HasEvent: String = "uif__HasEvent"
  val uif__MaySend: String = "uif__MaySend"
  val uif__MustSend: String = "uif__MustSend"
  val uif__MustSendWithExpectedValue: String = "uif__MustSendWithExpectedValue"
  val uif__NoSend: String = "uif__NoSend"

  val uifs: ops.ISZOps[String] = ops.ISZOps(ISZ(uif__HasEvent, uif__MaySend, uif__MustSend, uif__MustSendWithExpectedValue, uif__NoSend))

  val apiName: String = "api"

  @enum object RewriteMode {
    "Normal" // no rewrites of api calls
    "Api" // add api calls
    "ApiGet" // add get to api calls
  }

  @pure def libraryReporter: TypeChecker = {
    return org.sireum.lang.FrontEnd.checkedLibraryReporter._1
  }


  /** The port arguments (simple names) of the MustSend(p, v) calls in an expression. */
  @record class MustSendValueScan() extends org.sireum.hamr.ir.MTransformer {
    var ports: ISZ[String] = ISZ()

    override def pre_langastExpInvoke(o: Exp.Invoke): org.sireum.hamr.ir.MTransformer.PreResult[Exp] = {
      if (o.ident.id.value == uif__MustSendWithExpectedValue && o.args.nonEmpty) {
        o.args(0) match {
          case i: Exp.Ident => ports = ports :+ i.id.value
          case _ =>
        }
      }
      return org.sireum.hamr.ir.MTransformer.PreResult(T, MNone[Exp]())
    }
  }

  /** The positions of the MaySend(p) calls in an expression: HAMR gives MaySend no meaning, so it is
    * rejected before type checking (whose error would be opaque: MaySend's port parameter is not
    * generic). */
  @record class MaySendScan() extends org.sireum.hamr.ir.MTransformer {
    var positions: ISZ[Option[Position]] = ISZ()

    override def pre_langastExpInvoke(o: Exp.Invoke): org.sireum.hamr.ir.MTransformer.PreResult[Exp] = {
      if (o.ident.id.value == uif__MaySend) {
        positions = positions :+ o.posOpt
      }
      return org.sireum.hamr.ir.MTransformer.PreResult(T, MNone[Exp]())
    }
  }

  @record class SymbolFinder(val mode: RewriteMode.Type,
                             val context: AadlComponent,
                             val isContextGeneralAssumeClause: B,
                             val isIntegrationContext: B,
                             val indexingTypeFingerprints: Map[String, TypeIdPath],

                             val stateVars: ISZ[GclStateVar],
                             val specFuncs: Map[ISZ[String], GclMethod],
                             val symbolTable: SymbolTable,
                             // composition port-alias names backing an event/event-data
                             // port; such aliases resolve to a payload-typed var, so a
                             // value reference `alias(.field)` is rewritten to
                             // `alias.get(.field)` and `HasEvent(alias)` to `alias.nonEmpty`.
                             val optionalCompositionAliases: Set[String],
                             // the optional aliases whose backing port is outgoing, with
                             // that port: NoSend(alias) -> `alias.isEmpty`, MustSend(alias)
                             // -> `alias.nonEmpty`, MustSend(alias, v) -> `alias.nonEmpty &&
                             // alias.get == v`
                             val outgoingCompositionAliasPorts: Map[String, AadlPort]) extends org.sireum.hamr.ir.MTransformer {
    var symbols: Set[SymbolHolder] = Set.empty
    var reporter: Reporter = ReporterImpl(ISZ())
    var apiReferences: Set[AadlPort] = Set.empty

    val rewriteApiCalls: B = mode match {
      case RewriteMode.ApiGet => T
      case RewriteMode.Api => T
      case _ => F
    }
    val addGetToApiCalls: B = mode == RewriteMode.ApiGet

    /** i names a composition port alias for an event or event-data port (one of optionalCompositionAliases). An
      * alias is a system-level var, so a quantified variable (a local) spelled the same is not one and is left
      * alone (plan step 30) */
    def isOptionalAlias(i: Exp.Ident): B = {
      if (i.typedOpt.isEmpty || !optionalCompositionAliases.contains(i.id.value)) {
        return F
      }
      i.attr.resOpt match {
        case Some(_: AST.ResolvedInfo.Var) => return T
        case _ => return F
      }
    }

    def lookup(name: String, fqn: ISZ[String], resOpt: Option[ResolvedInfo], optPos: Option[Position]): Option[SymbolHolder] = {
      context match {
        case a: AadlData =>
          var cands: ISZ[SymbolHolder] = a.subComponents.filter((p: AadlComponent) => p.identifier == name)
            .map((s: AadlComponent) => AadlSymbolHolder(s))
            .map((s: AadlSymbolHolder) => s.asInstanceOf[SymbolHolder]) // make tipe happy

          if (cands.isEmpty) {
            if (specFuncs.contains(fqn)) {
              cands = cands :+ GclSymbolHolder(specFuncs.get(fqn).get)
            }
          }

          if (cands.isEmpty) {
            resOpt match {
              case Some(ario: AST.ResolvedInfo.Object) =>
                // must be a call to a data type constructor
                return None()
              case _ if indexingTypeFingerprints.contains(name) =>
                // an array index helper (the resolver's own, e.g. in an invariant indexing an array field)
                return None()
              case _ =>
                reportError(optPos, s"Could not find ${name} in data component ${a.identifier}", reporter)
                return None()
            }
          }

          if (cands.isEmpty) {
            reportError(optPos, s"Could not find ${name} in data component ${a.identifier}", reporter)
            return None()
          } else if (cands.size > 1) {
            reportError(optPos, s"Found ${cands.size} instances of ${name} in data component ${a.identifier}", reporter)
            return None()
          } else {
            return Some(cands(0))
          }
        case a: AadlThread =>
          var cands: ISZ[SymbolHolder] = a.getPorts().filter((p: AadlPort) => p.identifier == name)
            .map((p: AadlPort) => AadlSymbolHolder(p))
            .map((f: AadlSymbolHolder) => f.asInstanceOf[SymbolHolder]) // make tipe happy

          if (cands.isEmpty) {
            cands = stateVars.filter((p: GclStateVar) => p.name == name)
              .map((p: GclStateVar) => GclSymbolHolder(p))
              .map((m: GclSymbolHolder) => m.asInstanceOf[SymbolHolder]) // make tipe happy
          }

          if (cands.isEmpty) {
            if (specFuncs.contains(fqn)) {
              cands = cands :+ GclSymbolHolder(specFuncs.get(fqn).get)
            }
          }

          if (cands.isEmpty) {
            resOpt match {
              case Some(ario: AST.ResolvedInfo.Object) =>
                // must be a call to a data type constructor
                return None()
              case _ =>
                //reporter.error(optPos, toolName, s"Could not find ${name} in thread component ${a.identifier}")
                return None()
            }
          }

          if (cands.size > 1) {
            reportError(optPos, s"Found ${cands.size} instances of ${name} in thread component ${a.identifier}", reporter)
            return None()
          } else {
            return Some(cands(0))
          }
        case a: AadlSystem =>
          var cands: ISZ[SymbolHolder] = ISZ()

          if (specFuncs.contains(fqn)) {
            cands = cands :+ GclSymbolHolder(specFuncs.get(fqn).get)
          }

          if (cands.isEmpty) {
            resOpt match {
              case Some(ario: AST.ResolvedInfo.Object) =>
                return None()
              case _ =>
                return None()
            }
          }

          if (cands.size > 1) {
            reportError(optPos, s"Found ${cands.size} instances of ${name} in system component ${a.identifier}", reporter)
            return None()
          } else {
            return Some(cands(0))
          }
        case x =>
          reportError(optPos, s"Was expecting either a Thread, Data, or System component but received ${x}", reporter)
          return None()
      }
    }

    def processIdent(o: Exp.Ident): Option[SymbolHolder] = {
      o.attr.resOpt match {
        case Some(e: AST.ResolvedInfo.Enum) => // ignore
        case Some(e: AST.ResolvedInfo.Package) => // ignore
        case Some(x) =>
          val fqName: ISZ[String] = x match {
            case e: AST.ResolvedInfo.LocalVar =>
              // must be quantifier variable
              return None()
            case e: AST.ResolvedInfo.Var => e.owner :+ e.id
            case e: AST.ResolvedInfo.Method => e.owner :+ e.id
            case e: AST.ResolvedInfo.Object => e.name
            case AST.ResolvedInfo.BuiltIn(AST.ResolvedInfo.BuiltIn.Kind.Apply) =>
              return None()
            case x =>
              reportError(o.fullPosOpt, s"Wasn't expecting $x while resolving Ident", reporter)
              ISZ()
          }
          return lookup(o.id.value, fqName, o.resOpt, o.fullPosOpt)
        case _ => reportError(o.fullPosOpt, s"Ident '$o' did not resolve", reporter)
      }
      return None()
    }

    // `alias.<name>` on a composition port alias (an Option of its payload): <name> is
    // Option's isEmpty or nonEmpty (`ret` is B) or get (`ret` is the alias's payload type)
    def aliasOptionSelect(alias: Exp.Ident, name: String, ret: AST.Typed, posOpt: Option[Position]): Exp = {
      val ri = AST.ResolvedInfo.Method(
        isInObject = F, mode = AST.MethodMode.Method, typeParams = ISZ(),
        owner = ISZ("org", "sireum", "Option"), id = name,
        paramNames = ISZ(), reads = IS(), writes = ISZ(),
        tpeOpt = Some(AST.Typed.Fun(purity = AST.Purity.StrictPure, isByName = T, args = ISZ(), ret = ret)),
        defPosOpt = None())
      val typed = AST.Typed.Method(isInObject = ri.isInObject, mode = ri.mode, typeParams = ri.typeParams,
        owner = ri.owner, name = ri.id, paramNames = ri.paramNames, tpe = ri.tpeOpt.get)
      val ra = AST.ResolvedAttr(posOpt = posOpt, resOpt = Some(ri), typedOpt = Some(typed))
      return Exp.Select(receiverOpt = Some(alias), id = AST.Id(name, AST.Attr(posOpt = alias.fullPosOpt)), targs = ISZ(), attr = ra)
    }

    override def pre_langastExpInvoke(o: Exp.Invoke): org.sireum.hamr.ir.MTransformer.PreResult[Exp] = {

      val emptyAttr = AST.Attr(posOpt = o.fullPosOpt)
      val emptyRAttr = AST.ResolvedAttr(posOpt = o.fullPosOpt, resOpt = None(), typedOpt = None())

      // HasEvent(<composition port alias>) -> bare alias.nonEmpty. Handled first,
      // independent of whether the call carries a receiver (the system-object uif
      // registration may qualify it) and before the incoming-event-port api path.
      if (o.ident.id.value == uif__HasEvent && o.args.size == 1) {
        o.args(0) match {
          case i: Exp.Ident if isOptionalAlias(i) =>
            val nonEmptyRI = AST.ResolvedInfo.Method(
              isInObject = F, mode = AST.MethodMode.Method, typeParams = ISZ(),
              owner = ISZ("org", "sireum", "Option"), id = "nonEmpty",
              paramNames = ISZ(), reads = IS(), writes = ISZ(),
              tpeOpt = Some(AST.Typed.Fun(purity = AST.Purity.StrictPure, isByName = T, args = ISZ(), ret = AST.Typed.bOpt.get)),
              defPosOpt = None())
            val nonEmptyTyped = AST.Typed.Method(isInObject = nonEmptyRI.isInObject, mode = nonEmptyRI.mode, typeParams = nonEmptyRI.typeParams,
              owner = nonEmptyRI.owner, name = nonEmptyRI.id, paramNames = nonEmptyRI.paramNames, tpe = nonEmptyRI.tpeOpt.get)
            val nonEmptyRa = AST.ResolvedAttr(posOpt = o.posOpt, resOpt = Some(nonEmptyRI), typedOpt = Some(nonEmptyTyped))
            return org.sireum.hamr.ir.MTransformer.PreResult(F, MSome(Exp.Select(receiverOpt = Some(i), id = AST.Id("nonEmpty", emptyAttr), targs = ISZ(), attr = nonEmptyRa)))
          case _ =>
        }
      }

      // NoSend / MustSend on a composition port alias backed by an OUTGOING event or
      // event-data port read the channel that port sends on, as HasEvent(alias) does:
      // NoSend(a) -> a.isEmpty, MustSend(a) -> a.nonEmpty, MustSend(a, v) ->
      // a.nonEmpty && a.get == v. Handled here, before the component api path, which
      // knows only a component's own ports. An alias backed by an incoming port is
      // rejected: its component receives on that channel rather than sending on it.
      val invokeId: String = o.ident.id.value
      if ((invokeId == uif__NoSend || invokeId == uif__MustSend || invokeId == uif__MustSendWithExpectedValue) && o.args.nonEmpty) {
        o.args(0) match {
          case i: Exp.Ident if isOptionalAlias(i) =>
            val aliasName = i.id.value
            val predName: String = if (invokeId == uif__NoSend) "NoSend" else "MustSend"
            outgoingCompositionAliasPorts.get(aliasName) match {
              case Some(port) =>
                if (invokeId == uif__NoSend) {
                  if (o.args.size != 1) {
                    reportError(o.fullPosOpt, s"Invalid NoSend expression. NoSend takes one argument, the port alias '$aliasName'", reporter)
                    return org.sireum.hamr.ir.MTransformer.PreResult(T, MNone())
                  }
                  return org.sireum.hamr.ir.MTransformer.PreResult(F, MSome(aliasOptionSelect(i, "isEmpty", AST.Typed.bOpt.get, o.posOpt)))
                }
                if (o.args.size == 1) {
                  return org.sireum.hamr.ir.MTransformer.PreResult(F, MSome(aliasOptionSelect(i, "nonEmpty", AST.Typed.bOpt.get, o.posOpt)))
                }
                if (o.args.size != 2) {
                  reportError(o.fullPosOpt, "Invalid MustSend expression. Too many arguments", reporter)
                  return org.sireum.hamr.ir.MTransformer.PreResult(T, MNone())
                }
                if (!port.isInstanceOf[AadlEventDataPort]) {
                  reportError(o.fullPosOpt, s"Invalid MustSend expression. Port alias '$aliasName' is backed by an event port, which carries no value to compare", reporter)
                  return org.sireum.hamr.ir.MTransformer.PreResult(T, MNone())
                }
                val expectedValue: Exp = o.args(1) match {
                  case s@Exp.Select(Some(t: Exp.This), id, _) => Exp.Ident(id, s.attr) // strip off 'this'
                  case x => x
                }
                // the expected value is an ordinary expression: rewrite it as any other
                // (another optional alias becomes `alias.get`), since PreResult(F, ..)
                // below stops the transformer from descending into it
                val rewrittenExpectedValue: Exp = transform_langastExp(expectedValue) match {
                  case MSome(e) => e
                  case _ => expectedValue
                }
                val valueEq = Exp.Binary(aliasOptionSelect(i, "get", i.typedOpt.get, o.posOpt), "==", rewrittenExpectedValue, o.attr, o.attr.posOpt)
                val sent = aliasOptionSelect(i, "nonEmpty", AST.Typed.bOpt.get, o.posOpt)
                return org.sireum.hamr.ir.MTransformer.PreResult(F, MSome(Exp.Binary(sent, "&&", valueEq, o.attr, o.attr.posOpt)))
              case _ =>
                reportError(o.fullPosOpt, s"Invalid $predName expression. Port alias '$aliasName' is backed by an incoming port; $predName applies to aliases of outgoing event or event-data ports (HasEvent($aliasName) tests for an event on its channel)", reporter)
                return org.sireum.hamr.ir.MTransformer.PreResult(T, MNone())
            }
          case _ =>
        }
      }

      if (o.receiverOpt.isEmpty) {
        if (!uifs.contains(o.ident.id.value)) {
          // the arguments are ordinary expressions (e.g. an index naming a state variable or a
          // port): rewrite them as any other, since PreResult(F, ..) below stops the transformer
          // from descending into them
          def rewrittenArgs(): ISZ[Exp] = {
            var r = ISZ[Exp]()
            for (a <- o.args) {
              transform_langastExp(a) match {
                case MSome(e) => r = r :+ e
                case _ => r = r :+ a
              }
            }
            return r
          }
          // e.g. assuming RxIn is an incoming event data port with an array payload
          //      RxIn(0)
          post_langastExpIdent(o.ident) match {
            case MSome(s@Exp.Select(receiverOpt, id@AST.Id("get"), _)) =>
              // 'port' must be an event data port
              // port(..) --> api.port.get(..)
              return org.sireum.hamr.ir.MTransformer.PreResult(F, MSome(
                o(receiverOpt = receiverOpt, ident = Exp.Ident(id, emptyRAttr), args = rewrittenArgs())))

            case MSome(e : Exp.Select) =>
              // e.g. could be a call to a gumbo function or an array indexing
              // expression on a data port
              // myArrayInt32(i) --> api.myArrayInt32(i)

              return org.sireum.hamr.ir.MTransformer.PreResult(F, MSome(
                o(receiverOpt = e.receiverOpt, ident = Exp.Ident(e.id, e.attr), args = rewrittenArgs())))

            case MSome(e : Exp.Input) =>
              o match {
                case i @ AST.Exp.Invoke(None(), ident, _, targs, args) =>
                  return org.sireum.hamr.ir.MTransformer.PreResult(F, MSome(
                    AST.Exp.Invoke(
                      receiverOpt = Some(e),
                      ident = AST.Exp.Ident(AST.Id("apply", emptyAttr), emptyRAttr),
                      rTypes = ISZ(),
                      targs = targs,
                      args = rewrittenArgs(),
                      attr = AST.ResolvedAttr(posOpt = o.posOpt, resOpt = o.attr.resOpt, typedOpt = o.attr.typedOpt))))
                case x =>
                  halt(s"Not expecting ${x} for rewritten state var: ${e}")
              }

            case MSome(e) =>
              halt(s"Unexpected: ${e} -- ${o}")

            case _ => return org.sireum.hamr.ir.MTransformer.PreResult(T, MNone())
          }
        } else {
          if (isIntegrationContext) {
            reportError(o.fullPosOpt, s"${o.ident.id.value} cannot be used in integration constraints. Integration constraints are only evaluated when data is present on the port, so event-checking predicates are unnecessary", reporter)
            return org.sireum.hamr.ir.MTransformer.PreResult(T, MNone())
          }
          if (o.ident.id.value == uif__MustSend || o.ident.id.value == uif__MustSendWithExpectedValue) {
            if (o.args.isEmpty) {
              reportError(o.fullPosOpt, "Invalid MustSend expression. First argument must be outgoing event port", reporter)
              return org.sireum.hamr.ir.MTransformer.PreResult(T, MNone())
            }

            val onlyIdent: Exp.Ident = o.args(0) match {
              case Exp.Select(Some(t: Exp.This), id, _) =>
                // strip 'this' off that's added by tipe
                halt("should be infeasible now")
              case i: Exp.Ident => i
              case _ =>
                reportError(o.fullPosOpt, "Invalid MustSend expression. First argument must (currently) be the simple name of an outgoing event port", reporter)
                return org.sireum.hamr.ir.MTransformer.PreResult(T, MNone())
            }

            processIdent(onlyIdent) match {
              case Some(ash@AadlSymbolHolder(aadlFeatureEvent: AadlFeatureEvent)) if aadlFeatureEvent.direction == Direction.Out =>

                if (!aadlFeatureEvent.isInstanceOf[AadlEventPort] && !aadlFeatureEvent.isInstanceOf[AadlEventDataPort]) {
                  reportError(o.fullPosOpt, "Invalid MustSend expression. First argument must an an outgoing event port", reporter)
                  return org.sireum.hamr.ir.MTransformer.PreResult(T, MNone())
                }

                val p = aadlFeatureEvent.asInstanceOf[AadlPort]

                symbols = symbols + ash
                apiReferences = apiReferences + p

                if (o.args.size == 1) { // MustSend(portIdent)
                  // api
                  val api: Exp = Exp.Ident(id = AST.Id(value = apiName, attr = emptyAttr), attr = emptyRAttr)

                  // api.portid
                  val api_portid: Exp = {
                    val tn = AST.Typed.Name(ids = ISZ("org", "sireum", "Option"), rTypeOpt = AST.Typed.noRType, args = ISZ(onlyIdent.typedOpt.get))

                    val ra = AST.ResolvedAttr(posOpt = o.posOpt, resOpt = onlyIdent.resOpt, typedOpt = Some(tn))

                    Exp.Select(receiverOpt = Some(api), id = onlyIdent.id, targs = ISZ(), attr = ra)
                  }

                  // api.portid.nonEmpty
                  val api_portid_nonEmpty: Exp = {
                    val nonEmptyRI = AST.ResolvedInfo.Method(
                      isInObject = F, mode = AST.MethodMode.Method, typeParams = ISZ(),
                      owner = ISZ("org", "sireum", "Option"), id = "nonEmpty",
                      paramNames = ISZ(), reads = IS(), writes = ISZ(),
                      tpeOpt = Some(AST.Typed.Fun(purity = AST.Purity.StrictPure, isByName = T, args = ISZ(), ret = AST.Typed.bOpt.get)),
                      defPosOpt = None())

                    val nonEmptyTyped = AST.Typed.Method(isInObject = nonEmptyRI.isInObject, mode = nonEmptyRI.mode, typeParams = nonEmptyRI.typeParams,
                      owner = nonEmptyRI.owner, name = nonEmptyRI.id, paramNames = nonEmptyRI.paramNames, tpe = nonEmptyRI.tpeOpt.get)

                    val nonEmptyRa = AST.ResolvedAttr(posOpt = o.posOpt, resOpt = Some(nonEmptyRI), typedOpt = Some(nonEmptyTyped))

                    Exp.Select(receiverOpt = Some(api_portid), id = AST.Id("nonEmpty", emptyAttr), targs = o.targs, attr = nonEmptyRa)
                  }

                  return org.sireum.hamr.ir.MTransformer.PreResult(F, MSome(api_portid_nonEmpty))

                } else if (o.args.size == 2) { // MustSend(portIdent, expectedValue)

                  if (aadlFeatureEvent.isInstanceOf[AadlEventPort]) {
                    reportError(o.fullPosOpt, "Invalid MustSend expression. Expected value not supported for event ports", reporter)
                    return org.sireum.hamr.ir.MTransformer.PreResult(T, MNone())
                  }

                  val expectedValue: Exp = o.args(1) match {
                    case s@Exp.Select(Some(t: Exp.This), id, _) => Exp.Ident(id, s.attr) // strip off 'this'
                    case x => x
                  }

                  expectedValue match {
                    case valueIdent: Exp.Ident =>
                      processIdent(valueIdent) match {
                        case Some(g: GclSymbolHolder) => symbols = symbols + g
                        case _ => // expected value can be any legal Ident
                      }
                    case _ => // expected value can be any legal Ident
                  }

                  // The expected value is an ordinary expression, and may name a port: rewrite it
                  // as every other expression is (port -> api.port).  Returning PreResult(F, ..)
                  // below stops the transformer from descending into it, so without this a port
                  // was left as a bare name the generated Verus and GUMBOX code cannot resolve.
                  val rewrittenExpectedValue: Exp = transform_langastExp(expectedValue) match {
                    case MSome(e) => e
                    case _ => expectedValue
                  }

                  // api
                  val api: Exp = Exp.Ident(id = AST.Id(value = apiName, attr = emptyAttr), attr = emptyRAttr)

                  // api.portid
                  val api_portid: Exp = {
                    val tn = AST.Typed.Name(ids = ISZ("org", "sireum", "Option"), rTypeOpt = AST.Typed.noRType, args = ISZ(onlyIdent.typedOpt.get))

                    val ra = AST.ResolvedAttr(posOpt = o.posOpt, resOpt = onlyIdent.resOpt, typedOpt = Some(tn))

                    Exp.Select(receiverOpt = Some(api), id = onlyIdent.id, targs = ISZ(), attr = ra)
                  }

                  // api.portid.get
                  val api_portid_get: Exp = {
                    val getRI = AST.ResolvedInfo.Method(
                      isInObject = F, mode = AST.MethodMode.Method, typeParams = ISZ(),
                      owner = ISZ("org", "sireum", "Option"), id = "get",
                      paramNames = ISZ(), reads = IS(), writes = ISZ(),
                      tpeOpt = Some(AST.Typed.Fun(purity = AST.Purity.StrictPure, isByName = T, args = ISZ(), ret = onlyIdent.attr.typedOpt.get)),
                      defPosOpt = None())

                    val getTyped = AST.Typed.Method(isInObject = getRI.isInObject, mode = getRI.mode, typeParams = getRI.typeParams,
                      owner = getRI.owner, name = getRI.id, paramNames = getRI.paramNames, tpe = getRI.tpeOpt.get)

                    val getRa = AST.ResolvedAttr(posOpt = o.posOpt, resOpt = Some(getRI), typedOpt = Some(getTyped))

                    Exp.Select(receiverOpt = Some(api_portid), id = AST.Id("get", emptyAttr), targs = o.targs, attr = getRa)
                  }

                  // api.portid.get == expectedValue
                  val be = Exp.Binary(api_portid_get, "==", rewrittenExpectedValue, o.attr, o.attr.posOpt)

                  // api.portid.nonempty
                  val api_portid_nonempty: Exp = {
                    val nonEmptyRI = AST.ResolvedInfo.Method(
                      isInObject = F, mode = AST.MethodMode.Method, typeParams = ISZ(),
                      owner = ISZ("org", "sireum", "Option"), id = "nonEmpty",
                      paramNames = ISZ(), reads = IS(), writes = ISZ(),
                      tpeOpt = Some(AST.Typed.Fun(purity = AST.Purity.StrictPure, isByName = T, args = ISZ(), ret = AST.Typed.bOpt.get)),
                      defPosOpt = None())

                    val nonEmptyTyped = AST.Typed.Method(isInObject = nonEmptyRI.isInObject, mode = nonEmptyRI.mode, typeParams = nonEmptyRI.typeParams,
                      owner = nonEmptyRI.owner, name = nonEmptyRI.id, paramNames = nonEmptyRI.paramNames, tpe = nonEmptyRI.tpeOpt.get)

                    val nonEmptyRa = AST.ResolvedAttr(posOpt = o.posOpt, resOpt = Some(nonEmptyRI), typedOpt = Some(nonEmptyTyped))

                    Exp.Select(receiverOpt = Some(api_portid), id = AST.Id("nonEmpty", emptyAttr), targs = o.targs, attr = nonEmptyRa)
                  }

                  // (api.portid.nonEmpty && (api.portid.get == expectedValue)
                  val rexp = Exp.Binary(api_portid_nonempty, "&&", be, o.attr, o.attr.posOpt)

                  return org.sireum.hamr.ir.MTransformer.PreResult(F, MSome(rexp))

                } else {
                  reportError(o.fullPosOpt, "Invalid MustSend expression. Too many arguments", reporter)
                  return org.sireum.hamr.ir.MTransformer.PreResult(T, MNone())
                }

              case _ =>
                reportError(o.fullPosOpt, "Invalid MustSend expression. First argument must be an outgoing event port", reporter)
                return org.sireum.hamr.ir.MTransformer.PreResult(T, MNone())
            }

          } else if (o.ident.id.value == uif__NoSend) {
            if (o.args.size == 1) {

              val onlyIdent: Exp.Ident = o.args(0) match {
                case Exp.Select(Some(t: Exp.This), id, _) =>
                  // strip 'this' off that's added by tipe
                  halt("this shouldn't hold anymore")
                case i: Exp.Ident => i
                case _ =>
                  reportError(o.fullPosOpt, "Invalid NoSend expression. Argument must (currently) be the simple name of an outgoing event port", reporter)
                  return org.sireum.hamr.ir.MTransformer.PreResult(T, MNone())
              }

              processIdent(onlyIdent) match {
                case Some(ash@AadlSymbolHolder(aadlFeatureEvent: AadlFeatureEvent)) if aadlFeatureEvent.direction == Direction.Out && aadlFeatureEvent.isInstanceOf[AadlPort] =>
                  val p = aadlFeatureEvent.asInstanceOf[AadlPort]

                  symbols = symbols + ash
                  apiReferences = apiReferences + p

                  // api
                  val api: Exp = Exp.Ident(id = AST.Id(value = apiName, attr = emptyAttr), attr = emptyRAttr)

                  // api.portid
                  val api_portid: Exp = {
                    val tn = AST.Typed.Name(ids = ISZ("org", "sireum", "Option"), rTypeOpt = AST.Typed.noRType, args = ISZ(onlyIdent.typedOpt.get))

                    val ra = AST.ResolvedAttr(posOpt = o.posOpt, resOpt = onlyIdent.resOpt, typedOpt = Some(tn))

                    Exp.Select(receiverOpt = Some(api), id = onlyIdent.id, targs = ISZ(), attr = ra)
                  }

                  // api.portid.isEmpty
                  val api_portid_isEmpty: Exp = {
                    val isEmptyRI = AST.ResolvedInfo.Method(
                      isInObject = F, mode = AST.MethodMode.Method, typeParams = ISZ(),
                      owner = ISZ("org", "sireum", "Option"), id = "isEmpty",
                      paramNames = ISZ(), reads = IS(), writes = ISZ(),
                      tpeOpt = Some(AST.Typed.Fun(purity = AST.Purity.StrictPure, isByName = T, args = ISZ(), ret = AST.Typed.bOpt.get)),
                      defPosOpt = None())

                    val isEmptyTyped = AST.Typed.Method(isInObject = isEmptyRI.isInObject, mode = isEmptyRI.mode, typeParams = isEmptyRI.typeParams,
                      owner = isEmptyRI.owner, name = isEmptyRI.id, paramNames = isEmptyRI.paramNames, tpe = isEmptyRI.tpeOpt.get)

                    val isEmptyRa = AST.ResolvedAttr(posOpt = o.posOpt, resOpt = Some(isEmptyRI), typedOpt = Some(isEmptyTyped))

                    Exp.Select(receiverOpt = Some(api_portid), id = AST.Id("isEmpty", emptyAttr), targs = o.targs, attr = isEmptyRa)
                  }

                  return org.sireum.hamr.ir.MTransformer.PreResult(F, MSome(api_portid_isEmpty))
                case _ =>
                  reportError(o.fullPosOpt, "Invalid NoSend expression. Can only be applied to outgoing event ports", reporter)
                  return org.sireum.hamr.ir.MTransformer.PreResult(T, MNone())
              }
            }
            else {
              reportError(o.fullPosOpt, "Invalid NoSend expression. Requires an outgoing event port", reporter)
              return org.sireum.hamr.ir.MTransformer.PreResult(T, MNone())
            }
          } else if (o.ident.id.value == uif__HasEvent) {
            if (o.args.size == 1) {

              val onlyIdent: Exp.Ident = o.args(0) match {
                case Exp.Select(Some(t: Exp.This), id, _) =>
                  // strip 'this' off that's added by tipe
                  halt("This shouldn't hold anymore")
                case i: Exp.Ident => i
                case _ =>
                  reportError(o.fullPosOpt, "Invalid HasEvent expression. Argument must (currently) be the simple name of an incoming event port", reporter)
                  return org.sireum.hamr.ir.MTransformer.PreResult(T, MNone())
              }

              processIdent(onlyIdent) match {
                case Some(ash@AadlSymbolHolder(aadlFeatureEvent: AadlFeatureEvent)) if aadlFeatureEvent.isInstanceOf[AadlPort] =>
                  val p = aadlFeatureEvent.asInstanceOf[AadlPort]

                  symbols = symbols + ash
                  apiReferences = apiReferences + p

                  // api
                  val api: Exp = Exp.Ident(id = AST.Id(value = apiName, attr = emptyAttr), attr = emptyRAttr)

                  // api.portid
                  val api_portid: Exp = {
                    val tn = AST.Typed.Name(ids = ISZ("org", "sireum", "Option"), rTypeOpt = AST.Typed.noRType, args = ISZ(onlyIdent.typedOpt.get))

                    val ra = AST.ResolvedAttr(posOpt = o.posOpt, resOpt = onlyIdent.resOpt, typedOpt = Some(tn))

                    Exp.Select(receiverOpt = Some(api), id = onlyIdent.id, targs = ISZ(), attr = ra)
                  }

                  // api.portid.nonEmpty
                  val api_portid_nonEmpty: Exp = {
                    val nonEmptyRI = AST.ResolvedInfo.Method(
                      isInObject = F, mode = AST.MethodMode.Method, typeParams = ISZ(),
                      owner = ISZ("org", "sireum", "Option"), id = "nonEmpty",
                      paramNames = ISZ(), reads = IS(), writes = ISZ(),
                      tpeOpt = Some(AST.Typed.Fun(purity = AST.Purity.StrictPure, isByName = T, args = ISZ(), ret = AST.Typed.bOpt.get)),
                      defPosOpt = None())

                    val nonEmptyTyped = AST.Typed.Method(isInObject = nonEmptyRI.isInObject, mode = nonEmptyRI.mode, typeParams = nonEmptyRI.typeParams,
                      owner = nonEmptyRI.owner, name = nonEmptyRI.id, paramNames = nonEmptyRI.paramNames, tpe = nonEmptyRI.tpeOpt.get)

                    val nonEmptyRa = AST.ResolvedAttr(posOpt = o.posOpt, resOpt = Some(nonEmptyRI), typedOpt = Some(nonEmptyTyped))

                    Exp.Select(receiverOpt = Some(api_portid), id = AST.Id("nonEmpty", emptyAttr), targs = o.targs, attr = nonEmptyRa)
                  }

                  return org.sireum.hamr.ir.MTransformer.PreResult(F, MSome(api_portid_nonEmpty))
                case _ =>
                  reportError(o.fullPosOpt, "Invalid HasEvent expression. Can only be applied to incoming event ports", reporter)
                  return org.sireum.hamr.ir.MTransformer.PreResult(T, MNone())
              }
            }
            else {
              reportError(o.fullPosOpt, "Invalid HasEvent expression. Requires an incoming event port", reporter)
              return org.sireum.hamr.ir.MTransformer.PreResult(T, MNone())
            }
          } else {
            halt(s"Infeasible uif: ${o.ident.id.value}")
          }
        }
      } // end receiverOpt isEmpty
      else {
        // receiverOpt is nonEmpty: the ident is a member of the receiver (e.g. the field vals in
        // r.vals(0)), never a port or state variable, even when one has its name; rewrite only the
        // receiver and the arguments
        // (changes are tracked from the transformer's results: Exp equality ignores the receiver of
        // an object member's invocation, e.g. api. or a GUMBO function's qualification)
        var newReceiver: Option[Exp] = o.receiverOpt
        var newArgs = ISZ[Exp]()
        var changed = F
        transform_langastExp(o.receiverOpt.get) match {
          case MSome(e) =>
            newReceiver = Some(e)
            changed = T
          case _ =>
        }
        for (a <- o.args) {
          transform_langastExp(a) match {
            case MSome(e) =>
              newArgs = newArgs :+ e
              changed = T
            case _ => newArgs = newArgs :+ a
          }
        }
        if (changed) {
          return org.sireum.hamr.ir.MTransformer.PreResult(F, MSome(o(receiverOpt = newReceiver, args = newArgs)))
        }
        return org.sireum.hamr.ir.MTransformer.PreResult(F, MNone())
      }
    }

    override def pre_langastExpSelect(o: Exp.Select): org.sireum.hamr.ir.MTransformer.PreResult[Exp] = {
      o.receiverOpt match {
        case Some(i_receiverOpt: Exp.This) =>
          lookup(o.id.value, ISZ(), o.resOpt, o.fullPosOpt) match {
            case Some(s) => symbols = symbols + s
            case _ =>
          }
          // strip 'this' off that's added by tipe
          val ident = Exp.Ident(o.id, o.attr)
          return org.sireum.hamr.ir.MTransformer.PreResult(F, MSome(ident))

        case Some(i_receiverOpt @ Exp.Ident(i_receiverOpt_id)) if (rewriteApiCalls) =>
          processIdent(i_receiverOpt) match {
            case Some(s) =>
              symbols = symbols + s

              s match {
                case AadlSymbolHolder(p: AadlPort) =>
                  apiReferences = apiReferences + p

                  val emptyAttr = AST.Attr(posOpt = o.fullPosOpt)
                  val emptyRAttr = AST.ResolvedAttr(posOpt = o.fullPosOpt, resOpt = None(), typedOpt = None())

                  val sel: Exp =
                    if (p.isInstanceOf[AadlEventDataPort]) {

                      // api
                      val api: Exp = Exp.Ident(id = AST.Id(value = apiName, attr = emptyAttr), attr = emptyRAttr)

                      // api.portid
                      val api_portid: Exp = {
                        val tn = AST.Typed.Name(ids = ISZ("org", "sireum", "Option"), rTypeOpt = AST.Typed.noRType, args = ISZ(i_receiverOpt.typedOpt.get))

                        val ra = AST.ResolvedAttr(posOpt = o.posOpt, resOpt = i_receiverOpt.resOpt, typedOpt = Some(tn))

                        Exp.Select(receiverOpt = Some(api), id = i_receiverOpt_id, targs = ISZ(), attr = ra)
                      }

                      // api.portid.get
                      val api_portid_get: AST.Exp = {
                        val getRI = AST.ResolvedInfo.Method(
                          isInObject = F, mode = AST.MethodMode.Method, typeParams = ISZ(),
                          owner = ISZ("org", "sireum", "Option"), id = "get",
                          paramNames = ISZ(), reads = IS(), writes = ISZ(),
                          tpeOpt = Some(AST.Typed.Fun(purity = AST.Purity.StrictPure, isByName = T, args = ISZ(), ret = i_receiverOpt.attr.typedOpt.get)),
                          defPosOpt = None())

                        val getTyped = AST.Typed.Method(isInObject = getRI.isInObject, mode = getRI.mode, typeParams = getRI.typeParams,
                          owner = getRI.owner, name = getRI.id, paramNames = getRI.paramNames, tpe = getRI.tpeOpt.get)

                        val getRa = AST.ResolvedAttr(posOpt = o.posOpt, resOpt = Some(getRI), typedOpt = Some(getTyped))

                        Exp.Select(receiverOpt = Some(api_portid), id = AST.Id("get", emptyAttr), targs = o.targs, attr = getRa)
                      }

                      // api.portid.get.fieldName
                      Exp.Select(receiverOpt = Some(api_portid_get), id = o.id, targs = o.targs, attr = o.attr)
                    } else {
                      // DataPort

                      // api
                      val api: Exp = Exp.Ident(id = AST.Id(value = apiName, attr = emptyAttr), attr = emptyRAttr)

                      // api.portid
                      val api_portid = Exp.Select(
                        receiverOpt = Some(api),
                        id = i_receiverOpt_id,
                        attr = i_receiverOpt.attr,
                        targs = o.targs)

                      // api.portid.fieldName
                      Exp.Select(receiverOpt = Some(api_portid), id = o.id, targs = o.targs, attr = o.attr)
                    }

                  // don't visit sub children
                  return org.sireum.hamr.ir.MTransformer.PreResult(F, MSome(sel))

                case _ =>
              }
            case _ =>
          }
        case _ =>

      }

      return org.sireum.hamr.ir.MTransformer.PreResult(T, MNone())
    }

    override def post_langastExpInvoke(o: Exp.Invoke): MOption[Exp] = {
      val emptyAttr = AST.Attr(posOpt = o.fullPosOpt)
      val emptyRAttr = AST.ResolvedAttr(posOpt = o.fullPosOpt, resOpt = None(), typedOpt = None())

      val receiverOpt: Option[Exp] = {
        o.attr.resOpt.get match {
          case rim: ResolvedInfo.Method if (rim.mode == AST.MethodMode.Constructor) =>
            // datatype constructor, no rewrites needed
            return MNone()
          case rim: ResolvedInfo.Method if rim.mode == AST.MethodMode.Select && rim.owner == ISZ("org", "sireum") && rim.id == "IS" =>
            // array indexing so no rewrites needed
            return MNone()
          case _ =>
            o.receiverOpt match {
              case s @ Some(_) =>
                s

              case _ if indexingTypeFingerprints.contains(o.ident.id.value) =>
                // rewritten indexing into an array
                return MNone()

              case _ =>
                // receiver is empty so must be a call to a subclause gumbo function so
                // use the fully qualified name of the generated Slang function

                val owner: ISZ[String] = {
                  o.attr.resOpt match {
                    case Some(ri: ResolvedInfo.Method) => ri.owner
                    case _ =>
                      reportError(o.fullPosOpt, s"Couldn't resolve owner of ${o}", reporter)
                      ISZ("<INVALID>")
                  }
                }
                val components: ISZ[AadlComponent] = symbolTable.classifierMap.get(owner).get
                if (components.size > 1) {
                  reportError(None(), s"There are multiple instances of ${owner}, currently only handling single instances", reporter)
                  None()
                } else if (components.isEmpty) {
                  reportError(None(), s"Couldn't find any instances of ${owner}", reporter)
                  None()
                } else {
                  val component = components(0)
                  val objectName = NameUtil.getAirNameProvider(component.component, "").componentSingletonType

                  Some(Exp.Select(
                    //rreceiverOpt = Some(Exp.Ident(id = AST.Id(owner(0), emptyAttr), attr = emptyRAttr)),
                    receiverOpt = None(),
                    id = AST.Id(value = objectName, attr = AST.Attr(None())),
                    targs = ISZ(),
                    attr = emptyRAttr))
                }
            }
        }
      }
      return MSome(o(receiverOpt = receiverOpt))
    }

    override def post_langastExpInput(o: Exp.Input): MOption[Exp] = {
      o.exp match {
        case o: Exp.Ident =>
          processIdent(o) match {
            case Some(GclSymbolHolder(g: GclStateVar)) =>
            case _ =>
              reportError(o.fullPosOpt, s"Only state vars can be used in In expressions", reporter)
          }
        case inner: Exp.Input =>
          // In a compute assume a bare state variable already denotes its pre-state, so
          // post_langastExpIdent has wrapped the author's `x` in In; In(x) was written where
          // x alone means the same. Name what was written, not the rewritten In(In(x)).
          val name: String = inner.exp match {
            case id: Exp.Ident => id.id.value
            case e => e.prettyST.render
          }
          reportError(o.fullPosOpt, s"In($name) is not needed here: in an assume clause a state variable already denotes its pre-state value, so write '$name'", reporter)
        case _ =>
          reportError(o.fullPosOpt, s"Currently only allowing the simple name of state vars to be used in In expressions: $o", reporter)
      }

      return MNone()
    }

    // TODO: why isn't this a pre order call?
    override def post_langastExpIdent(o: Exp.Ident): MOption[Exp] = {
      // A composition port alias for an event/event-data port resolves to a
      // payload-typed var, hiding the Option; a value reference unwraps it:
      // `alias` -> `alias.get` (and `alias.field` becomes `alias.get.field`). The
      // alias inside HasEvent/NoSend/MustSend(alias) is handled in pre (no descent),
      // so it is not wrapped here; nor is a quantified variable spelled like an
      // alias (isOptionalAlias).
      if (isOptionalAlias(o)) {
        val emptyAttr = AST.Attr(posOpt = o.fullPosOpt)
        val getRI = AST.ResolvedInfo.Method(
          isInObject = F, mode = AST.MethodMode.Method, typeParams = ISZ(),
          owner = ISZ("org", "sireum", "Option"), id = "get",
          paramNames = ISZ(), reads = IS(), writes = ISZ(),
          tpeOpt = Some(AST.Typed.Fun(purity = AST.Purity.StrictPure, isByName = T, args = ISZ(), ret = o.typedOpt.get)),
          defPosOpt = None())
        val getTyped = AST.Typed.Method(isInObject = getRI.isInObject, mode = getRI.mode, typeParams = getRI.typeParams,
          owner = getRI.owner, name = getRI.id, paramNames = getRI.paramNames, tpe = getRI.tpeOpt.get)
        val getRa = AST.ResolvedAttr(posOpt = o.posOpt, resOpt = Some(getRI), typedOpt = Some(getTyped))
        return MSome(Exp.Select(receiverOpt = Some(o), id = AST.Id("get", emptyAttr), targs = ISZ(), attr = getRa))
      }
      processIdent(o) match {
        case Some(s) =>
          symbols = symbols + s

          s match {
            case AadlSymbolHolder(p: AadlPort) if rewriteApiCalls =>
              apiReferences = apiReferences + p

              val emptyAttr = AST.Attr(posOpt = o.fullPosOpt)
              val emptyRAttr = AST.ResolvedAttr(posOpt = o.fullPosOpt, resOpt = None(), typedOpt = None())

              // api
              val api: Exp = Exp.Ident(id = AST.Id(value = apiName, attr = emptyAttr), attr = emptyRAttr)

              // api.portId
              val api_portId: Exp = {
                val tn = AST.Typed.Name(ids = ISZ("org", "sireum", "Option"), rTypeOpt = AST.Typed.noRType, args = ISZ(o.typedOpt.get))

                val ra = AST.ResolvedAttr(posOpt = o.posOpt, resOpt = o.resOpt, typedOpt = Some(tn))

                Exp.Select(receiverOpt = Some(api), id = o.id, targs = ISZ(), attr = ra)
              }

              val api_portId_get: Exp = {
                if (addGetToApiCalls && p.isInstanceOf[AadlEventDataPort]) {
                  // api.portId.get
                  val getRI = AST.ResolvedInfo.Method(
                    isInObject = F, mode = AST.MethodMode.Method, typeParams = ISZ(),
                    owner = ISZ("org", "sireum", "Option"), id = "get",
                    paramNames = ISZ(), reads = IS(), writes = ISZ(),
                    tpeOpt = Some(AST.Typed.Fun(purity = AST.Purity.StrictPure, isByName = T, args = ISZ(), ret = o.attr.typedOpt.get)),
                    defPosOpt = None())

                  val getTyped = AST.Typed.Method(isInObject = getRI.isInObject, mode = getRI.mode, typeParams = getRI.typeParams,
                    owner = getRI.owner, name = getRI.id, paramNames = getRI.paramNames, tpe = getRI.tpeOpt.get)

                  val getRa = AST.ResolvedAttr(posOpt = o.posOpt, resOpt = Some(getRI), typedOpt = Some(getTyped))

                  Exp.Select(receiverOpt = Some(api_portId), id = AST.Id("get", emptyAttr), targs = o.targs, attr = getRa)
                } else {
                  api_portId
                }
              }

              return MSome(api_portId_get)

            case GclSymbolHolder(_: GclStateVar) if isContextGeneralAssumeClause =>
              // In(s)
              assert(o.typedOpt.nonEmpty, o.string)
              return MSome(Exp.Input(o, AST.Attr(o.fullPosOpt)))
            case _ =>
          }

        case _ =>
      }
      return MNone()
    }
  }

  def collectSymbols(exp: Exp,
                     mode: RewriteMode.Type,
                     context: AadlComponent,
                     isContextGeneralAssumeClause: B,
                     indexingTypeFingerprints: Map[String, TypeIdPath],
                     stateVars: ISZ[GclStateVar],
                     methods: Map[ISZ[String], GclMethod],
                     symbolTable: SymbolTable,
                     reporter: Reporter): (MOption[Exp], ISZ[SymbolHolder], ISZ[AadlPort]) = {
    return collectSymbolsH(exp, mode, context, isContextGeneralAssumeClause, F, indexingTypeFingerprints,
      stateVars, methods, symbolTable, Set.empty, Map.empty, reporter)
  }

  def collectSymbolsH(exp: Exp,
                      mode: RewriteMode.Type,
                      context: AadlComponent,
                      isContextGeneralAssumeClause: B,
                      isIntegrationContext: B,
                      indexingTypeFingerprints: Map[String, TypeIdPath],
                      stateVars: ISZ[GclStateVar],
                      methods: Map[ISZ[String], GclMethod],
                      symbolTable: SymbolTable,
                      optionalCompositionAliases: Set[String],
                      outgoingCompositionAliasPorts: Map[String, AadlPort],
                      reporter: Reporter): (MOption[Exp], ISZ[SymbolHolder], ISZ[AadlPort]) = {
    if (reporter.hasError) {
      // already in an inconsistent state
      return (MNone(), ISZ(), ISZ())
    } else {
      val sf = SymbolFinder(mode, context, isContextGeneralAssumeClause, isIntegrationContext,
        indexingTypeFingerprints, stateVars, methods, symbolTable, optionalCompositionAliases,
        outgoingCompositionAliasPorts)
      val rexp = sf.transform_langastExp(exp)
      reporter.reports(sf.reporter.messages)
      return (rexp, sf.symbols.elements, sf.apiReferences.elements)
    }
  }

  def getAadlType(s: String, aadlTypes: AadlTypes, posOpt: Option[Position], reporter: Reporter): AadlType = {
    aadlTypes.typeMap.get(s) match {
      case Some(t) => return t
      case _ =>
        reportError(posOpt, s"$s did not resolve to an AADL type", reporter)
        return TypeUtil.EmptyType
    }
  }

  def getActualSlangTypedName(typeName: ISZ[String], typeHierarchy: TypeHierarchy): AST.Typed.Name = {
    typeHierarchy.typeMap.get(typeName) match {
      case Some(ta: TypeInfo.TypeAlias) =>
        return ta.ast.tipe.typedOpt.get.asInstanceOf[AST.Typed.Name]
      case _ => return AST.Typed.Name(ids = typeName, rTypeOpt = AST.Typed.noRType, args = ISZ())
    }
  }
}

import org.sireum.hamr.codegen.common.resolvers.GclResolver._

@record class GclResolver() extends AnnexVisitor {

  var apiReferences: Set[AadlPort] = Set.empty
  var computeHandlerPortMap: Map[AST.Exp, AadlPort] = Map.empty
  var integrationMap: Map[AadlPort, GclSpec] = Map.empty

  var globalTypeMap: TypeMap = HashSMap.empty
  var globalNameMap: NameMap = HashSMap.empty
  var resolvedBodyMethods: HashSMap[ISZ[String], Info.Method] = HashSMap.empty
  var builtTypeInfo: B = F

  var arrayIndexInterpolateImports: ISZ[AST.Stmt.Import] = ISZ()
  var indexingTypeFingerprints: Map[String, TypeIdPath] = Map.empty
  var slangTypeToAadlType: Map[AST.Typed, TypeIdPath] = Map.empty
  // the ROOT system's component aliases, by name: each one's instance path. Put in the store
  // (putResolvedComponentAliasMap) for the Microkit system proofs, observers and linter, which handle the
  // root system's compositions only (VCGenerator.getCompositions). Another system's component aliases live in
  // its own namespace and only resolve its port and state-variable alias paths (buildInfoObjectForSystem;
  // plan step 31)
  var resolvedComponentAliasMap: Map[String, IdPath] = Map.empty

  // by system classifier: the composition port-alias names whose backing port is an event/event-data
  // port (optional payload). Populated while declaring the alias scope (which resolves the port),
  // consumed when resolving the system's composition property bindings so that a bare payload
  // reference `alias.field` is rewritten to `alias.get.field`. By system, since two systems may give one
  // alias name an event port and a data port (plan step 31)
  var optionalCompositionAliases: Map[ISZ[String], Set[String]] = Map.empty

  // by system classifier: the subset of the system's optional aliases whose backing port is OUTGOING,
  // with that port: NoSend/MustSend(alias) in a composition property read the channel the port sends
  // on (see SymbolFinder.pre_langastExpInvoke)
  var outgoingCompositionAliasPorts: Map[ISZ[String], Map[String, AadlPort]] = Map.empty

  // by system classifier: each composition alias's AADL type (a data or event-data port alias: the port's
  // payload type; a state-variable alias: the variable's type). Aliases live in their system's namespace, so
  // two systems may give one alias name different types. Filled while declaring the aliases; read by
  // visitPropertyBinding, whose ArrayIndexRewriter needs a name's type to rewrite its conversions and indices
  // (plan step 30)
  var compositionAliasTypes: Map[ISZ[String], Map[String, AadlType]] = Map.empty

  def reset: B = {
    apiReferences = Set.empty
    computeHandlerPortMap = Map.empty
    integrationMap = Map.empty
    globalTypeMap = HashSMap.empty[QName, TypeInfo] ++ GclResolver.libraryReporter.typeMap.entries
    globalNameMap = HashSMap.empty[QName, Info] ++ GclResolver.libraryReporter.nameMap.entries
    resolvedBodyMethods = HashSMap.empty
    builtTypeInfo = F
    arrayIndexInterpolateImports = ISZ()
    indexingTypeFingerprints = Map.empty
    slangTypeToAadlType = Map.empty
    resolvedComponentAliasMap = Map.empty
    optionalCompositionAliases = Map.empty
    outgoingCompositionAliasPorts = Map.empty
    compositionAliasTypes = Map.empty

    return T
  }

  def fetchPort(name: Name, context: AadlComponent): Option[AadlPort] = {
    val n = CommonUtil.getName(name)
    for (p <- context.getPorts() if p.identifier == n) {
      return Some(p)
    }
    return None()
  }

  def isPort(name: Name, context: AadlComponent): B = {
    return !fetchPort(name, context).isEmpty
  }

  @pure def toKey(e: AST.Exp): SymTableKey = {
    //assert(e.fullPosOpt.nonEmpty, e.string)
    return SymTableKey(e, e.fullPosOpt)
  }

  def visitSlangExp(exp: AST.Exp,
                    context: ISZ[String],
                    mode: TypeChecker.ModeContext.Type,
                    scope: Scope.Local, typeHierarchy: TypeHierarchy, reporter: Reporter): Option[(AST.Exp, Option[AST.Typed])] = {

    // every GUMBO expression is type checked here (thread clauses, functions, invariants,
    // composition properties): MaySend is rejected first, as its type error would be opaque
    val maySend = MaySendScan()
    maySend.transform_langastExp(exp)
    for (p <- maySend.positions) {
      reportError(p, "MaySend(p) is not supported: say what the port must do with MustSend(p), MustSend(p, v) or NoSend(p)", reporter)
    }
    if (maySend.positions.nonEmpty) {
      return Some((exp, None()))
    }

    val typeChecker: TypeChecker = TypeChecker(typeHierarchy, context, F, mode, F)

    val typeChecked = typeChecker.checkExp(None(), scope, exp, reporter)

    if (typeChecked._2.isEmpty) {
      // show the GUMBO predicates, not the uif__ functions they are resolved to
      var shown: String = ops.StringOps(exp.prettyST.render).replaceAllLiterally(s"$uif__MustSendWithExpectedValue(", "MustSend(")
      shown = ops.StringOps(shown).replaceAllLiterally("uif__", "")
      // MustSend(p, v) fails to type check, with a unification error that does not say why,
      // when p is an event port (its payload is art.Empty) or v does not have p's payload type
      val scan = GclResolver.MustSendValueScan()
      scan.transform_langastExp(exp)
      val hint: String =
        if (scan.ports.isEmpty) ""
        else s". MustSend(${scan.ports(0)}, v) compares the value sent on ${scan.ports(0)}: if ${scan.ports(0)} is an event port, which carries no value, write MustSend(${scan.ports(0)}); otherwise v must have ${scan.ports(0)}'s payload type"
      reportError(exp.posOpt, s"Could not resolve expression's type: $shown$hint", reporter)
    }

    return Some(typeChecked)
  }

  /** exp as the type checker needs it (ArrayIndexRewriter): every index of a bounded array wrapped in the
    * array's index helper, and every conversion of a typed operand (`x.toS64`) written as
    * `conversions.<From>.toS64(x)`. Every model needs it, with or without bounded arrays: Slang's Z and machine
    * integers have no widening or narrowing members (no `toS16` on S8, no `toS32` on Z; only `toZ` is native), so
    * such a conversion fails unless it is rewritten (plan step 29).
    *
    * The rewriter learns a name's AADL type from component's ports, stateVars, params, quantified variables,
    * specFuns' results and aliasTypes: a composition property's aliases (their system's entry of
    * compositionAliasTypes, plan step 30); every other caller passes an empty map. */
  def rewriteIndicesAndConversions(exp: Exp,
                                   component: Option[AadlComponent],
                                   params: ISZ[AST.Param],
                                   stateVars: ISZ[GclStateVar],
                                   aliasTypes: Map[String, AadlType],
                                   specFuns: Map[ISZ[String], GclMethod],
                                   symbolTable: SymbolTable,
                                   aadlTypes: AadlTypes,
                                   scope: Scope.Local,
                                   typeHierarchy: TypeHierarchy,
                                   reporter: Reporter): Exp = {
    val rewriter = ArrayIndexRewriter(context = component, params = params, stateVars = stateVars, aliasTypes = aliasTypes,
      specFuncs = specFuns, scope = scope, typeHierarchy = typeHierarchy, symbolTable = symbolTable, aadlTypes = aadlTypes)
    val r = rewriter.transform_langastExp(exp)
    // the rewriter can visit a subexpression twice (e.g. a Select's receiver), so report each of its
    // messages once
    var seen = ISZ[Message]()
    for (m <- rewriter.reporter.messages if !ops.ISZOps(seen).contains(m)) {
      seen = seen :+ m
    }
    reporter.reports(seen)
    return if (r.nonEmpty) r.get else exp
  }

  def typeCheckBoolExp(exp: Exp,
                       context: ISZ[String],
                       mode: TypeChecker.ModeContext.Type,
                       component: Option[AadlComponent],
                       params: ISZ[AST.Param],
                       stateVars: ISZ[GclStateVar],
                       specFuns: Map[ISZ[String], GclMethod],
                       symbolTable: SymbolTable, aadlTypes: AadlTypes,
                       scope: Scope.Local,
                       typeHierarchy: TypeHierarchy,
                       reporter: Reporter): Exp = {
    return typeCheckExp(
      exp,
      AST.Typed.Name(ids = ISZ("org", "sireum", "B"), rTypeOpt = AST.Typed.noRType, args = ISZ()),
      context,
      mode, component, params, stateVars, specFuns, symbolTable, aadlTypes, scope, typeHierarchy, reporter)
  }

  def typeCheckExp(exp: Exp,
                   expectedType: AST.Typed.Name,
                   context: ISZ[String],
                   mode: TypeChecker.ModeContext.Type,
                   component: Option[AadlComponent],
                   params: ISZ[AST.Param],
                   stateVars: ISZ[GclStateVar],
                   specFuns: Map[ISZ[String], GclMethod],
                   symbolTable: SymbolTable,
                   aadlTypes: AadlTypes,
                   scope: Scope.Local,
                   typeHierarchy: TypeHierarchy,
                   reporter: Reporter): Exp = {
    val _exp: AST.Exp = rewriteIndicesAndConversions(exp = exp, component = component, params = params,
      stateVars = stateVars, aliasTypes = Map.empty, specFuns = specFuns, symbolTable = symbolTable, aadlTypes = aadlTypes,
      scope = scope, typeHierarchy = typeHierarchy, reporter = reporter)

    if (reporter.hasError) {
      return exp
    }

    val rexp: AST.Exp = visitSlangExp(_exp, context, mode, scope, typeHierarchy, reporter) match {
      case Some((rexp, roptType)) =>
        roptType match {
          case Some(t: AST.Typed.Name) if t == expectedType =>
            (_exp, expectedType.ids) match {
              case (i: AST.Exp.Ident, ISZ("org", "sireum", "B")) if i.id.value == "T" || i.id.value == "F" =>
                // sysml toolchain may emit these, which type check correctly.  However, downstream tools
                // likely expect LitB's
                AST.Exp.LitB(i.id.value == "T", i.id.attr)
              case _ =>
                rexp
            }
          case Some(x) =>
            reportError(_exp.fullPosOpt, st"Expecting ${(expectedType, ".")} but found $x".render, reporter)
            _exp
          case _ =>
            assert(reporter.hasError, "Expression is untyped so Tipe should have reported errors already") // sanity check
            _exp
        }
      case _ =>
        reportError(_exp.fullPosOpt, "Unexpected: type checking returned none", reporter)
        _exp
    }
    return rexp
  }

  def visitGclMethod(context: ISZ[String],
                     component: Option[AadlComponent],
                     gclMethod: GclMethod,
                     specMethods: Map[ISZ[String], GclMethod],
                     typeHierarchy: TypeHierarchy,
                     scope: Scope,
                     symbolTable: SymbolTable,
                     aadlTypes: AadlTypes,
                     reporter: Reporter): Option[GclMethod] = {

    val fqn = context :+ gclMethod.sig.id.value

    gclMethod match {
      case g: GclSpecMethod =>
        return Some(g)
      case g: GclBodyMethod => {

        var rMethod: AST.Stmt.Method =
          resolvedBodyMethods.get(fqn) match {
            case Some(resolvedMethod) =>
              g.method(sig = resolvedMethod.ast.sig, attr = resolvedMethod.ast.attr)
            case _ =>
              reportError(gclMethod.posOpt, st"Could not resolve method '${(fqn, "::")}'".render, reporter)
              return None()
          }

        val (ok, methodScope) = TypeChecker.methodScope(typeHierarchy, context, scope, rMethod.sig, reporter)
        if (ok) {

          // the contract's and the body's indices of bounded arrays (array(0) -> array(I(0))) and conversions
          // (x.toS64 -> conversions.S32.toS64(x)) are rewritten by typeCheckExp (rewriteIndicesAndConversions)

          @pure def tce(e: Exp, mode: TypeChecker.ModeContext.Type): Exp = {
            val ret = typeCheckBoolExp(
              exp = e,
              context = context,
              mode = mode,
              component = component,
              params = rMethod.sig.params,
              stateVars = ISZ(), specFuns = specMethods,
              scope = methodScope, typeHierarchy = typeHierarchy,
              symbolTable = symbolTable, aadlTypes = aadlTypes, reporter = reporter)
            return ret
          }

          var mc = g.method.mcontract.asInstanceOf[Simple]

          val readsClause = mc.readsClause(refs = for (r <- mc.reads) yield tce(r.asExp, TypeChecker.ModeContext.Spec).asInstanceOf[Exp.Ident])
          val requiresClause = mc.requiresClause(claims = for (r <- mc.requires) yield tce(r, TypeChecker.ModeContext.Spec))
          val modifiesClause = mc.modifiesClause(refs = for (m <- mc.modifies) yield tce(m.asExp, TypeChecker.ModeContext.Spec).asInstanceOf[AST.Exp.Ident])
          val ensuresClause = mc.ensuresClause(claims = for (e <- mc.ensures) yield tce(e, TypeChecker.ModeContext.SpecPost))

          mc = mc(
            readsClause = readsClause,
            requiresClause = requiresClause,
            modifiesClause = modifiesClause,
            ensuresClause = ensuresClause)

          val body: Option[AST.Body] = (g.method.bodyOpt) match {
            case Some(body@AST.Body(ISZ(ret @ AST.Stmt.Return(Some(exp), _)))) =>
              val retType: ISZ[String] = for (id <- g.method.sig.returnType.asInstanceOf[AST.Type.Named].name.ids) yield id.value
              val retAadlType = aadlTypes.getTypeByPath(retType)
              val retSlangTypeName = GclResolverUtil.getSlangName(retAadlType, reporter)

              val rexp = typeCheckExp(exp = exp,
                expectedType = GclResolver.getActualSlangTypedName(retSlangTypeName, typeHierarchy),
                context = context,
                mode = TypeChecker.ModeContext.Spec,
                component = component,
                params = rMethod.sig.params,
                stateVars = ISZ(), specFuns = specMethods,
                scope = methodScope, typeHierarchy = typeHierarchy,
                symbolTable = symbolTable, aadlTypes = aadlTypes, reporter = reporter)

              Some(body(stmts=ISZ(ret(expOpt=Some(rexp)))))
            case _ =>
              reportError(g.method.posOpt, "Unexpected: method does not have a body", reporter)
              None()
          }

          rMethod = rMethod(bodyOpt = body, mcontract = mc)

          // now do a full tipe check one the method using the rewritten expressions (will recheck the expressions)

          rMethod = if (rMethod.hasContract) TypeChecker.checkMethodContractSequent(
            // don't use methodScope here
            F, typeHierarchy, ISZ(rMethod.sig.id.value), scope, F, rMethod, reporter)
          else rMethod

          val tc = TypeChecker(typeHierarchy, fqn, F, TypeChecker.ModeContext.Spec, F)
          val resolvedMethod: AST.Stmt.Method = tc.checkMethod(scope, rMethod(bodyOpt = body, mcontract = mc), reporter)

          // update the GclMethod, except keep the original param and return type typing
          // since tipe will replace type aliases with their actual type
          // (e.g. changes Base_Types.Boolean to B).
          val resolvedGclMethod = g(method = resolvedMethod(
            sig = resolvedMethod.sig(
              params = g.method.sig.params,
              returnType = g.method.sig.returnType)))

          // update the global name map with the resolved method info
          val methodQualifiedName = context :+ resolvedMethod.sig.id.value
          assert (globalNameMap.contains(methodQualifiedName), s"Global name map did not contain $methodQualifiedName")
          replaceName(methodQualifiedName, Info.Method(
            owner = context,
            isInObject = T,
            scope = scope,
            hasBody = resolvedMethod.bodyOpt.nonEmpty,
            ast = resolvedMethod))

          return Some(resolvedGclMethod)
        } else {
          assert(reporter.hasError)
          return None()
        }
      }
    }
  }

  def processGclLib(context: ISZ[String],
                    gclLib: GclLib,
                    symbolTable: SymbolTable,
                    aadlTypes: AadlTypes,
                    typeHierarchy: TypeHierarchy,
                    scope: Scope,
                    reporter: Reporter): Option[(GclLib, GclSymbolTable)] = {

    var resolvedGclMethods: ISZ[GclMethod] = ISZ()

    for (gclMethod <- gclLib.methods) {
      visitGclMethod(context, None(), gclMethod, Map.empty, typeHierarchy, scope, symbolTable, aadlTypes, reporter) match {
        case Some(resolvedGclMethod) =>
          resolvedGclMethods = resolvedGclMethods :+ resolvedGclMethod
        case _ =>
      }
    }

    if (reporter.hasError) {
      return None()
    } else {
      return Some((
        gclLib(methods = resolvedGclMethods),
        GclSymbolTable(
          slangTypeHierarchy = typeHierarchy(
            nameMap = globalNameMap,
            typeMap = globalTypeMap),
          apiReferences = ISZ(),
          integrationMap = Map.empty,
          computeHandlerPortMap = Map.empty)))
    }
  }

  def processGclSubclause(component: AadlComponent,
                          subclause: GclSubclause,
                          libInfos: ISZ[GclAnnexLibInfo],
                          symbolTable: SymbolTable,
                          aadlTypes: AadlTypes,
                          typeHierarchy: TypeHierarchy,
                          scope: Scope.Local,
                          reporter: Reporter): Option[(GclSubclause, GclSymbolTable)] = {

    val componentPos = component.component.identifier.pos

    val context = component.classifier

    var libMethods: Map[ISZ[String], GclMethod] = Map.empty
    for (lib <- libInfos) {
      libMethods = libMethods ++ (for (m <- lib.annex.methods) yield (lib.name :+ m.sig.id.value) ~> m)
    }

    def visitInvariant(i: GclInvariant): Option[GclInvariant] = {
      // a datatype's fields may be bounded arrays, whose indices need the index helpers too, and its
      // conversions need rewriting as everywhere else
      val rewriting = Reporter.create
      val iexp = rewriteIndicesAndConversions(exp = i.exp, component = Some(component), params = ISZ(), stateVars = ISZ(),
        aliasTypes = Map.empty, specFuns = libMethods, symbolTable = symbolTable, aadlTypes = aadlTypes, scope = scope, typeHierarchy = typeHierarchy,
        reporter = rewriting)
      reporter.reports(rewriting.messages)
      if (rewriting.hasError) {
        return None()
      }
      visitSlangExp(exp = iexp, context = context, scope = scope, mode = TypeChecker.ModeContext.Spec, typeHierarchy = typeHierarchy, reporter = reporter) match {
        case Some((rexp, roptType)) =>
          roptType match {
            case Some(AST.Typed.Name(ISZ("org", "sireum", "B"), _, _)) =>
              val (rexp2, _, _) = GclResolver.collectSymbols(rexp, RewriteMode.Normal, component, F, indexingTypeFingerprints,
                ISZ(), libMethods, symbolTable, reporter)
              val resolvedExp: AST.Exp =
                if (rexp2.isEmpty) rexp
                else rexp2.get

              return Some(i(exp = resolvedExp))

            case Some(x) => reportError(i.exp.fullPosOpt, s"Expecting B but found ${x}", reporter)
            case _ => assert(reporter.hasError, "Invariant expression is untyped so Tipe should have reported errors already")
          }
        case _ => reportError(i.exp.fullPosOpt, "Unexpected: type checking returned none", reporter)
      }
      return None()
    }

    // Mirrors the OSATE-side GumboValidator spec-section placement checks
    // (checkSpecSectionForDataComponent / ...ForThreadComponent /
    // ...ForSystemImplementation) so the SysMLv2 pipeline -- which bypasses the
    // Xtext validator -- reports the same errors. Data components additionally
    // forbid state/functions/initialize/integration/compute and require a
    // datatype invariant; those are enforced during ADT construction, so here a
    // data component only adds the composition restriction.
    def validateSpecSectionPlacement(s: GclSubclause): Unit = {
      component match {
        case _: AadlData =>
          if (s.compositions.nonEmpty) {
            reportError(componentPos, "Composition blocks cannot be attached to data components", reporter)
          }
        case _: AadlThread =>
          if (s.invariants.nonEmpty) {
            reportError(componentPos, "Invariants cannot be attached to thread components", reporter)
          }
          if (s.compositions.nonEmpty) {
            reportError(componentPos, "Composition blocks cannot be attached to thread components", reporter)
          }
        case _: AadlSystem =>
          if (s.state.nonEmpty) {
            reportError(componentPos, "State variables cannot be attached to system implementations", reporter)
          }
          if (s.invariants.nonEmpty) {
            reportError(componentPos, "Invariants cannot be attached to system implementations", reporter)
          }
          if (s.initializes.nonEmpty) {
            reportError(componentPos, "Initialize clauses cannot be attached to system implementations", reporter)
          }
          if (s.compute.nonEmpty) {
            reportError(componentPos, "Compute clauses cannot be attached to system implementations", reporter)
          }
          if (s.integration.nonEmpty) {
            reportError(componentPos, "Integration clauses cannot be attached to system implementations", reporter)
          }
        case _ =>
      }
    }

    def visitGclSubclause(s: GclSubclause): Option[GclSubclause] = {
      var seenInvariantIds: Set[String] = Set.empty

      if (reporter.hasError) {
        return None()
      }

      validateSpecSectionPlacement(s)

      val threadMethods: Map[ISZ[String], GclMethod] = Map.empty[ISZ[String], GclMethod] ++ (for (m <- s.methods) yield (context :+ m.sig.id.value) ~> m)

      // hmm, lost imports with AIR translation so assume all glc lib annexes have been imported
      val gclMethods = threadMethods ++ libMethods.entries

      var resolvedGclMethods: ISZ[GclMethod] = ISZ()
      for (gclMethod <- s.methods) {
        visitGclMethod(context, Some(component), gclMethod, gclMethods, typeHierarchy, scope, symbolTable, aadlTypes, reporter) match {
          case Some(resolvedGclMethod)=>
            resolvedGclMethods = resolvedGclMethods :+ resolvedGclMethod
          case _ =>
        }
      }

      var resolvedInvariants: ISZ[GclInvariant] = ISZ()
      for (i <- s.invariants) {
        if (seenInvariantIds.contains(i.id)) {
          reportError(i.exp.fullPosOpt, s"Duplicate invariant id: ${i.id}", reporter)
        }
        seenInvariantIds = seenInvariantIds + i.id
        visitInvariant(i) match {
          case Some(ri) => resolvedInvariants = resolvedInvariants :+ ri
          case _ =>
        }
      }

      var resolvedIntegration: Option[GclIntegration] = None()
      if (s.integration.nonEmpty) {
        var seenSpecNames: Set[String] = Set.empty
        val gclIntegration = s.integration.get

        var resolvedGclSpecs: ISZ[GclSpec] = ISZ()
        for (glcIntegSpec <- gclIntegration.specs) {

          if (seenSpecNames.contains(glcIntegSpec.id)) {
            reportError(glcIntegSpec.exp.fullPosOpt, s"Duplicate spec name: ${glcIntegSpec.id}", reporter)
          }
          seenSpecNames = seenSpecNames + glcIntegSpec.id

          val expTipe: AST.Exp = typeCheckBoolExp(
            exp = glcIntegSpec.exp, context = context,
            mode = TypeChecker.ModeContext.Spec,
            component = Some(component),
            params = ISZ(),
            stateVars = s.state, specFuns = gclMethods,
            symbolTable = symbolTable, aadlTypes = aadlTypes,
            scope = scope, typeHierarchy = typeHierarchy,
            reporter = reporter)

          if (!reporter.hasError) {
            val (expTrans, symbols, apiRefs) =
              GclResolver.collectSymbolsH(expTipe, RewriteMode.Normal, component, F, T, indexingTypeFingerprints,
            ISZ(), gclMethods, symbolTable, Set.empty, Map.empty, reporter)

            val resolvedExpr: AST.Exp = expTrans match {
              case MSome(et2) => et2
              case _ => expTipe
            }
            apiReferences = apiReferences ++ apiRefs

            if (!reporter.hasError) {
              val portRef: Option[AadlPort] = {
                var portRefs: Set[AadlPort] = Set.empty
                for (s <- symbols) {
                  s match {
                    case AadlSymbolHolder(sym: AadlPort) => portRefs = portRefs + sym
                    case GclSymbolHolder(sym: GclMethod) => // TODO: collect port refs in method args
                    case x =>
                      reportError(glcIntegSpec.exp.fullPosOpt, s"Error in integration spec.  Not expecting to encounter ${x}", reporter)
                  }
                }
                if (portRefs.size != 1) {
                  reportError(glcIntegSpec.exp.fullPosOpt, s"An integration clause must refer to exactly one port", reporter)
                  None()
                } else {
                  Some(portRefs.elements(0))
                }
              }
              if (portRef.nonEmpty) {
                val sym = portRef.get
                // update the spec here as well as its expression will be handed off
                // to tipe for integration constraint checking
                glcIntegSpec match {
                  case a: GclAssume =>
                    val resolvedAssume = a(exp = resolvedExpr)
                    integrationMap = integrationMap + sym ~> resolvedAssume
                    resolvedGclSpecs = resolvedGclSpecs :+ resolvedAssume
                  case g: GclGuarantee =>
                    val resolvedGurarantee = g(exp = resolvedExpr)
                    integrationMap = integrationMap + sym ~> resolvedGurarantee
                    resolvedGclSpecs = resolvedGclSpecs :+ resolvedGurarantee
                }

                sym.direction match {
                  case Direction.Out =>
                    if (!glcIntegSpec.isInstanceOf[GclGuarantee]) {
                      reportError(glcIntegSpec.exp.fullPosOpt, s"Integration contracts for outgoing ports must be Guarantee statements", reporter)
                    }
                  case Direction.In =>
                    if (!glcIntegSpec.isInstanceOf[GclAssume]) {
                      reportError(glcIntegSpec.exp.fullPosOpt, s"Integration contracts for incoming ports must be Assume statements", reporter)
                    }
                  case x =>
                    reportError(resolvedExpr.fullPosOpt, s"Previous phase should have rejected this case: ${x}", reporter)
                }
              }
            }
          }
        }
        resolvedIntegration = Some(s.integration.get(specs = resolvedGclSpecs))
      }


      def checkFlow(exp: AST.Exp, isFrom: B, posOpt: Option[Position]): Option[Exp] = {
        exp match {
          case e: Exp.Ident =>
            visitSlangExp(exp = e, context = context, mode = TypeChecker.ModeContext.Spec, scope = scope, typeHierarchy = typeHierarchy, reporter = reporter) match {
              case Some((rexp, roptType)) =>
                val (rexp2, symbols, _) = GclResolver.collectSymbols(rexp, RewriteMode.Api, component, F, indexingTypeFingerprints,
                  s.state, gclMethods, symbolTable, reporter)
                if (!reporter.hasError) {
                  if (symbols.size != 1) {
                    reportError(e.fullPosOpt, s"From/To expressions should resolve to exactly one symbol, instead resolved to ${symbols.size}", reporter)
                  }
                  symbols(0) match {
                    case AadlSymbolHolder(sym) =>
                      sym match {
                        case p: AadlPort =>
                          if (isFrom && p.direction != Direction.In) {
                            reportError(e.fullPosOpt, s"Only in ports are allowed in From flow clauses", reporter)
                          }
                          if (!isFrom && p.direction != Direction.Out) {
                            reportError(e.fullPosOpt, s"Only out ports are allowed in To flow clauses", reporter)
                          }
                        case _ =>
                          reportError(e.fullPosOpt, s"From/To flow clauses can only contain ports and state vars", reporter)
                      }
                    case GclSymbolHolder(sym) =>
                      if (!sym.isInstanceOf[GclStateVar]) {
                        reportError(e.fullPosOpt, s"From/To flow clauses can only contain ports and state vars", reporter)
                      }
                  }
                  val resolvedExp: AST.Exp = rexp2 match {
                    case MSome(r) => r
                    case _ => rexp
                  }
                  return Some(resolvedExp)
                }
              case _ =>
                reportError(e.fullPosOpt, s"Unable to resolve $e", reporter)
            }
          case _ =>
            reportError(posOpt, s"Expecting from/to expressions to be Idents, found ${exp}", reporter)
        }
        return None()
      }

      def processModifiesClause(lmodifies: ISZ[Exp]): ISZ[Exp] = {
        var resolvedExpressions: ISZ[Exp] = ISZ()
        for (modifies <- lmodifies) {
          modifies match {
            case e: Exp.Ident =>
              visitSlangExp(exp = e, context = context, mode = TypeChecker.ModeContext.Spec, scope = scope, typeHierarchy = typeHierarchy, reporter = reporter) match {
                case Some((rexp, roptType)) =>
                  val (rexp2, symbols, apiRefs) = GclResolver.collectSymbols(rexp, RewriteMode.Normal, component, F, indexingTypeFingerprints,
                    s.state, gclMethods, symbolTable, reporter)

                  apiReferences = apiReferences ++ apiRefs

                  if (!reporter.hasError) {
                    if (symbols.size != 1) {
                      reportError(e.fullPosOpt, s"Modifies should resolve to exactly one symbol, instead resolved to ${symbols.size}", reporter)
                    } else {
                      symbols(0) match {
                        case AadlSymbolHolder(p: AadlPort) if p.direction == Direction.Out =>
                          // modifies clause should just be "api" rather than "portName"
                          val apiIdent: Exp = Exp.Ident(id = AST.Id(value = apiName, attr = AST.Attr(posOpt = e.fullPosOpt)),
                            attr = AST.ResolvedAttr(posOpt = e.fullPosOpt, resOpt = None(), typedOpt = None()))

                        case GclSymbolHolder(GclStateVar(_, _)) =>
                          val resolvedExpression: AST.Exp = rexp2 match {
                            case MSome(re2) => re2
                            case _ => rexp
                          }
                          resolvedExpressions = resolvedExpressions :+ resolvedExpression
                        case x =>
                          reportError(modifies.fullPosOpt, s"Modifies expressions must be the simple name of an outgoing port or a state variable, found ${x}.", reporter)
                      }
                    }
                  }
                case _ => reportError(modifies.fullPosOpt, s"Unable to resolve $e", reporter)
              }
            case _ =>
              reportError(modifies.fullPosOpt, s"Modifies expressions must be the simple name of an outgoing port or a state variable, found ${modifies}", reporter)
          }
        }
        return resolvedExpressions
      }

      var resolvedInitializes: Option[GclInitialize] = None()
      if (s.initializes.nonEmpty) {

        val resolvedModifiesClause = processModifiesClause(s.initializes.get.modifies)

        var resolvedGuarantees: ISZ[GclGuarantee] = ISZ()
        var seenGuaranteeIds: Set[String] = Set.empty
        for (guarantees <- s.initializes.get.guarantees) {
          if (seenGuaranteeIds.contains(guarantees.id)) {
            reportError(guarantees.posOpt, s"Duplicate spec name: ${guarantees.id}", reporter)
          }
          seenGuaranteeIds = seenGuaranteeIds + guarantees.id

          val rexp = typeCheckBoolExp(exp = guarantees.exp, context = context, mode = TypeChecker.ModeContext.SpecPost, component = Some(component),
            params = ISZ(),
            stateVars = s.state, specFuns = gclMethods,
            symbolTable = symbolTable, aadlTypes = aadlTypes,
            scope = scope, typeHierarchy = typeHierarchy, reporter = reporter)
          val (rexp2, _, apiRefs) = GclResolver.collectSymbols(rexp, RewriteMode.ApiGet, component, F, indexingTypeFingerprints,
            s.state, gclMethods, symbolTable, reporter)
          apiReferences = apiReferences ++ apiRefs

          val resolvedExp: AST.Exp = rexp2 match {
            case MSome(r) => r
            case _ => rexp
          }
          resolvedGuarantees = resolvedGuarantees :+ guarantees(exp = resolvedExp)
        }

        var resolvedFlows: ISZ[InfoFlowClause] = ISZ()
        for (flow <- s.initializes.get.flows) {
          if (flow.from.nonEmpty) {
            reportError(flow.posOpt, s"Initialize from clauses must be empty", reporter)
          }
          if (flow.to.isEmpty) {
            reportError(flow.posOpt, s"Initialize to clauses cannot be empty", reporter)
          }
          var resolvedToExprs: ISZ[Exp] = ISZ()
          for (toExp <- flow.to) {
            checkFlow(toExp, F, flow.posOpt) match {
              case Some(rtoExp) => resolvedToExprs = resolvedToExprs :+ rtoExp
              case _ =>
            }
          }
          resolvedFlows = resolvedFlows :+ flow(to = resolvedToExprs)
        }
        resolvedInitializes = Some(s.initializes.get(
          modifies = resolvedModifiesClause,
          guarantees = resolvedGuarantees,
          flows = resolvedFlows))
      }

      var resolvedCompute: Option[GclCompute] = None()
      s.compute match {
        case Some(gclCompute @ GclCompute(modifies, assumes, guarantees, cases, handlers, flows)) => {

          val resolvedModifies = processModifiesClause(modifies)

          var resolvedAssume: ISZ[GclAssume] = ISZ()
          var seenSpecIds: Set[String] = Set.empty
          for (assumee <- assumes) {
            if (seenSpecIds.contains(assumee.id)) {
              reportError(assumee.posOpt, s"Duplicate spec name: ${assumee.id}", reporter)
            }
            seenSpecIds = seenSpecIds + assumee.id

            {
              val rexp = typeCheckBoolExp(exp = assumee.exp, context = context, mode = TypeChecker.ModeContext.Spec, component = Some(component),
                params = ISZ(),
                stateVars = s.state, specFuns = gclMethods,
                symbolTable = symbolTable, aadlTypes = aadlTypes,
                scope = scope, typeHierarchy = typeHierarchy, reporter = reporter)
              val (rexp2, symbols, apiRefs) = GclResolver.collectSymbols(rexp, RewriteMode.ApiGet, component, T, indexingTypeFingerprints,
                s.state, gclMethods, symbolTable, reporter)
              apiReferences = apiReferences ++ apiRefs

              for (sym <- symbols) {
                sym match {
                  case AadlSymbolHolder(i: AadlPort) if i.direction == Direction.Out =>
                    reportError(assumee.exp.fullPosOpt, "Assume clauses cannot refer to outgoing ports", reporter)
                  case _ =>
                }
              }
              val resolvedExp: AST.Exp = rexp2 match {
                case MSome(r) => r
                case _ => rexp
              }
              resolvedAssume = resolvedAssume :+ assumee(exp = resolvedExp)
            }
          }

          var resolvedGuarantee: ISZ[GclGuarantee] = ISZ()
          for (guarantee <- guarantees) {
            if (seenSpecIds.contains(guarantee.id)) {
              reportError(guarantee.posOpt, s"Duplicate spec name: ${guarantee.id}", reporter)
            }
            seenSpecIds = seenSpecIds + guarantee.id

            val rexp = typeCheckBoolExp(exp = guarantee.exp, context = context, mode = TypeChecker.ModeContext.SpecPost, component = Some(component),
              params = ISZ(),
              stateVars = s.state, specFuns = gclMethods,
              symbolTable = symbolTable, aadlTypes = aadlTypes,
              scope = scope, typeHierarchy = typeHierarchy, reporter = reporter)
            val (rexp2, _, apiRefs) = GclResolver.collectSymbols(rexp, RewriteMode.ApiGet, component, F, indexingTypeFingerprints,
              s.state, gclMethods, symbolTable, reporter)
            apiReferences = apiReferences ++ apiRefs

            val resolvedExpr: AST.Exp = rexp2 match {
              case MSome(r) => r
              case _ => rexp
            }
            resolvedGuarantee = resolvedGuarantee :+ guarantee(exp = resolvedExpr)
          }

          var resolvedCases: ISZ[GclCaseStatement] = ISZ()
          for (caase <- cases) {
            if (seenSpecIds.contains(caase.id)) {
              reportError(caase.posOpt, s"Duplicate spec name: ${caase.id}", reporter)
            }
            seenSpecIds = seenSpecIds + caase.id

            var resolvedCaseAssumes: Option[AST.Exp] = None()
            caase.assumes match {
              case Some(assumes2) =>
                val rexp = typeCheckBoolExp(exp = assumes2, context = context, mode = TypeChecker.ModeContext.Spec, component = Some(component),
                  params = ISZ(),
                  stateVars = s.state, specFuns = gclMethods,
                  symbolTable = symbolTable, aadlTypes = aadlTypes,
                  scope = scope, typeHierarchy = typeHierarchy, reporter = reporter)
                val (rexp2, symbols, apiRefs) = GclResolver.collectSymbols(rexp, RewriteMode.ApiGet, component, F, indexingTypeFingerprints,
                  s.state, gclMethods, symbolTable, reporter)
                apiReferences = apiReferences ++ apiRefs

                for (sym <- symbols) {
                  sym match {
                    case AadlSymbolHolder(i: AadlPort) if i.direction == Direction.Out =>
                      reportError(assumes2.fullPosOpt, "Assume clauses cannot refer to outgoing ports", reporter)
                    case _ =>
                  }
                }
                val resolvedExp: AST.Exp = rexp2 match {
                  case MSome(r) => r
                  case _ => rexp
                }
                resolvedCaseAssumes = Some(resolvedExp)
              case _ =>
            }

            var resolvedCaseGuarantee: AST.Exp = caase.guarantees

            {
              val rexp = typeCheckBoolExp(exp = caase.guarantees, context = context, mode = TypeChecker.ModeContext.Spec, component = Some(component),
                params = ISZ(),
                stateVars = s.state, specFuns = gclMethods,
                symbolTable = symbolTable, aadlTypes = aadlTypes,
                scope = scope, typeHierarchy = typeHierarchy, reporter = reporter)
              val (rexp2, _, apiRefs) = GclResolver.collectSymbols(rexp, RewriteMode.ApiGet, component, F, indexingTypeFingerprints,
                s.state, gclMethods, symbolTable, reporter)
              apiReferences = apiReferences ++ apiRefs

              val resolvedExp: AST.Exp = rexp2 match {
                case MSome(r) => r
                case _ => rexp
              }
              resolvedCaseGuarantee = resolvedExp
            }

            resolvedCases = resolvedCases :+ caase(
              assumes = resolvedCaseAssumes,
              guarantees = resolvedCaseGuarantee)
          }

          var resolvedHandlers: ISZ[GclHandle] = ISZ()
          for (handler <- handlers) {

            var resolvedHandlerPort = handler.port
            visitSlangExp(exp = handler.port, context = context, mode = TypeChecker.ModeContext.Spec, scope = scope, typeHierarchy = typeHierarchy, reporter = reporter) match {
              case Some((rexp, roptType)) =>
                val (hexp, symbols, _) = GclResolver.collectSymbols(rexp, RewriteMode.Normal, component, F, indexingTypeFingerprints,
                  s.state, gclMethods, symbolTable, reporter)
                if (!reporter.hasError) {
                  if (symbols.size != 1) {
                    reportError(handler.port.fullPosOpt, s"Handler should resolve to exactly one symbol, instead resolved to ${symbols.size}", reporter)
                  }
                  symbols(0) match {
                    case AadlSymbolHolder(p: AadlPort) =>
                      if (computeHandlerPortMap.contains(handler.port)) {
                        reportError(handler.port.fullPosOpt, s"Only a single handler is allowed per port", reporter)
                      }
                      computeHandlerPortMap = computeHandlerPortMap + handler.port ~> p

                      if (p.direction != Direction.In || p.isInstanceOf[AadlDataPort]) {
                        reportError(handler.port.fullPosOpt, s"Compute handlers can only be applied to incoming event or event data ports", reporter)
                      }

                      val resolvedExp: AST.Exp = hexp match {
                        case MSome(r) => r
                        case _ => rexp
                      }
                      resolvedHandlerPort = resolvedExp
                    case x => reportError(handler.port.fullPosOpt, s"Handler should resolve to an AADL port but received $x", reporter)
                  }
                }
              case _ => reportError(handler.posOpt, s"Unable to resolve ${handler.port}", reporter)
            }

            val resolvedHandlerModifiesClause = processModifiesClause(handler.modifies)

            var resolvedHandlerAssumes: ISZ[GclAssume] = ISZ()
            var handlerSpecIds: Set[String] = Set.empty
            for (assm <- handler.assumes) {
              if (seenSpecIds.contains(assm.id) || handlerSpecIds.contains(assm.id)) {
                reportError(assm.posOpt, s"Duplicate spec name: ${assm.id}", reporter)
              }
              handlerSpecIds = handlerSpecIds + assm.id

              val rexp = typeCheckBoolExp(exp = assm.exp, context = context, mode = TypeChecker.ModeContext.Spec, component = Some(component),
                params = ISZ(),
                stateVars = s.state, specFuns = gclMethods,
                symbolTable = symbolTable, aadlTypes = aadlTypes,
                scope = scope, typeHierarchy = typeHierarchy, reporter = reporter)
              val (rexp2, symbols, apiRefs) = GclResolver.collectSymbols(rexp, RewriteMode.ApiGet, component, T, indexingTypeFingerprints,
                s.state, gclMethods, symbolTable, reporter)
              apiReferences = apiReferences ++ apiRefs

              for (sym <- symbols) {
                sym match {
                  case AadlSymbolHolder(i: AadlPort) if i.direction == Direction.Out =>
                    reportError(assm.exp.fullPosOpt, "Assume clauses cannot refer to outgoing ports", reporter)
                  case _ =>
                }
              }

              val resolvedExp: AST.Exp = rexp2 match {
                case MSome(r) => r
                case _ => rexp
              }
              resolvedHandlerAssumes = resolvedHandlerAssumes :+ assm(exp = resolvedExp)
            }

            var resolvedHandlerGuarantees: ISZ[GclGuarantee] = ISZ()
            for (guar <- handler.guarantees) {
              if (seenSpecIds.contains(guar.id) || handlerSpecIds.contains(guar.id)) {
                reportError(guar.posOpt, s"Duplicate spec name: ${guar.id}", reporter)
              }
              handlerSpecIds = handlerSpecIds + guar.id

              val rexp = typeCheckBoolExp(exp = guar.exp, context = context, mode = TypeChecker.ModeContext.SpecPost, component = Some(component),
                params = ISZ(),
                stateVars = s.state, specFuns = gclMethods,
                symbolTable = symbolTable, aadlTypes = aadlTypes,
                scope = scope, typeHierarchy = typeHierarchy, reporter = reporter)

              val (rexp2, _, apiRefs) = GclResolver.collectSymbols(rexp, RewriteMode.ApiGet, component, F, indexingTypeFingerprints,
                s.state, gclMethods, symbolTable, reporter)
              apiReferences = apiReferences ++ apiRefs

              val resolvedExp: AST.Exp = rexp2 match {
                case MSome(r) => r
                case _ => rexp
              }
              resolvedHandlerGuarantees = resolvedHandlerGuarantees :+ guar(exp = resolvedExp)
            }

            var resolvedHandlerCases: ISZ[GclCaseStatement] = ISZ()
            for (caase <- handler.cases) {
              if (seenSpecIds.contains(caase.id)) {
                reportError(caase.posOpt, s"Duplicate spec name: ${caase.id}", reporter)
              }
              seenSpecIds = seenSpecIds + caase.id

              var resolvedHandlerCaseAssumes: Option[AST.Exp] = None()
              caase.assumes match {
                case Some(assumes2) =>
                  val rexp = typeCheckBoolExp(exp = assumes2, context = context, mode = TypeChecker.ModeContext.Spec, component = Some(component),
                    params = ISZ(),
                    stateVars = s.state, specFuns = gclMethods,
                    symbolTable = symbolTable, aadlTypes = aadlTypes,
                    scope = scope, typeHierarchy = typeHierarchy, reporter = reporter)
                  val (rexp2, symbols, apiRefs) = GclResolver.collectSymbols(rexp, RewriteMode.ApiGet, component, F, indexingTypeFingerprints,
                    s.state, gclMethods, symbolTable, reporter)
                  apiReferences = apiReferences ++ apiRefs

                  for (sym <- symbols) {
                    sym match {
                      case AadlSymbolHolder(i: AadlPort) if i.direction == Direction.Out =>
                        reportError(assumes2.fullPosOpt, "Assume clauses cannot refer to outgoing ports", reporter)
                      case _ =>
                    }
                  }
                  val resolvedExp: AST.Exp = rexp2 match {
                    case MSome(r) => r
                    case _ => rexp
                  }
                  resolvedHandlerCaseAssumes = Some(resolvedExp)
                case _ =>
              }

              var resolvedHandlerCaseGuarantees = caase.guarantees

              {
                val rexp = typeCheckBoolExp(exp = caase.guarantees, context = context, mode = TypeChecker.ModeContext.Spec, component = Some(component),
                  params = ISZ(),
                  stateVars = s.state, specFuns = gclMethods,
                  symbolTable = symbolTable, aadlTypes = aadlTypes,
                  scope = scope, typeHierarchy = typeHierarchy, reporter = reporter)
                val (rexp2, _, apiRefs) = GclResolver.collectSymbols(rexp, RewriteMode.ApiGet, component, F, indexingTypeFingerprints,
                  s.state, gclMethods, symbolTable, reporter)
                apiReferences = apiReferences ++ apiRefs

                val resolvedExp: AST.Exp = rexp2 match {
                  case MSome(r) => r
                  case _ => rexp
                }
                resolvedHandlerCaseGuarantees = resolvedExp
              }

              resolvedHandlerCases = resolvedHandlerCases :+ caase(
                assumes = resolvedHandlerCaseAssumes,
                guarantees = resolvedHandlerCaseGuarantees
              )
            }

            component match {
              case a: AadlDispatchableComponent =>
                if (!a.isSporadic()) {
                  reportError(handler.port.fullPosOpt, s"Compute handlers can only be used with sporadic components", reporter)
                }
              case _ =>
                reportError(handler.port.fullPosOpt, s"Unexpected: Compute handlers can only be used with dispatchable components", reporter)
            }

            resolvedHandlers = resolvedHandlers :+ handler(
              port = resolvedHandlerPort,
              modifies = resolvedHandlerModifiesClause,
              assumes = resolvedHandlerAssumes,
              guarantees = resolvedHandlerGuarantees,
              cases = resolvedHandlerCases)
          }

          var resolvedFlows: ISZ[InfoFlowClause] = ISZ()
          for (flow <- flows) {
            if (flow.from.isEmpty && flow.to.isEmpty) {
              reportError(flow.posOpt, s"At least one of the from/to clauses must be non-empty", reporter)
            }
            var resolvedFromExps: ISZ[Exp] = ISZ()
            for (fromExp <- flow.from) {
              checkFlow(fromExp, T, flow.posOpt) match {
                case Some(ff) => resolvedFromExps = resolvedFromExps :+ ff
                case _ =>
              }
            }
            var resolvedToExps: ISZ[Exp] = ISZ()
            for (toExp <- flow.to) {
              checkFlow(toExp, F, flow.posOpt) match {
                case Some(tf) => resolvedToExps = resolvedToExps :+ tf
                case _ =>
              }
            }
            resolvedFlows = resolvedFlows :+ flow(from = resolvedFromExps, to = resolvedToExps)
          }


          resolvedCompute = Some(gclCompute(
            modifies = resolvedModifies,
            assumes = resolvedAssume,
            guarantees = resolvedGuarantee,
            cases = resolvedCases,
            handlers = resolvedHandlers,
            flows = resolvedFlows))
        }
        case Some(x) => reportError(componentPos, s"Expecting GclCompute but received ${x}", reporter)
        case _ =>
      }

      var resolvedMonitor: Option[GclMonitor] = None()
      if (s.monitor.nonEmpty) {
        var resolvedGuarantees: ISZ[GclGuarantee] = ISZ()
        var seenGuaranteeIds: Set[String] = Set.empty
        for (guarantees <- s.monitor.get.guarantees) {
          if (seenGuaranteeIds.contains(guarantees.id)) {
            reporter.error(guarantees.posOpt, GclResolver.toolName, s"Duplicate spec name: ${guarantees.id}")
          }
          seenGuaranteeIds = seenGuaranteeIds + guarantees.id

          val rexp = typeCheckBoolExp(exp = guarantees.exp, context = context, mode = TypeChecker.ModeContext.SpecPost, component = Some(component),
            params = ISZ(),
            stateVars = s.state, specFuns = gclMethods,
            symbolTable = symbolTable, aadlTypes = aadlTypes,
            scope = scope, typeHierarchy = typeHierarchy, reporter = reporter)
          val (rexp2, _, apiRefs) = GclResolver.collectSymbols(rexp, RewriteMode.ApiGet, component, F, indexingTypeFingerprints,
            s.state, gclMethods, symbolTable, reporter)
          apiReferences = apiReferences ++ apiRefs

          val resolvedExp: AST.Exp = rexp2 match {
            case MSome(r) => r
            case _ => rexp
          }
          resolvedGuarantees = resolvedGuarantees :+ guarantees(exp = resolvedExp)
        }

        var alertPortGuarantees: Map[String, String] = Map.empty
        for (alert <- s.monitor.get.alerts) {
          if (!seenGuaranteeIds.contains(alert.guaranteeId)) {
            reportError(alert.posOpt, s"Could not resolve monitor guarantee '${alert.guaranteeId}'", reporter)
          } else {
            alertPortGuarantees.get(alert.portId) match {
              case Some(guaranteeId) if guaranteeId != alert.guaranteeId =>
                reportError(alert.posOpt,
                  s"Alert port '${alert.portId}' cannot be mapped to both monitor guarantees '$guaranteeId' and '${alert.guaranteeId}'", reporter)
              case _ => alertPortGuarantees = alertPortGuarantees + alert.portId ~> alert.guaranteeId
            }
          }

          component.getPorts().filter(port => port.identifier == alert.portId) match {
            case ISZ(port) if port.direction != Direction.Out =>
              reportError(alert.posOpt, s"Alert port '${alert.portId}' must be an output port", reporter)
            case ISZ(_: AadlEventPort) =>
            case ISZ(port: AadlEventDataPort) =>
              port.aadlType match {
                case baseType: BaseType if baseType.slangType == SlangType.B =>
                case _ => reportError(alert.posOpt,
                  s"Alert event data port '${alert.portId}' must have Boolean type", reporter)
              }
            case ISZ(_) =>
              reportError(alert.posOpt,
                s"Alert port '${alert.portId}' must be an event or event data port", reporter)
            case ISZ() =>
              reportError(alert.posOpt, s"Could not resolve alert port '${alert.portId}'", reporter)
            case _ => halt("Infeasible")
          }
        }
        resolvedMonitor = Some(s.monitor.get(
          guarantees = resolvedGuarantees))
      }
      var resolvedCompositions: ISZ[GclComposition] = ISZ()
      var compositionIds: Set[String] = Set.empty
      for (comp <- s.compositions) {
        if (compositionIds.contains(comp.id)) {
          reportError(comp.posOpt, s"Composition id '${comp.id}' is already declared for this system", reporter)
        }
        compositionIds = compositionIds + comp.id
        validateSchemaLabels(comp)
        val resolvedProperties: ISZ[GclCompositionProperty] =
          for (p <- comp.properties) yield p(bindings = for (b <- p.bindings) yield visitPropertyBinding(b, gclMethods))
        // D9: validate the specialization graph + desugar each property to its
        // effective (flattened) bindings before emitting the resolved composition.
        val flattenedProperties = flattenPropertyInheritance(comp(properties = resolvedProperties))
        // A property may bind a schedule place only once, and a place has several names
        // (consecutive elements share one: `after a` and `before b` when b follows a).
        // Flattening merges only identical spellings, so run the check the VC generator
        // relies on (ScheduleNextRel.decorate) here, so that tipe reports it too and not
        // only codegen. Only on a schema already found well formed: the net is built from it.
        if (!reporter.hasError) {
          val nextRel = org.sireum.hamr.codegen.common.sysvc.ScheduleNextRel.build(comp)
          for (p <- flattenedProperties if !p.isAbstract) {
            org.sireum.hamr.codegen.common.sysvc.ScheduleNextRel.decorate(nextRel, p, reporter)
          }
        }
        resolvedCompositions = resolvedCompositions :+ comp(properties = flattenedProperties)
      }

      return Some(s(
        methods = resolvedGclMethods,
        invariants = resolvedInvariants,
        initializes = resolvedInitializes,
        integration = resolvedIntegration,
        compute = resolvedCompute,
        monitor = resolvedMonitor,
        compositions = resolvedCompositions))

    }

    // Schema sanity: labels (place and occurrence) are unique within a
    // composition, must not collide with any component/port/state-var alias or
    // the reserved START/END names, and every occurrence of a multi-firing component must
    // carry an occurrence label (D8: 'after x' would otherwise be ambiguous).
    def validateSchemaLabels(comp: GclComposition): Unit = {
      var names: Set[String] = Set.empty[String] + "START" + "END"
      var aliasNames: Set[String] = Set.empty[String]
      // Component/port/state-var aliases share one namespace within a
      // composition; a duplicate would make alias references ambiguous (mirrors
      // GumboValidator.checkCompositionAliasUniqueness).
      def declareAlias(name: String, posOpt: Option[Position]): Unit = {
        if (aliasNames.contains(name)) {
          reportError(posOpt, s"Duplicate alias name '$name' in composition '${comp.id}' (component, port, and state-variable aliases share one namespace)", reporter)
        }
        aliasNames = aliasNames + name
      }
      for (a <- comp.componentAliases) {
        declareAlias(a.name, a.posOpt)
      }
      for (a <- comp.portAliases) {
        declareAlias(a.name, a.posOpt)
      }
      for (a <- comp.stateVarAliases) {
        declareAlias(a.name, a.posOpt)
      }
      var occurrenceCounts: Map[String, Z] = Map.empty
      var unlabeledOccurrences: Map[String, Z] = Map.empty
      // place labels (`at`-referenceable) and occurrence labels
      // (`before`/`after`-referenceable) are tracked separately for point
      // resolution below; they still share `names` for uniqueness.
      var placeLabels: Set[String] = Set.empty[String]
      var occurrenceLabels: Set[String] = Set.empty[String]

      def declareLabel(l: String, posOpt: Option[Position]): Unit = {
        if (names.contains(l)) {
          reportError(posOpt, s"Schema label '$l' is already declared (START and END are reserved)", reporter)
        }
        if (aliasNames.contains(l)) {
          reportError(posOpt, s"Schema label '$l' collides with a component/port/state-var alias", reporter)
        }
        names = names + l
      }

      def visitSchemaElements(elements: ISZ[GclSchemaElement]): Unit = {
        for (elem <- elements) {
          elem match {
            case c: GclSchemaComponentRef =>
              val key: String =
                if (c.component.name.nonEmpty) c.component.name(c.component.name.lastIndex) else "?"
              occurrenceCounts = occurrenceCounts + key ~> (occurrenceCounts.getOrElse(key, z"0") + 1)
              c.occurrenceLabelOpt match {
                case Some(l) =>
                  declareLabel(l, c.posOpt)
                  occurrenceLabels = occurrenceLabels + l
                case _ =>
                  unlabeledOccurrences = unlabeledOccurrences + key ~> (unlabeledOccurrences.getOrElse(key, z"0") + 1)
              }
            case l: GclSchemaLabel =>
              declareLabel(l.id, l.posOpt)
              placeLabels = placeLabels + l.id
            case sj: GclSchemaSplitJoin =>
              for (branch <- sj.branches) {
                visitSchemaElements(branch.elements)
              }
          }
        }
      }
      visitSchemaElements(comp.schema)

      for (e <- occurrenceCounts.entries) {
        if (e._2 > 1 && unlabeledOccurrences.getOrElse(e._1, z"0") > 0) {
          reportError(comp.posOpt,
            s"Component '${e._1}' fires ${e._2} times per hyperperiod in composition '${comp.id}'; every occurrence must carry an occurrence label (<alias> @ <id>)", reporter)
        }
      }

      // Point references must resolve against this composition's schema (mirrors
      // GumboValidator.checkSchemaPointResolution and ScheduleNextRel.resolvePoint,
      // reported here at resolve time rather than only during sys-assert VC gen):
      // 'at' names START/END or a place label; 'before'/'after' name an occurrence
      // label or a component dispatched exactly once per hyperperiod.
      def validateOccurrence(occ: String, posOpt: Option[Position]): Unit = {
        if (!occurrenceLabels.contains(occ)) {
          occurrenceCounts.get(occ) match {
            case Some(count) =>
              if (count > 1) {
                reportError(posOpt, s"'$occ' is ambiguous in composition '${comp.id}': the component is dispatched $count times per hyperperiod; reference an occurrence label instead", reporter)
              }
            case _ =>
              reportError(posOpt, s"'$occ' does not name a component occurrence of the schema in composition '${comp.id}'", reporter)
          }
        }
      }
      def validatePoint(point: GclSchemaPoint, posOpt: Option[Position]): Unit = {
        point match {
          case _: GclPointStart =>
          case _: GclPointEnd =>
          case p: GclPointAt =>
            if (p.label != "START" && p.label != "END" && !placeLabels.contains(p.label)) {
              reportError(posOpt, s"'${p.label}' does not name a schema label (or START/END) in composition '${comp.id}'", reporter)
            }
          case p: GclPointBefore => validateOccurrence(p.occurrence, posOpt)
          case p: GclPointAfter => validateOccurrence(p.occurrence, posOpt)
        }
      }
      for (p <- comp.properties) {
        for (b <- p.bindings) {
          validatePoint(b.point, b.posOpt)
        }
      }
    }

    /** b with its expression type checked and resolved. It is first rewritten as every GUMBO expression is
      * (rewriteIndicesAndConversions), so that its conversions and indices type check: its names are the
      * composition's aliases (system-level vars), whose types are the system's entry of compositionAliasTypes,
      * and the functions it may call, gclMethods (the library's and the system's own, as for symbol collection
      * below). On a rewriting error b is returned unchanged, as visitInvariant does (plan step 30). Symbol
      * collection unwraps the system's own event and event data port aliases, its entries of
      * optionalCompositionAliases and outgoingCompositionAliasPorts (plan step 31). */
    def visitPropertyBinding(b: GclPropertyBinding, gclMethods: Map[ISZ[String], GclMethod]): GclPropertyBinding = {
      val aliasTypes: Map[String, AadlType] = compositionAliasTypes.get(context) match {
        case Some(m) => m
        case _ => Map.empty
      }
      val rewriting = Reporter.create
      val bexp = rewriteIndicesAndConversions(exp = b.exp, component = Some(component), params = ISZ(), stateVars = ISZ(),
        aliasTypes = aliasTypes, specFuns = gclMethods, symbolTable = symbolTable, aadlTypes = aadlTypes, scope = scope,
        typeHierarchy = typeHierarchy, reporter = rewriting)
      reporter.reports(rewriting.messages)
      if (rewriting.hasError) {
        return b
      }
      visitSlangExp(exp = bexp, context = context, scope = scope, mode = TypeChecker.ModeContext.Spec, typeHierarchy = typeHierarchy, reporter = reporter) match {
        case Some((rexp, roptType)) =>
          roptType match {
            case Some(AST.Typed.Name(ISZ("org", "sireum", "B"), _, _)) =>
              // A composition port alias for an event/event-data port resolves to a
              // payload-typed var, hiding the Option. Symbol collection makes it
              // explicit (passing this system's optional-alias set): HasEvent(alias) ->
              // alias.nonEmpty, and payload refs alias(.field) -> alias.get(.field).
              val (rexp2, _, _) = GclResolver.collectSymbolsH(rexp, RewriteMode.Normal, component, F, F, indexingTypeFingerprints,
                ISZ(), gclMethods, symbolTable, optionalCompositionAliases.getOrElse(context, Set.empty[String]),
                outgoingCompositionAliasPorts.getOrElse(context, Map.empty[String, AadlPort]), reporter)
              val resolvedExp: AST.Exp =
                if (rexp2.isEmpty) rexp
                else rexp2.get
              return b(exp = resolvedExp)
            case Some(x) => reportError(b.exp.fullPosOpt, s"Expecting B but found ${x}", reporter)
            case _ => assert(reporter.hasError, "Property binding expression is untyped so Tipe should have reported errors already")
          }
        case _ => reportError(b.exp.fullPosOpt, "Unexpected: type checking returned none", reporter)
      }
      return b
    }

    // D9 property inheritance: validate the specialization graph (parent exists in
    // this composition, no cycles, abstract bases non-empty) and desugar each
    // property to its effective bindings -- the root-to-leaf chain's own bindings,
    // conjoined per schema point. Concrete and abstract properties are both
    // flattened (downstream skips the abstract ones). Producing one binding per
    // point preserves ScheduleNextRel.decorate's one-binding-per-place invariant,
    // so the VC set is identical to the hand-expanded (pre-inheritance) properties.
    def flattenPropertyInheritance(comp: GclComposition): ISZ[GclCompositionProperty] = {
      var byId: HashSMap[String, GclCompositionProperty] = HashSMap.empty
      for (p <- comp.properties) {
        if (byId.contains(p.id)) {
          reportError(p.posOpt, s"Property id '${p.id}' is declared more than once in composition '${comp.id}'", reporter)
        }
        byId = byId + p.id ~> p
      }

      def pointKey(pt: GclSchemaPoint): String = {
        pt match {
          case _: GclPointStart => return "START"
          case _: GclPointEnd => return "END"
          case p: GclPointAt => return s"at:${p.label}"
          case p: GclPointBefore => return s"before:${p.occurrence}"
          case p: GclPointAfter => return s"after:${p.occurrence}"
        }
      }

      // Deduped transitive ancestors of `p` in post-order -- every parent precedes
      // its dependents and a shared ancestor (diamond) is emitted exactly once, with
      // `p` itself last. Walks the specialization DAG (each property may have multiple
      // parents); reports unknown parents and cyclic specialization. Iterative DFS with
      // an explicit (node, next-parent-index) stack -- Slang has no recursive local defs.
      def ancestorsOf(p: GclCompositionProperty): ISZ[GclCompositionProperty] = {
        var order: ISZ[GclCompositionProperty] = ISZ()
        var done: Set[String] = Set.empty
        var onStack: Set[String] = Set.empty
        var stack: ISZ[(GclCompositionProperty, Z)] = ISZ((p, z"0"))
        onStack = onStack + p.id
        while (stack.nonEmpty) {
          val top = stack(stack.size - 1)
          val c = top._1
          val i = top._2
          if (i < c.parents.size) {
            stack = ops.ISZOps(stack).dropRight(1) :+ ((c, i + 1))
            val par = c.parents(i)
            byId.get(par) match {
              case Some(pp) =>
                if (!done.contains(pp.id)) {
                  if (onStack.contains(pp.id)) {
                    reportError(p.posOpt, s"Property '${p.id}' has a cyclic specialization (revisits '${pp.id}')", reporter)
                  } else {
                    stack = stack :+ ((pp, z"0"))
                    onStack = onStack + pp.id
                  }
                }
              case _ =>
                reportError(c.posOpt, s"Property '${c.id}' specializes unknown property '$par' (must be a property of composition '${comp.id}')", reporter)
            }
          } else {
            stack = ops.ISZOps(stack).dropRight(1)
            onStack = onStack - c.id
            if (!done.contains(c.id)) {
              done = done + c.id
              order = order :+ c
            }
          }
        }
        return order
      }

      // conjoin (with '&') the bindings sharing a schema point, preserving the
      // first-occurrence order of points (root contributions first)
      def conjoinByPoint(bs: ISZ[GclPropertyBinding]): ISZ[GclPropertyBinding] = {
        var order: ISZ[String] = ISZ()
        var grouped: HashSMap[String, GclPropertyBinding] = HashSMap.empty
        for (b <- bs) {
          val k = pointKey(b.point)
          grouped.get(k) match {
            case Some(prev) =>
              val conj = AST.Exp.Binary(
                left = prev.exp,
                op = AST.Exp.BinaryOp.And,
                right = b.exp,
                attr = AST.ResolvedAttr(
                  posOpt = prev.exp.posOpt,
                  resOpt = Some(AST.ResolvedInfo.BuiltIn(AST.ResolvedInfo.BuiltIn.Kind.BinaryAnd, None())),
                  typedOpt = Some(AST.Typed.b)),
                opPosOpt = prev.exp.posOpt)
              grouped = grouped + k ~> prev(exp = conj)
            case _ =>
              order = order :+ k
              grouped = grouped + k ~> b
          }
        }
        var ret: ISZ[GclPropertyBinding] = ISZ()
        for (k <- order) {
          ret = ret :+ grouped.get(k).get
        }
        return ret
      }

      var result: ISZ[GclCompositionProperty] = ISZ()
      for (p <- comp.properties) {
        val anc = ancestorsOf(p)
        var own: ISZ[GclPropertyBinding] = ISZ()
        for (c <- anc) {
          own = own ++ c.bindings
        }
        val eff = conjoinByPoint(own)
        if (p.isAbstract && eff.isEmpty) {
          reportError(p.posOpt, s"Abstract property '${p.id}' has no bindings; an abstract base must contribute at least one assertion", reporter)
        }
        result = result :+ p(bindings = eff)
      }
      return result
    }

    visitGclSubclause(subclause) match {
      case Some(resolvedGclSubclause) =>
        return Some((
          resolvedGclSubclause,
          GclSymbolTable(
            slangTypeHierarchy = typeHierarchy(
              nameMap = globalNameMap,
              typeMap = globalTypeMap),
            apiReferences = apiReferences.elements,
            integrationMap = integrationMap,
            computeHandlerPortMap = computeHandlerPortMap)))
      case _ => return None()
    }
  }

  def scope(packageName: IdPath, imports: ISZ[AST.Stmt.Import], enclosingName: IdPath): Scope.Global = {
    return Scope.Global(packageName, imports, enclosingName)
  }

  def replaceName(name: QName, info: Info): Unit = {
    globalNameMap = globalNameMap + name ~> info
  }

  def declareName(entity: String, name: QName, info: Info, posOpt: Option[Position], reporter: Reporter): Unit = {
    globalNameMap.get(name) match {
      case Some(_) =>
        reportError(posOpt, s"Cannot declare $entity because the name has already been declared previously.", reporter)
      case _ => globalNameMap = globalNameMap + name ~> info
    }
  }

  def buildTypeMap(gclLibs: ISZ[GclLib], aadlTypes: AadlTypes, symbolTable: SymbolTable, posOptT: Option[Position], reporter: Reporter): Unit = {

    def globalImports(packageName: ISZ[String]): ISZ[AST.Stmt.Import] = {

      val emptyAttr = AST.Attr(None())

      val libImport: ISZ[AST.Stmt.Import.Importer] = {
        for(l <- gclLibs.filter(f => f.containingPackage.name == packageName)) yield 
          AST.Stmt.Import.Importer(
            name = AST.Name(
              ids = (for(n <- l.containingPackage.name) yield AST.Id(n, emptyAttr)) :+ AST.Id("GUMBO__Library", emptyAttr), attr = emptyAttr),
            selectorOpt = Some(AST.Stmt.Import.WildcardSelector(ISZ())))
      }

      assert (libImport.size <= 1, libImport.size.string)

      val sireumImporters: ISZ[AST.Stmt.Import.Importer] = {
        val keys = GclUtil.interpolatorLookup.keys.map((m: String) => ops.StringOps(m).firstToUpper)
        keys.map((m: String) =>
          AST.Stmt.Import.Importer(
            name = AST.Name(
              ids = ISZ[AST.Id](AST.Id("org", emptyAttr), AST.Id("sireum", emptyAttr), AST.Id(m, emptyAttr)),
              attr = emptyAttr),
            selectorOpt = Some(AST.Stmt.Import.WildcardSelector(ISZ()))
          )
        ) :+ AST.Stmt.Import.Importer(
          name = AST.Name(
            ids = ISZ[AST.Id](AST.Id("org", emptyAttr), AST.Id("sireum", emptyAttr)),
            attr = emptyAttr),
          selectorOpt = Some(AST.Stmt.Import.WildcardSelector(ISZ()))
        )
      }

      return (
        arrayIndexInterpolateImports ++
          (for (m <- libImport ++ sireumImporters) yield AST.Stmt.Import(importers = ISZ(m), attr = emptyAttr)))
    }

    if (builtTypeInfo) {
      return
    }
    builtTypeInfo = T

    def resolveType(value: AST.Type, posOptP: Option[Position]): AST.Type.Named = {
      val posOpt: Option[Position] = if (value.posOpt.nonEmpty) value.posOpt else posOptP
      value match {
        case atn: AST.Type.Named =>
          val typeIds: ISZ[String] = for (id <- atn.name.ids) yield id.value
          val aadlName = TypeUtil.getAadlTypeFromSlangType(typeIds)

          return resolveTypeH(getAadlType(aadlName, aadlTypes, posOpt, reporter), posOpt)

        case x =>
          reportError(value.posOpt, s"Wasn't expecting $x", reporter)
          return AST.Type.Named(name = AST.Name(ids = ISZ(), attr = AST.Attr(posOpt)), rTypeOpt = None(), typeArgs = ISZ(), attr = AST.TypedAttr(posOpt, None()))
      }
    }

    def resolveTypeH(aadlType: AadlType, posOptP: Option[Position]): AST.Type.Named = {
      val posOpt: Option[Position] = if (aadlType.container.nonEmpty) aadlType.container.get.identifier.pos else posOptP
      val typeInfo = buildTypeInfo(aadlType, posOpt)

      val (typeName, typedName): (ISZ[String], AST.Typed) = typeInfo match {
        case ta: TypeInfo.TypeAlias =>
          // use the actual type for the typed opt
          (ta.name, ta.ast.tipe.asInstanceOf[AST.Type.Named].attr.typedOpt.get.asInstanceOf[AST.Typed.Name])

        case tadt: TypeInfo.Adt =>
          (tadt.tpe.ids, AST.Typed.Name(tadt.tpe.ids, AST.Typed.noRType, ISZ()))

        case te: TypeInfo.Enum =>
          (te.name, AST.Typed.Name(te.name, AST.Typed.noRType, ISZ()))

        case x =>
          reportError(posOpt, s"Wasn't expecting a $x", reporter)
          (ISZ(), AST.Typed.Name(ISZ(), AST.Typed.noRType, ISZ()))
      }

      return AST.Type.Named(
        name = AST.Name(for (t <- typeName) yield AST.Id(t, AST.Attr(posOpt)), AST.Attr(posOpt)),
        rTypeOpt = None(),
        typeArgs = ISZ(),
        attr = AST.TypedAttr(posOpt = posOpt, typedOpt = Some(typedName))
      )
    }

    @pure def TODO_TYPE(t: AadlType): TypeInfo.Adt = {
      val posOpt = t.container.get.identifier.pos
      val adtAst: AST.Stmt.Adt =
        AST.Stmt.Adt(
          isRoot = F,
          isDatatype = T,
          isUnclonable = F,
          id = AST.Id("TODO", AST.Attr(posOpt)),
          typeParams = ISZ(),
          params = ISZ(),
          parents = ISZ(),
          stmts = ISZ(),
          annotations = ISZ(),
          attr = AST.Attr(posOpt))

      return TypeInfo.Adt(
        owner = ISZ("TODO"),
        outlined = F,
        contractOutlined = F,
        typeChecked = F,
        tpe = AST.Typed.Name(ISZ(s"TODO_${t.name}"), AST.Typed.noRType, ISZ()),
        constructorTypeOpt = None(),
        constructorResOpt = None(),
        extractorTypeMap = Map.empty,
        extractorResOpt = None(),
        ancestors = ISZ(),
        specVars = HashSMap.empty,
        vars = HashSMap.empty,
        specMethods = HashSMap.empty,
        methods = HashSMap.empty,
        refinements = HashSMap.empty,
        invariants = HashSMap.empty,
        dataRefinements = ISZ(),
        scope = scope(ISZ("TODO"), globalImports(ISZ("TODO")), ISZ("TODO", s"TODO_${t.name}")),
        ast = adtAst)
    }

    def buildTypeInfo(aadlType: AadlType, posOptP: Option[Position]): TypeInfo = {
      val posOpt: Option[Position] = if (aadlType.container.nonEmpty) aadlType.container.get.identifier.pos else posOptP

      val qualifiedName = aadlType.classifier
      val packageName = ops.ISZOps(qualifiedName).dropRight(1)

      val qualifiedTypeName: ISZ[String] =
        aadlType match {
          case e: EnumType => qualifiedName :+ Info.Enum.elementTypeSuffix
          case _ => qualifiedName
        }

      if (globalTypeMap.contains(qualifiedTypeName)) {
        return globalTypeMap.get(qualifiedTypeName).get
      }

      // build Slang package from AADL package
      buildPackageInfo(packageName, posOpt)

      val attr = AST.Attr(posOpt)
      val rattr = AST.ResolvedAttr(posOpt = posOpt, resOpt = None(), typedOpt = None())
      val tattr = AST.TypedAttr(posOpt = posOpt, typedOpt = None())

      aadlType match {
        case e: EnumType =>

          var elements: Map[String, AST.ResolvedInfo] = Map.empty
          var ordinal: Z = 0
          for (value <- e.values) {
            val ri: ResolvedInfo.EnumElement = ResolvedInfo.EnumElement(
              owner = qualifiedName,
              name = value,
              ordinal = ordinal,
              defPosOpt = None())
            ordinal = ordinal + 1
            elements = elements + (value ~> ri)
          }

          val enumx: TypeInfo.Enum = TypeInfo.Enum(qualifiedName, elements, posOpt)

          slangTypeToAadlType = slangTypeToAadlType + enumx.tpe ~> qualifiedTypeName
          globalTypeMap = globalTypeMap + (qualifiedTypeName ~> enumx)

          if (!globalNameMap.contains(qualifiedName)) {
            val elementTypedOpt = AST.Typed.Name(ids = qualifiedTypeName, rTypeOpt = AST.Typed.noRType, args = ISZ())

            for (elem <- enumx.elements.entries) {
              val ee = elem._2.asInstanceOf[AST.ResolvedInfo.EnumElement]
              declareName(ee.name, qualifiedName :+ ee.name, Info.EnumElement(
                owner = ee.owner,
                id = ee.name,
                typedOpt = Some(elementTypedOpt),
                resOpt = Some(AST.ResolvedInfo.EnumElement(owner = qualifiedName, name = ee.name, ordinal = ee.ordinal, defPosOpt = None())),
                posOpt = posOpt),
                posOpt, reporter)
            }

            declareName(e.name, qualifiedName,
              Info.Enum(
                name = qualifiedName,
                elements = enumx.elements,
                typedOpt = Some(AST.Typed.Enum(name = qualifiedName)),
                resOpt = Some(AST.ResolvedInfo.Enum(name = qualifiedName, defPosOpt = None())),
                elementTypedOpt = Some(elementTypedOpt),
                posOpt = posOpt),
              posOpt, reporter)
          }

          val gclAnnexes = e.container.get.annexes.filter((a: Annex) => a.clause.isInstanceOf[GclSubclause]).map((a: Annex) => a.clause.asInstanceOf[GclSubclause])
          if (gclAnnexes.nonEmpty) {
            reportError(posOpt, "GCL subclauses cannot be attached to enum definitions", reporter)
          }

          return enumx

        case r: RecordType =>
          val aadlData = symbolTable.componentMap.get(ISZ(r.name)).get.asInstanceOf[AadlData]

          return buildAdtTypeInfo(aadlData)

        case a: ArrayType => {
          if (a.dimensions.size > 1) {
            reportError(posOpt, s"Only single dimension arrays are supported.  ${a.name} has ${a.dimensions.size}", reporter)
          }

          if (globalTypeMap.contains(qualifiedName)) {
            return globalTypeMap.get(qualifiedName).get
          }

          val simpleName = qualifiedName(qualifiedName.lastIndex)

          val baseTypeFQN: ISZ[String] = GclResolverUtil.getSlangName(a.baseType, reporter)
          // the element's actual type: an array element's alias is expanded (as for record fields,
          // resolveTypeH), so that an element can itself be indexed: x(i)(j) is IS[..](i).apply(j)
          val baseTyped: AST.Typed.Name = a.baseType match {
            case b: ArrayType =>
              buildTypeInfo(b, posOpt) match {
                case bta: TypeInfo.TypeAlias => bta.ast.tipe.typedOpt.get.asInstanceOf[AST.Typed.Name]
                case _ => AST.Typed.Name(ids = baseTypeFQN, rTypeOpt = AST.Typed.noRType, args = ISZ())
              }
            case _ => AST.Typed.Name(ids = baseTypeFQN, rTypeOpt = AST.Typed.noRType, args = ISZ())
          }

          val adtScope = scope(packageName, globalImports(packageName), qualifiedTypeName)

          val (seqName, indexingType): (String, AST.Typed.Name) =
            if (a.dimensions.isEmpty)
              ("ISZ", AST.Typed.Name(ids = ISZ("org", "sireum", "Z"), rTypeOpt = AST.Typed.noRType, args = ISZ()))
            else
              ("IS", AST.Typed.Name(ids = qualifiedName :+ "I", rTypeOpt = AST.Typed.noRType, args = ISZ()))

          // type ta = IS[IndexingType, baseType]
          val ta = TypeInfo.TypeAlias(
            name = qualifiedName,
            scope = adtScope,
            ast = AST.Stmt.TypeAlias(
              // original name
              id = AST.Id(simpleName, attr),
              typeParams = ISZ(),
              // IS[IndexingType, baseType]
              tipe = AST.Type.Named(
                // IS
                name = AST.Name(ids = ISZ(AST.Id(seqName, attr)), attr = attr),
                rTypeOpt = None(),
                // [IndexingType, baseType]
                typeArgs = ISZ(
                  // IndexingType
                  AST.Type.Named(
                    name = AST.Name(ids = for (id <- indexingType.ids) yield AST.Id(id, attr), attr = attr),
                    rTypeOpt = None(),
                    typeArgs = ISZ(),
                    attr = AST.TypedAttr(
                      posOpt = posOpt,
                      typedOpt = Some(AST.Typed.Name(ids = indexingType.ids, rTypeOpt = AST.Typed.noRType, args = ISZ())))),
                  // baseType
                  AST.Type.Named(
                    name = AST.Name(ids = for (b <- baseTypeFQN) yield AST.Id(b, attr), attr = attr),
                    rTypeOpt = None(),
                    typeArgs = ISZ(),
                    attr = AST.TypedAttr(
                      posOpt = posOpt,
                      typedOpt = Some(baseTyped)))),
                attr = AST.TypedAttr(
                  posOpt = posOpt,
                  typedOpt = Some(AST.Typed.Name(
                    ids = ISZ("org", "sireum", "IS"),
                    rTypeOpt = AST.Typed.noRType,
                    args = ISZ(
                      indexingType,
                      baseTyped
                    ))))),
              attr = attr))

          slangTypeToAadlType = slangTypeToAadlType + AST.Typed.Name(ids = qualifiedTypeName, rTypeOpt = AST.Typed.noRType, args = ISZ()) ~> qualifiedTypeName
          slangTypeToAadlType = slangTypeToAadlType + ta.tpe ~> qualifiedTypeName
          globalTypeMap = globalTypeMap + (qualifiedTypeName ~> ta)


          if (a.dimensions.nonEmpty) {
            // introduce companion object that contains
            //  - the indexing type definition, "@range(min=x, max=y, index=T) class I"
            //  - the type alias, "type <aadlTypeName> = IS[I, <baseType>]"
            //  - a method whose name is the indexing type's fingerprint.  It takes a Z and returns an I
            val indexTypeFingerprint = TypeUtil.getIndexingTypeFingerprintMethodName(indexingType.ids)
            indexingTypeFingerprints = indexingTypeFingerprints + indexTypeFingerprint ~> indexingType.ids

            val paramId = "z"
            val rangeSimpleTypeName = "I"
            val fqnRangeTypeName = packageName :+ simpleName :+ "I"

            assert (packageName.size == 1)
            val selectRangeType = AST.Exp.Select(
              receiverOpt = Some(AST.Exp.Select(
                receiverOpt = Some(AST.Exp.Ident(AST.Id(packageName(0), attr), rattr)),
                id = AST.Id(simpleName, attr), targs = ISZ(), attr = rattr)),
              id = AST.Id("I", attr), targs = ISZ(), attr = rattr)

            val idsRangeType: ISZ[AST.Id] = for(n <- fqnRangeTypeName) yield AST.Id(n, attr)

            /* Contract(
             *   Requires(I.Min.toZ <= i && i <= I.Max.toZ),
             *   Ensures(Res[I].toZ == i)
             *)
             */
            val contract = AST.MethodContract.Simple(
              readsClause = AST.MethodContract.Accesses.empty,
              requiresClause = AST.MethodContract.Claims(
                claims = ISZ(AST.Exp.Binary(
                  // I.Min.toZ <= z
                  left = AST.Exp.Binary(
                    left = AST.Exp.Select(
                      receiverOpt = Some(AST.Exp.Select(
                        receiverOpt = Some(AST.Exp.Ident(id = AST.Id(rangeSimpleTypeName, attr), attr = rattr)),
                        id = AST.Id("Min", attr), targs = ISZ(), attr = rattr)),
                      id = AST.Id("toZ", attr), targs = ISZ(), attr = rattr),
                    op = AST.Exp.BinaryOp.Le,
                    right = AST.Exp.Ident(id = AST.Id(paramId, attr), attr = rattr),
                    attr = rattr, opPosOpt = posOpt),
                  op = AST.Exp.BinaryOp.CondAnd,
                  // z <= I.Max.toZ
                  right = AST.Exp.Binary(
                    left = AST.Exp.Ident(AST.Id(paramId, attr), rattr),
                    op = AST.Exp.BinaryOp.Le,
                    right = AST.Exp.Select(
                      receiverOpt = Some(AST.Exp.Select(
                        receiverOpt = Some(AST.Exp.Ident(id = AST.Id(rangeSimpleTypeName, attr), attr = rattr)),
                        id = AST.Id("Max", attr), targs = ISZ(), attr = rattr)),
                      id = AST.Id("toZ", attr), targs = ISZ(), attr = rattr),
                    attr = rattr, opPosOpt = posOpt),
                  attr = rattr, opPosOpt = posOpt)),
                attr = attr),
              modifiesClause = AST.MethodContract.Accesses.empty,
              ensuresClause = AST.MethodContract.Claims(
                // Res[I].toZ == z
                claims = ISZ(AST.Exp.Binary(
                  left = AST.Exp.Select(
                    receiverOpt = Some(
                      AST.Exp.Result(tipeOpt = Some(AST.Type.Named(name = AST.Name(ISZ(AST.Id(rangeSimpleTypeName, attr)), attr), rTypeOpt = None(), typeArgs = ISZ(), attr = tattr)), attr = tattr)),
                    id = AST.Id("toZ", attr),
                    targs = ISZ(), attr = rattr),
                  op = AST.Exp.BinaryOp.Eq,
                  right = AST.Exp.Ident(AST.Id(paramId, attr), rattr),
                  attr = rattr, opPosOpt = posOpt)),
                attr = attr
              ),
              infoFlowsClause = AST.MethodContract.InfoFlows.empty,
              attr = attr)

            val fingerMethodAST_unresolved =
              AST.Stmt.Method(
                typeChecked = F,
                purity = Purity.Pure,
                modifiers = ISZ("@pure"),
                sig = AST.MethodSig(
                  purity = Purity.Pure,
                  annotations = ISZ(),
                  id = AST.Id(indexTypeFingerprint, attr),
                  rTypeParams = ISZ(),
                  typeParams = ISZ(),
                  hasParams = T,
                  params = ISZ(AST.Param(
                    isHidden = F,
                    id = AST.Id(paramId, attr),
                    tipe = AST.Type.Named(
                      name = AST.Name(ISZ(AST.Id("Z", attr)), attr),
                      rTypeOpt = None(),
                      typeArgs = ISZ(),
                      attr = tattr
                    ))),
                  returnType = AST.Type.Named(
                    name = AST.Name(idsRangeType, attr),
                    rTypeOpt = None(),
                    typeArgs = ISZ(),
                    attr = tattr(typedOpt = Some(AST.Typed.Name(ids = fqnRangeTypeName, rTypeOpt = AST.Typed.noRType, args = ISZ()))))
                ),
                mcontract = contract,
                bodyOpt = Some(AST.Body(
                  stmts = ISZ(
                    // val _r_: I = I.fromZ(i)
                    AST.Stmt.Var(isSpec = F, isVal = T, id = AST.Id("_r_", attr),
                      tipeOpt = Some(AST.Type.Named(
                        name = AST.Name(idsRangeType, attr), rTypeOpt = None(), typeArgs = ISZ(),
                        attr = tattr
                      )),

                      // ... = I.fromZ(i)
                      initOpt = Some(AST.Stmt.Expr(
                        exp = AST.Exp.Invoke(
                          receiverOpt = Some(selectRangeType),
                          ident = AST.Exp.Ident(
                            id = AST.Id("fromZ", attr),
                            attr = rattr
                          ),
                          rTypes = ISZ(),
                          targs = ISZ(),
                          args = ISZ(
                            AST.Exp.Ident(AST.Id(paramId, attr), rattr
                            )),
                          attr = rattr
                        ),
                        annotations = ISZ(),
                        attr = tattr
                      )),
                      annotations = ISZ(),
                      attr = rattr
                    ),

                    // return _r_
                    AST.Stmt.Return(
                      expOpt = Some(AST.Exp.Ident(AST.Id("_r_", attr),
                        rattr
                      )),
                      annotations = ISZ(),
                      attr = tattr
                    )
                  ),
                  undecls = ISZ()
                )),
                attr = rattr
              )

            val indexingTypeTypeInfo = TypeInfo.SubZ(
              owner = packageName :+ simpleName,
              ast = // @range(min=x max=x, index=T) class I
                AST.Stmt.SubZ(
                  id = AST.Id(rangeSimpleTypeName, attr),
                  min = 0, max = a.dimensions(0) - 1, isIndex = T,
                  isSigned = F, isBitVector = F, isWrapped = F, hasMin = T, hasMax = T, bitWidth = 0, index = 0, attr = attr))

            globalTypeMap = globalTypeMap + ((fqnRangeTypeName) ~> indexingTypeTypeInfo)

            // also add the indexing type to the name map
            val indexingTypeObjectInfo = Info.Object(
              owner = indexingTypeTypeInfo.owner,
              isSynthetic = F,
              scope = adtScope,
              outlined = F,
              contractOutlined = F,
              typeChecked = F,
              ast = AST.Stmt.Object(isApp = F, extNameOpt = None(), id = AST.Id(rangeSimpleTypeName, attr), stmts = ISZ(), annotations = ISZ(), attr = attr),
              typedOpt = Some(AST.Typed.Object(owner = packageName :+ simpleName, id = rangeSimpleTypeName)),
              resOpt = Some(AST.ResolvedInfo.Object(name = fqnRangeTypeName, defPosOpt = None())),
              constructorRes = AST.ResolvedInfo.Method(
                isInObject = F,
                mode = AST.MethodMode.ObjectConstructor,
                typeParams = ISZ(),
                owner = packageName,
                id = simpleName,
                paramNames = ISZ(),
                tpeOpt = None(), // this is null in the debugger
                reads = ISZ(),
                writes = ISZ(),
                defPosOpt = None()))

            declareName("na", fqnRangeTypeName, indexingTypeObjectInfo, posOpt, reporter)

            val fingerMethodObj_unresolved = Info.Method(
              owner = qualifiedName,
              isInObject = T,
              scope = adtScope,
              hasBody = T,
              ast = fingerMethodAST_unresolved(
                attr = fingerMethodAST_unresolved.attr(resOpt = Some(
                  AST.ResolvedInfo.Method(
                    isInObject = T, mode = AST.MethodMode.Method,
                    typeParams = fingerMethodAST_unresolved.sig.typeParams.map(tp => tp.id.value),
                    owner = qualifiedName,
                    id = fingerMethodAST_unresolved.sig.id.value,
                    paramNames = fingerMethodAST_unresolved.sig.params.map(p => p.id.value),
                    tpeOpt = None(), reads = ISZ(), writes = ISZ(), defPosOpt = None())))
              ))

            declareName(indexTypeFingerprint, qualifiedName :+ indexTypeFingerprint, fingerMethodObj_unresolved, posOpt, reporter)

            val obj = Info.Object(
              owner = packageName,
              isSynthetic = F,
              scope = adtScope,
              outlined = F,
              contractOutlined = F,
              typeChecked = F,
              ast = AST.Stmt.Object(
                isApp = F,
                extNameOpt = None(),
                id = AST.Id(simpleName, attr),
                stmts = ISZ(

                  // @range(min=x max=x, index=T) class I
                  indexingTypeTypeInfo.ast,

                  // type <aadlTypeName> = IS[I, <baseType>]
                  ta.ast,

                  // @strictpure def <indexTypeFingerprint>(i: Z): I = {
                  //   val _r_: I = I.fromZ(i)
                  //   return _r_
                  // }
                  fingerMethodAST_unresolved
                ),
                annotations = ISZ(),
                attr = attr
              ),
              typedOpt = Some(AST.Typed.Object(owner = packageName, id = simpleName)),
              resOpt = Some(AST.ResolvedInfo.Object(name = qualifiedName, defPosOpt = None())),
              constructorRes = AST.ResolvedInfo.Method(
                isInObject = F,
                mode = AST.MethodMode.ObjectConstructor,
                typeParams = ISZ(),
                owner = packageName,
                id = simpleName,
                paramNames = ISZ(),
                tpeOpt = None(), // this is null in the debugger
                reads = ISZ(),
                writes = ISZ(),
                defPosOpt = None()))

            declareName(simpleName, qualifiedName, obj, posOpt, reporter)


            {
              val localScope = Scope.Local.create(HashMap.empty, adtScope)
              val fqn: QName = qualifiedName :+ fingerMethodAST_unresolved.sig.id.value
              // The poset starts from the library's own, as the SysML front end does,
              // rather than from Poset.empty: TypeHierarchy.build skips types that are
              // already outlined, so the library's edges have to be carried in rather
              // than rediscovered.  Built on top of it are the AADL-derived types.
              // Left empty, the hierarchy answers no subtype question at all and lub
              // returns None for every pair of named types -- a type against itself
              // included, which is what the 'X == X' errors were.
              val th = TypeHierarchy.build(F, TypeHierarchy(nameMap = globalNameMap, typeMap = globalTypeMap, poset = GclResolver.libraryReporter.typeHierarchy.poset, aliases = HashSMap.empty), reporter)

              val tmembers = TypeInfo.Members(
                specVars = HashSMap.empty,
                vars = HashSMap.empty,
                specMethods = HashSMap.empty,
                methods = HashSMap.empty[String, Info.Method] + (fingerMethodAST_unresolved.sig.id.value ~> fingerMethodObj_unresolved),
                invariants = HashSMap.empty,
                refinements = HashSMap.empty)

              val to = TypeOutliner(th)
              val fingerMethodObj_outlined = to.outlineMembers(tmembers, adtScope, reporter).methods.values(0)

              val tc = TypeChecker(th, fqn, F, TypeChecker.ModeContext.Code, F)

              val methodScope = localScope
              val fingerMethodAST_resolved: AST.Stmt.Method = {
                val q1 = tc.checkMethod(methodScope, fingerMethodObj_outlined.ast, reporter)

                TypeChecker.checkMethodContractSequent(
                  strictAliasing = F, th = th, context = fqn, scope = adtScope,
                  isMutableContext = F, stmt = q1, reporter = reporter)
              }

              if (reporter.hasError) {
                reporter.printMessages()
              } else {

                {
                  val fingerMethodObj_resolved = fingerMethodObj_outlined(ast = fingerMethodAST_resolved)

                  replaceName(qualifiedName :+ indexTypeFingerprint, fingerMethodObj_resolved)
                }

                {
                  val objStms: ISZ[AST.Stmt] = obj.ast.stmts
                  assert (objStms.size == 3 && objStms(2) == fingerMethodAST_unresolved)

                  val objResolve = obj(ast = obj.ast(stmts = ops.ISZOps(objStms).slice(0, 1) :+ fingerMethodAST_resolved))

                  replaceName(qualifiedName, objResolve)
                }
              }
            }


            // import the subz fingerprint method
            val fname: ISZ[AST.Id] = for (n <- qualifiedName :+ indexTypeFingerprint) yield AST.Id(n, attr)
            arrayIndexInterpolateImports = arrayIndexInterpolateImports :+
              AST.Stmt.Import(importers = ISZ(AST.Stmt.Import.Importer(
                name = AST.Name(fname, attr), selectorOpt = None())), attr = attr)
          }

          val gclAnnexes = a.container.get.annexes.filter((a: Annex) => a.clause.isInstanceOf[GclSubclause]).map((a: Annex) => a.clause.asInstanceOf[GclSubclause])
          if (gclAnnexes.nonEmpty) {
            // (plan step 9d: a positioned error, not a halt)
            reportError(a.container.get.identifier.pos,
              s"A data invariant on the array type ${a.name} is not supported; put it on a record that holds the array", reporter)
          }

          return ta
        } // end ArrayType

        case b: BaseType =>
          val simpleName = b.simpleName

          val imports: ISZ[AST.Stmt.Import] = ISZ()

          val scope: Scope.Global = Scope.Global(packageName, imports, qualifiedTypeName)

          val slangName = GclResolverUtil.getSlangName(b, reporter)

          val ast: AST.Stmt.TypeAlias = {
            val _id = AST.Id(simpleName, attr)
            val typeParams: ISZ[TypeParam] = ISZ()
            // Named by the qualified slangName, not its last segment.  The scope this
            // alias is declared in carries no imports, so a bare `Z` or `S32` resolves
            // to nothing once TypeHierarchy.build re-resolves it -- and it does now
            // that the poset is built.  The fully qualified name is already to hand,
            // and is what the typedOpt below has always said.
            val tipe: AST.Type = AST.Type.Named(
              name = AST.Name(
                ids = for (n <- slangName) yield AST.Id(n, attr),
                attr = attr
              ),
              rTypeOpt = None(),
              typeArgs = ISZ(),
              attr = AST.TypedAttr(
                posOpt = posOpt,
                typedOpt = Some(AST.Typed.Name(
                  ids = slangName,
                  rTypeOpt = AST.Typed.noRType,
                  args = ISZ()
                ))
              )
            )

            AST.Stmt.TypeAlias(
              id = _id,
              typeParams = typeParams,
              tipe = tipe,
              attr = attr
            )
          }

          val ta = TypeInfo.TypeAlias(
            name = qualifiedTypeName,
            scope = scope,
            ast = ast)

          slangTypeToAadlType = slangTypeToAadlType + AST.Typed.Name(ids = b.classifier, rTypeOpt = AST.Typed.noRType, args = ISZ()) ~> qualifiedTypeName
          slangTypeToAadlType = slangTypeToAadlType + ta.tpe ~> qualifiedTypeName

          globalTypeMap = globalTypeMap + (qualifiedTypeName ~> ta)

          val gclAnnexes = b.container.get.annexes.filter((a: Annex) => a.clause.isInstanceOf[GclSubclause]).map((a: Annex) => a.clause.asInstanceOf[GclSubclause])
          if (gclAnnexes.nonEmpty) {
            reportError(b.container.get.identifier.pos, "GCL subclauses cannot be attached to Base Type definitions", reporter)
          }

          return ta

        case TODOType(ISZ("art", "Empty"), _, _) =>
          val adtAst: AST.Stmt.Adt =
            AST.Stmt.Adt(
              isRoot = F,
              isDatatype = T,
              isUnclonable = F,
              id = AST.Id("Empty", attr),
              typeParams = ISZ(),
              params = ISZ(),
              parents = ISZ(),
              stmts = ISZ(),
              annotations = ISZ(),
              attr = attr)
          val typeInfoAdt = TypeInfo.Adt(
            owner = ISZ("art"),
            outlined = F,
            contractOutlined = F,
            typeChecked = F,
            tpe = AST.Typed.Name(ISZ("art", "Empty"), AST.Typed.noRType, ISZ()),
            constructorTypeOpt = None(),
            constructorResOpt = None(),
            extractorTypeMap = Map.empty,
            extractorResOpt = None(),
            ancestors = ISZ(),
            specVars = HashSMap.empty,
            vars = HashSMap.empty,
            specMethods = HashSMap.empty,
            methods = HashSMap.empty,
            refinements = HashSMap.empty,
            invariants = HashSMap.empty,
            dataRefinements = ISZ(),
            scope = scope(ISZ("art"), globalImports(ISZ("art")), ISZ("art", "Empty")),
            ast = adtAst)

          globalTypeMap = globalTypeMap + (ISZ("art", "Empty") ~> typeInfoAdt)

          return typeInfoAdt

        case b: BitType =>
          return TODO_TYPE(b)
        case x =>
          return TODO_TYPE(x)
      }
    }

    def buildPackageInfo(packageName: ISZ[String], posOpt: Option[Position]): Info.Package = {
      assert(packageName.size == 1, s"TODO: only expecting a single package name segment: ${packageName}")

      if (!globalNameMap.contains(packageName)) {
        declareName(packageName(packageName.lastIndex), packageName, Info.Package(
          name = packageName,
          typedOpt = Some(AST.Typed.Package(name = packageName)),
          resOpt = Some(ResolvedInfo.Package(name = packageName, defPosOpt = None()))
        ), posOpt, reporter)
      }

      return globalNameMap.get(packageName).get.asInstanceOf[Info.Package]
    }

    def buildGumboLibrary(g: GclLib): Info.Object = {

      val packageName: ISZ[String] = g.containingPackage.name
      buildPackageInfo(packageName, g.posOpt)

      val adtQualifiedName: ISZ[String] = packageName :+ GUMBO__Library

      globalNameMap.get(adtQualifiedName) match {
        case Some(i: Info.Object) => return i
        case _ =>
      }

      val adtScope = scope(packageName, globalImports(packageName), adtQualifiedName)

      for (gclMethod <- g.methods) {
        val fqMethodName = (adtQualifiedName :+ gclMethod.sig.id.value)

        if (!globalNameMap.contains(fqMethodName)) {
          buildInfoMethod(gclMethod, adtQualifiedName, adtScope) match {
            case i: Info.Method =>
              resolvedBodyMethods = resolvedBodyMethods + (fqMethodName ~> i)
              declareName(gclMethod.sig.id.value, fqMethodName, i, i.posOpt, reporter)
            case i: Info.SpecMethod =>
              declareName(gclMethod.sig.id.value, fqMethodName, i, i.posOpt, reporter)
            case x =>
              halt(s"Infeasible: $x")
          }
        }
      }

      val objectInfo = Info.Object(
        owner = packageName,
        isSynthetic = F,
        scope = adtScope,
        outlined = F,
        contractOutlined = F,
        typeChecked = F,
        ast = AST.Stmt.Object(
          isApp = F,
          extNameOpt = None(),
          id = AST.Id(value = GUMBO__Library, attr = AST.Attr(g.attr.posOpt)),
          stmts = ISZ(),
          annotations = ISZ(),
          attr = AST.Attr(g.attr.posOpt)
        ),
        typedOpt = Some(AST.Typed.Object(owner = packageName, id = GUMBO__Library)),
        resOpt = Some(AST.ResolvedInfo.Object(name = adtQualifiedName, defPosOpt = None())),
        constructorRes = AST.ResolvedInfo.Method(
          isInObject = T,
          mode = AST.MethodMode.ObjectConstructor,
          typeParams = ISZ(),
          owner = packageName,
          id = GUMBO__Library,
          paramNames = ISZ(),
          tpeOpt = None(),
          reads = ISZ(),
          writes = ISZ(),
          defPosOpt = None()
        )
      )

      declareName(adtQualifiedName(adtQualifiedName.lastIndex), adtQualifiedName,
        objectInfo, g.attr.posOpt, reporter)

      return objectInfo
    }

    def buildInfoMethod(gclMethod: GclMethod, adtQualifiedName: ISZ[String], adtScope: Scope): Info = {

      val methodName = gclMethod.sig.id.value

      val posOpt = gclMethod.posOpt

      val qualifiedMethodName = adtQualifiedName :+ methodName

      val resolvedParams: ISZ[AST.Param] = for (p <- gclMethod.sig.params) yield
        p(tipe = resolveType(p.tipe, p.id.attr.posOpt))

      val resolvedReturnType = resolveType(gclMethod.sig.returnType, gclMethod.sig.id.attr.posOpt)

      val resolvedReturnTyped: AST.Typed = resolvedReturnType.attr.typedOpt.get

      val resolvedTypeParams = gclMethod.sig.typeParams
      assert(resolvedTypeParams.isEmpty, "Not handling type params yet")

      val resolvedMsig = AST.MethodSig(
        purity = gclMethod.sig.purity,
        annotations = ISZ(),
        id = gclMethod.sig.id,
        rTypeParams = ISZ(),
        typeParams = gclMethod.sig.typeParams,
        hasParams = resolvedParams.nonEmpty,
        params = resolvedParams,
        returnType = resolvedReturnType)

      val resolvedTypedFun = AST.Typed.Fun(
        purity = gclMethod.sig.purity,
        isByName = F,
        args = resolvedParams.map((p: AST.Param) => p.tipe.asInstanceOf[AST.Type.Named].attr.typedOpt.get),
        ret = resolvedReturnTyped)

      val resolvedInfoMethod = AST.ResolvedInfo.Method(
        isInObject = T,
        mode = AST.MethodMode.Method,
        typeParams = resolvedTypeParams.map((t: AST.TypeParam) => t.id.value),
        owner = adtQualifiedName,
        id = methodName,
        paramNames = resolvedParams.map((p: AST.Param) => p.id.value),
        tpeOpt = Some(resolvedTypedFun),
        reads = ISZ(),
        writes = ISZ(),
        defPosOpt = posOpt)

      val resolvedTypedMethod = AST.Typed.Method(
        isInObject = T,
        mode = AST.MethodMode.Method,
        typeParams = ISZ(),
        owner = adtQualifiedName,
        name = methodName,
        paramNames = resolvedParams.map((p: AST.Param) => p.id.value),
        tpe = resolvedTypedFun)


      val scopeNameMap: HashMap[String, Info] = {
        val entries: ISZ[(String, Info)] = resolvedParams.map((p: AST.Param) => {
          val paramTypeName = resolveType(p.tipe, posOpt)
          val typedOpt: Option[AST.Typed] = paramTypeName.attr.typedOpt

          val lv = Info.LocalVar(
            name = qualifiedMethodName :+ p.id.value,
            isVal = T,
            ast = AST.Id(value = p.id.value, attr = AST.Attr(posOpt = posOpt)),
            typedOpt = typedOpt, //
            initOpt = None(),
            resOpt = Some(AST.ResolvedInfo.LocalVar(
              context = qualifiedMethodName,
              scope = ResolvedInfo.LocalVar.Scope.Current,
              isSpec = F,
              isVal = T,
              id = p.id.value,
              defPosOpt = posOpt)
            )
          )
          (p.id.value, lv)
        })

        HashMap.empty[String, Info] ++ entries
      }

      val methodScope = Scope.Local(
        nameMap = scopeNameMap,
        typeMap = HashMap.empty,
        localThisOpt = None(),
        methodReturnOpt = Some(resolvedReturnTyped),
        indexMap = HashMap.empty,
        outerOpt = Some(adtScope)
      )

      gclMethod match {
        case g: GclSpecMethod =>

          val resolvedAttr = AST.ResolvedAttr(
            posOpt = g.method.attr.posOpt,
            resOpt = Some(resolvedInfoMethod),
            typedOpt = Some(resolvedTypedMethod))

          val resolvedAstMethod = AST.Stmt.SpecMethod(
            sig = resolvedMsig,
            attr = resolvedAttr)

          val infoSpecMethod = Info.SpecMethod(
            owner = adtQualifiedName,
            isInObject = T,
            scope = methodScope,
            ast = resolvedAstMethod)

          return infoSpecMethod

        case g: GclBodyMethod => {

          val resolvedAttr = AST.ResolvedAttr(
            posOpt = posOpt,
            resOpt = Some(resolvedInfoMethod),
            typedOpt = Some(resolvedTypedMethod))

          val resolvedAstMethod = AST.Stmt.Method(
            typeChecked = g.method.typeChecked,
            purity = g.method.purity,
            modifiers = g.method.modifiers,
            sig = resolvedMsig,
            mcontract = g.method.mcontract,
            bodyOpt = g.method.bodyOpt,
            attr = resolvedAttr)

          val infoMethod = Info.Method(
            owner = adtQualifiedName,
            isInObject = T,
            scope = methodScope,
            hasBody = T,
            ast = resolvedAstMethod
          )

          return infoMethod
        }
      }
    }

    def buildInfoObject(a: AadlThread): Info.Object = {

      val component = a.component
      val threadsName = a.classifier

      if (globalNameMap.contains(threadsName)) {
        return globalNameMap.get(threadsName).get.asInstanceOf[Info.Object]
      }

      val threadsOwner = ops.ISZOps(threadsName).dropRight(1)
      val currentName = threadsOwner
      val threadsPackageName = threadsOwner

      val threadsSimpleName = a.classifier(a.classifier.lastIndex)

      val threadsId = AST.Id(
        value = threadsSimpleName,
        attr = AST.Attr(component.identifier.pos))

      val posOpt = a.component.identifier.pos

      // build Slang package from AADL package
      buildPackageInfo(threadsOwner, posOpt)

      // enclosingName is the same as the packageName
      val threadsScope = scope(threadsOwner, globalImports(threadsOwner), threadsName)

      val gclAnnexes = component.annexes.filter((a: Annex) => a.clause.isInstanceOf[GclSubclause]).map((a: Annex) => a.clause.asInstanceOf[GclSubclause])

      if (gclAnnexes.size > 1) {
        reportError(a.component.identifier.pos, "Only a single GCL subclause is allowed per component type/implementation", reporter)
      }

      // treat stateVars as if they were features for Tipe
      val stateVars: ISZ[AadlPort] = gclAnnexes.flatMap((g: GclSubclause) => g.state.map((sv: GclStateVar) => {
        val aadlType = getAadlType(sv.classifier, aadlTypes, sv.posOpt, reporter)
        AadlDataPort(
          feature = FeatureEnd(
            identifier = Name(threadsName :+ sv.name, sv.posOpt),
            direction = Direction.Out,
            category = FeatureCategory.DataPort,
            classifier = Some(Classifier(sv.classifier)),
            properties = ISZ(),
            uriFrag = ""),
          featureGroupIds = ISZ(),
          direction = Direction.In,
          aadlType = aadlType)
      }))

      val features: ISZ[AadlPort] = a.getPorts()

      for (field <- features ++ stateVars) {
        val fieldId: String = field.identifier
        val fieldAadlType: AadlType = field match {
          case afd: AadlFeatureData => afd.aadlType
          case _ =>
            TypeUtil.EmptyType
        }

        val qualifiedFieldName = threadsName :+ fieldId

        val fieldResInfoOpt = Some[AST.ResolvedInfo](
          AST.ResolvedInfo.Var(isInObject = T, isSpec = F, isVal = F, owner = threadsName, id = fieldId, defPosOpt = None()))

        val fieldPosOpt = field.feature.identifier.pos

        val fieldType = resolveTypeH(fieldAadlType, fieldPosOpt)

        val infoVar = Info.Var(
          owner = threadsName,
          isInObject = T,
          scope = scope(
            packageName = threadsPackageName,
            imports = globalImports(threadsPackageName),
            enclosingName = threadsName),
          ast = AST.Stmt.Var(
            isSpec = F,
            isVal = F,
            id = AST.Id(value = fieldId, attr = AST.Attr(fieldPosOpt)),
            tipeOpt = Some(fieldType),
            initOpt = None(),
            annotations = ISZ(),
            attr = ResolvedAttr(posOpt = field.feature.identifier.pos, resOpt = fieldResInfoOpt,
              typedOpt = Some(fieldType.attr.typedOpt.get))
          )
        )

        declareName(fieldId, qualifiedFieldName, infoVar, field.feature.identifier.pos, reporter)
      }

      val methods: HashSMap[String, Info] = {

        val TYPE_VAR__STATE_VAR = "TYPE_VAR__STATE_VAR"

        def createUIFInfoMethod(methodName: String, typeParams: ISZ[AST.TypeParam], params: ISZ[AST.Param], returnType: AST.Type.Named, isInObject: B): Info.Method = {

          val methodAst: AST.Stmt.Method = {
            val methodSig = AST.MethodSig(
              purity = AST.Purity.Pure,
              annotations = ISZ(),
              id = AST.Id(methodName, AST.Attr(None())),
              rTypeParams = ISZ(),
              typeParams = typeParams,
              hasParams = params.nonEmpty,
              params = params,
              returnType = returnType
            )

            val typedFun = AST.Typed.Fun(
              purity = AST.Purity.Pure,
              isByName = F,
              args = params.map((m: AST.Param) => {
                val ids = m.tipe.asInstanceOf[AST.Type.Named].name.ids.map((i: AST.Id) => i.value)

                if (ids == ISZ(TYPE_VAR__STATE_VAR))
                  AST.Typed.TypeVar(id = TYPE_VAR__STATE_VAR, kind = AST.Typed.VarKind.Immutable)
                else
                  AST.Typed.Name(ids = ids, rTypeOpt = AST.Typed.noRType, args = ISZ())
              }),
              ret = AST.Typed.Name(ids = returnType.name.ids.map((m: AST.Id) => m.value), rTypeOpt = AST.Typed.noRType, args = ISZ())
            )

            val rInfoMethod = AST.ResolvedInfo.Method(
              isInObject = isInObject,
              mode = AST.MethodMode.Method,
              typeParams = typeParams.map((t: AST.TypeParam) => t.id.value),
              owner = threadsName,
              id = methodName,
              paramNames = params.map((m: AST.Param) => m.id.value),
              tpeOpt = Some(typedFun),
              reads = ISZ(),
              writes = ISZ(),
              defPosOpt = None()
            )

            val typedMethod = AST.Typed.Method(
              isInObject = isInObject,
              mode = AST.MethodMode.Method,
              typeParams = typeParams.map((t: AST.TypeParam) => t.id.value),
              owner = threadsName,
              name = methodName,
              paramNames = params.map((m: AST.Param) => m.id.value),
              tpe = typedFun
            )

            AST.Stmt.Method(
              typeChecked = F,
              purity = AST.Purity.Pure,
              modifiers = ISZ(),
              sig = methodSig,
              mcontract = AST.MethodContract.Simple.empty,
              bodyOpt = None(),
              attr = AST.ResolvedAttr(posOpt = None(), resOpt = Some(rInfoMethod), typedOpt = Some(typedMethod))
            )
          }

          return Info.Method(
            owner = threadsName,
            isInObject = isInObject,
            scope = scope(
              packageName = threadsPackageName,
              imports = threadsScope.imports,
              enclosingName = threadsName),
            hasBody = F,
            ast = methodAst
          )
        }

        def toName(x: ISZ[String]): AST.Name = {
          return AST.Name(
            ids = x.map((m: String) => AST.Id(value = m, attr = AST.Attr(None()))),
            attr = AST.Attr(None()))
        }

        val expType = AST.Type.Named(
          name = toName(ISZ("org", "sireum", "lang", "ast", "Exp")),
          rTypeOpt = None(),
          typeArgs = ISZ(),
          attr = AST.TypedAttr(
            posOpt = None(),
            typedOpt = Some(AST.Typed.Name(ids = ISZ("org", "sireum", "lang", "ast", "Exp"), rTypeOpt = AST.Typed.noRType, args = ISZ()))
          )
        )

        val boolType = AST.Type.Named(
          name = toName(ISZ("org", "sireum", "B")),
          rTypeOpt = None(),
          typeArgs = ISZ(),
          attr = AST.TypedAttr(
            posOpt = None(),
            typedOpt = Some(AST.Typed.Name(ids = ISZ("org", "sireum", "B"), rTypeOpt = AST.Typed.noRType, args = ISZ()))
          ))

        val portParam = AST.Param(
          isHidden = F,
          id = AST.Id("port", AST.Attr(None())),
          tipe = expType
        )


        val genericType = AST.TypeParam(AST.Id(TYPE_VAR__STATE_VAR, AST.Attr(None())), AST.Typed.VarKind.Immutable)
        val genericPortParam = AST.Param(
          isHidden = F,
          id = AST.Id("port", AST.Attr(None())),
          tipe = AST.Type.Named(
            name = toName(ISZ(TYPE_VAR__STATE_VAR)),
            rTypeOpt = None(),
            typeArgs = ISZ(),
            attr = AST.TypedAttr(
              posOpt = None(),
              typedOpt = Some(AST.Typed.TypeVar(id = TYPE_VAR__STATE_VAR, kind = AST.Typed.VarKind.Immutable))
            )
          )
        )
        val genericValueParam = AST.Param(
          isHidden = F,
          id = AST.Id("value", AST.Attr(None())),
          tipe = AST.Type.Named(
            name = toName(ISZ(TYPE_VAR__STATE_VAR)),
            rTypeOpt = None(),
            typeArgs = ISZ(),
            attr = AST.TypedAttr(
              posOpt = None(),
              typedOpt = Some(AST.Typed.TypeVar(id = TYPE_VAR__STATE_VAR, kind = AST.Typed.VarKind.Immutable))
            )
          )
        )

        var _methods: HashSMap[String, Info] = HashSMap.empty
        val sigs = ISZ[(String, ISZ[AST.TypeParam], ISZ[AST.Param], AST.Type.Named)](
          (uif__HasEvent, ISZ(genericType), ISZ[AST.Param](genericPortParam), boolType),
          (uif__MaySend, ISZ(), ISZ[AST.Param](portParam), boolType),
          (uif__NoSend, ISZ(genericType), ISZ[AST.Param](genericPortParam), boolType),
          (uif__MustSend, ISZ(genericType), ISZ[AST.Param](genericPortParam), boolType),
          (uif__MustSendWithExpectedValue, ISZ(genericType), ISZ[AST.Param](genericPortParam, genericValueParam), boolType),
        )

        for (sig <- sigs) {
          _methods = _methods + sig._1 ~> createUIFInfoMethod(
            methodName = sig._1,
            typeParams = sig._2,
            params = sig._3,
            returnType = sig._4,
            isInObject = T)
        }

        val specDefs: ISZ[(String, Info)] = gclAnnexes.flatMap((g: GclSubclause) =>
          g.methods.map((gclMethod: GclMethod) => {

            val fqMethodName = threadsName :+ gclMethod.sig.id.value

            buildInfoMethod(gclMethod, threadsName, threadsScope) match {
              case i: Info.Method =>
                resolvedBodyMethods = resolvedBodyMethods + (fqMethodName ~> i)
                (gclMethod.sig.id.value, i)
              case i: Info.SpecMethod =>
                (gclMethod.sig.id.value, i)
              case x =>
                halt(s"Infeasible: $x")
            }
          }))

        _methods ++ specDefs
      }

      for (m <- methods.values) {
        declareName(
          entity = "method",
          name = m.name,
          info = m,
          posOpt = m.posOpt,
          reporter = reporter)
      }

      val infoObject = Info.Object(
        owner = threadsOwner,
        isSynthetic = F,
        scope = threadsScope,
        outlined = T,
        contractOutlined = T,
        typeChecked = T,
        ast = AST.Stmt.Object(
          isApp = F,
          extNameOpt = None(),
          id = threadsId,
          stmts = ISZ(), // TODO add fields and methods?
          annotations = ISZ(),
          attr = AST.Attr(component.identifier.pos)),
        typedOpt = Some(AST.Typed.Object(currentName, threadsSimpleName)),
        resOpt = Some(AST.ResolvedInfo.Object(threadsName, None())),
        constructorRes = AST.ResolvedInfo.Method(F, AST.MethodMode.ObjectConstructor, ISZ(), threadsName, threadsSimpleName, ISZ(), None(), ISZ(), ISZ(), None())
      )

      declareName(
        entity = "object",
        name = threadsName,
        info = infoObject,
        posOpt = infoObject.posOpt,
        reporter = reporter)

      return infoObject
    }

    def buildInfoObjectForSystem(a: AadlSystem): Info.Object = {

      val component = a.component
      val sysName = a.classifier

      if (globalNameMap.contains(sysName)) {
        return globalNameMap.get(sysName).get.asInstanceOf[Info.Object]
      }

      val sysOwner = ops.ISZOps(sysName).dropRight(1)
      val sysSimpleName = a.classifier(a.classifier.lastIndex)

      val sysId = AST.Id(
        value = sysSimpleName,
        attr = AST.Attr(component.identifier.pos))

      val posOpt = a.component.identifier.pos

      buildPackageInfo(sysOwner, posOpt)

      val sysScope = scope(sysOwner, globalImports(sysOwner), sysName)

      val gclAnnexes = component.annexes.filter((ann: Annex) => ann.clause.isInstanceOf[GclSubclause]).map((ann: Annex) => ann.clause.asInstanceOf[GclSubclause])

      val methods: HashSMap[String, Info] = {
        // Register the GUMBO uninterpreted predicates (HasEvent/MustSend/NoSend/...)
        // in the system's scope too, so composition property bindings can reference
        // them (e.g. HasEvent(<port alias>) as a presence guard). Mirrors the same
        // registration done for threads in buildInfoObject.
        val TYPE_VAR__STATE_VAR = "TYPE_VAR__STATE_VAR"

        def sysToName(x: ISZ[String]): AST.Name = {
          return AST.Name(
            ids = x.map((m: String) => AST.Id(value = m, attr = AST.Attr(None()))),
            attr = AST.Attr(None()))
        }

        val boolType = AST.Type.Named(
          name = sysToName(ISZ("org", "sireum", "B")), rTypeOpt = None(), typeArgs = ISZ(),
          attr = AST.TypedAttr(posOpt = None(),
            typedOpt = Some(AST.Typed.Name(ids = ISZ("org", "sireum", "B"), rTypeOpt = AST.Typed.noRType, args = ISZ()))))

        val expType = AST.Type.Named(
          name = sysToName(ISZ("org", "sireum", "lang", "ast", "Exp")), rTypeOpt = None(), typeArgs = ISZ(),
          attr = AST.TypedAttr(posOpt = None(),
            typedOpt = Some(AST.Typed.Name(ids = ISZ("org", "sireum", "lang", "ast", "Exp"), rTypeOpt = AST.Typed.noRType, args = ISZ()))))

        val portParam = AST.Param(isHidden = F, id = AST.Id("port", AST.Attr(None())), tipe = expType)

        val genericType = AST.TypeParam(AST.Id(TYPE_VAR__STATE_VAR, AST.Attr(None())), AST.Typed.VarKind.Immutable)
        val genericPortParam = AST.Param(isHidden = F, id = AST.Id("port", AST.Attr(None())),
          tipe = AST.Type.Named(name = sysToName(ISZ(TYPE_VAR__STATE_VAR)), rTypeOpt = None(), typeArgs = ISZ(),
            attr = AST.TypedAttr(posOpt = None(), typedOpt = Some(AST.Typed.TypeVar(id = TYPE_VAR__STATE_VAR, kind = AST.Typed.VarKind.Immutable)))))
        val genericValueParam = AST.Param(isHidden = F, id = AST.Id("value", AST.Attr(None())),
          tipe = AST.Type.Named(name = sysToName(ISZ(TYPE_VAR__STATE_VAR)), rTypeOpt = None(), typeArgs = ISZ(),
            attr = AST.TypedAttr(posOpt = None(), typedOpt = Some(AST.Typed.TypeVar(id = TYPE_VAR__STATE_VAR, kind = AST.Typed.VarKind.Immutable)))))

        def sysMkUif(methodName: String, typeParams: ISZ[AST.TypeParam], params: ISZ[AST.Param], returnType: AST.Type.Named, isInObject: B): Info.Method = {
          val methodAst: AST.Stmt.Method = {
            val methodSig = AST.MethodSig(
              purity = AST.Purity.Pure, annotations = ISZ(), id = AST.Id(methodName, AST.Attr(None())),
              rTypeParams = ISZ(), typeParams = typeParams, hasParams = params.nonEmpty, params = params, returnType = returnType)
            val typedFun = AST.Typed.Fun(
              purity = AST.Purity.Pure, isByName = F,
              args = params.map((m: AST.Param) => {
                val ids = m.tipe.asInstanceOf[AST.Type.Named].name.ids.map((i: AST.Id) => i.value)
                if (ids == ISZ(TYPE_VAR__STATE_VAR)) AST.Typed.TypeVar(id = TYPE_VAR__STATE_VAR, kind = AST.Typed.VarKind.Immutable)
                else AST.Typed.Name(ids = ids, rTypeOpt = AST.Typed.noRType, args = ISZ())
              }),
              ret = AST.Typed.Name(ids = returnType.name.ids.map((m: AST.Id) => m.value), rTypeOpt = AST.Typed.noRType, args = ISZ()))
            val rInfoMethod = AST.ResolvedInfo.Method(
              isInObject = isInObject, mode = AST.MethodMode.Method,
              typeParams = typeParams.map((t: AST.TypeParam) => t.id.value),
              owner = sysName, id = methodName, paramNames = params.map((m: AST.Param) => m.id.value),
              tpeOpt = Some(typedFun), reads = ISZ(), writes = ISZ(), defPosOpt = None())
            val typedMethod = AST.Typed.Method(
              isInObject = isInObject, mode = AST.MethodMode.Method,
              typeParams = typeParams.map((t: AST.TypeParam) => t.id.value),
              owner = sysName, name = methodName, paramNames = params.map((m: AST.Param) => m.id.value), tpe = typedFun)
            AST.Stmt.Method(
              typeChecked = F, purity = AST.Purity.Pure, modifiers = ISZ(), sig = methodSig,
              mcontract = AST.MethodContract.Simple.empty, bodyOpt = None(),
              attr = AST.ResolvedAttr(posOpt = None(), resOpt = Some(rInfoMethod), typedOpt = Some(typedMethod)))
          }
          return Info.Method(
            owner = sysName, isInObject = isInObject,
            scope = scope(packageName = sysOwner, imports = sysScope.imports, enclosingName = sysName),
            hasBody = F, ast = methodAst)
        }

        var _methods: HashSMap[String, Info] = HashSMap.empty
        val sigs = ISZ[(String, ISZ[AST.TypeParam], ISZ[AST.Param], AST.Type.Named)](
          (uif__HasEvent, ISZ(genericType), ISZ[AST.Param](genericPortParam), boolType),
          (uif__MaySend, ISZ(), ISZ[AST.Param](portParam), boolType),
          (uif__NoSend, ISZ(genericType), ISZ[AST.Param](genericPortParam), boolType),
          (uif__MustSend, ISZ(genericType), ISZ[AST.Param](genericPortParam), boolType),
          (uif__MustSendWithExpectedValue, ISZ(genericType), ISZ[AST.Param](genericPortParam, genericValueParam), boolType),
        )
        for (sig <- sigs) {
          _methods = _methods + sig._1 ~> sysMkUif(
            methodName = sig._1, typeParams = sig._2, params = sig._3, returnType = sig._4, isInObject = T)
        }

        val specDefs: ISZ[(String, Info)] = gclAnnexes.flatMap((g: GclSubclause) =>
          g.methods.map((gclMethod: GclMethod) => {

            val fqMethodName = sysName :+ gclMethod.sig.id.value

            buildInfoMethod(gclMethod, sysName, sysScope) match {
              case i: Info.Method =>
                resolvedBodyMethods = resolvedBodyMethods + (fqMethodName ~> i)
                (gclMethod.sig.id.value, i)
              case i: Info.SpecMethod =>
                (gclMethod.sig.id.value, i)
              case x =>
                halt(s"Infeasible: $x")
            }
          }))

        _methods ++ specDefs
      }

      for (m <- methods.values) {
        declareName(
          entity = "method",
          name = m.name,
          info = m,
          posOpt = m.posOpt,
          reporter = reporter)
      }

      // Declare port aliases as vars so composition property assertions can
      // reference them. A system may declare several compositions; aliases with
      // the same name must agree across them (they share the system's namespace).
      val sysPackageName = sysOwner
      val sysInstancePath = a.component.identifier.name
      // An element's path for messages, as a composition writes it: relative to the system (`p1.t`), without the
      // instance's own path (`sys_impl_Instance`); whole if it is not inside this system
      @strictpure def pathInSystem(elementPath: ISZ[String]): String =
        if (elementPath.size > sysInstancePath.size && ops.ISZOps(elementPath).take(sysInstancePath.size) == sysInstancePath)
          st"${(ops.ISZOps(elementPath).drop(sysInstancePath.size), ".")}".render
        else st"${(elementPath, ".")}".render
      // Cross-composition alias consistency: an alias name reused across two
      // compositions of the same system must resolve to the same element. A
      // composition is free to bind a *different* name to a different element,
      // but it may not rebind an existing name to something else -- that would
      // silently break property fragments copied between compositions. Applies to
      // every alias kind (component/port/state-var), which share one namespace.
      // Within-composition uniqueness is enforced separately (validateSchemaLabels);
      // duplicates inside a single composition are skipped here so that check owns
      // their message.
      var crossCompAliasTargets: Map[String, (String, ISZ[String])] = Map.empty
      def checkCrossCompositionAlias(name: String, compId: String, target: ISZ[String], aliasPosOpt: Option[Position]): Unit = {
        crossCompAliasTargets.get(name) match {
          case Some((originComp, originTarget)) =>
            if (originComp != compId && originTarget != target) {
              reportError(aliasPosOpt, s"Alias '$name' in composition '$compId' refers to ${pathInSystem(target)}, but composition '$originComp' binds it to ${pathInSystem(originTarget)}; an alias reused across compositions must refer to the same element (bind a different element under a different name)", reporter)
            }
          case _ =>
            crossCompAliasTargets = crossCompAliasTargets + name ~> ((compId, target))
        }
      }
      // Declares a port or state-variable alias as a var of the system, once: a var already declared under its
      // name is the same alias in another composition (checkCrossCompositionAlias checks that they agree). Any
      // other declaration of that name, such as one of the system's GUMBO functions (declared above), clashes with
      // the alias and is an error: property expressions would resolve the name to it. aliasTypeOpt, the alias's
      // AADL type (None for an event port, which has no payload), is recorded in compositionAliasTypes, for
      // visitPropertyBinding's rewriter, only for an alias that is declared (plan step 30).
      def declareSystemAlias(name: String, compId: String, info: Info.Var, aliasTypeOpt: Option[AadlType], aliasPosOpt: Option[Position]): Unit = {
        val qualifiedName = sysName :+ name
        globalNameMap.get(qualifiedName) match {
          case Some(_: Info.Var) =>
          case Some(_) =>
            reportError(aliasPosOpt, st"Alias '$name' in composition '$compId' has the name of another declaration of system ${(sysName, "::")}, such as one of its GUMBO functions; give the alias a different name".render, reporter)
            return
          case _ =>
            declareName(name, qualifiedName, info, aliasPosOpt, reporter)
        }
        aliasTypeOpt match {
          case Some(t) =>
            val types: Map[String, AadlType] = compositionAliasTypes.get(sysName) match {
              case Some(m) => m
              case _ => Map.empty
            }
            if (!types.contains(name)) {
              compositionAliasTypes = compositionAliasTypes + sysName ~> (types + name ~> t)
            }
          case _ =>
        }
      }
      // this system's component aliases, by name: each one's instance path (a name's first binding; another is
      // an error, checkCrossCompositionAlias). A port or state-variable alias path may start with one of them.
      // Another system's component aliases are not this system's names, though they may be spelled the same
      // (plan step 31)
      var componentAliasPaths: Map[String, IdPath] = Map.empty
      for (gclSubclause <- gclAnnexes) {
        for (comp <- gclSubclause.compositions) {
            for (ca <- comp.componentAliases) {
              val fullComponentPath = sysInstancePath ++ ca.componentPath.name
              symbolTable.componentMap.get(fullComponentPath) match {
                case Some(_) =>
                  checkCrossCompositionAlias(ca.name, comp.id, fullComponentPath, ca.posOpt)
                  if (!componentAliasPaths.contains(ca.name)) {
                    componentAliasPaths = componentAliasPaths + ca.name ~> fullComponentPath
                  }
                case _ =>
                  reportError(ca.posOpt, s"Component alias '${ca.name}' does not resolve to a valid component at path ${pathInSystem(fullComponentPath)}", reporter)
              }
            }

            for (pa <- comp.portAliases) {
              val pathSegments = pa.portPath.name
              if (pathSegments.size >= 2) {
                val componentRef = pathSegments(0)
                val portName = pathSegments(pathSegments.size - 1)
                val middleSegments: ISZ[String] = if (pathSegments.size > 2) ops.ISZOps(pathSegments).slice(1, pathSegments.size - 1) else ISZ()

                val fullFeaturePath: ISZ[String] = componentAliasPaths.get(componentRef) match {
                  case Some(fullPath) => fullPath ++ middleSegments :+ portName
                  case _ => sysInstancePath ++ ISZ(componentRef) ++ middleSegments :+ portName
                }
                checkCrossCompositionAlias(pa.name, comp.id, fullFeaturePath, pa.posOpt)
                symbolTable.featureMap.get(fullFeaturePath) match {
                  case Some(port: AadlPort) =>
                    // event / event-data ports carry an optional payload; record the
                    // alias, in the system's entry, so its property bindings unwrap bare
                    // payload references (.get)
                    if (port.isInstanceOf[AadlEventPort] || port.isInstanceOf[AadlEventDataPort]) {
                      optionalCompositionAliases = optionalCompositionAliases +
                        sysName ~> (optionalCompositionAliases.getOrElse(sysName, Set.empty[String]) + pa.name)
                      if (port.direction == Direction.Out) {
                        outgoingCompositionAliasPorts = outgoingCompositionAliasPorts +
                          sysName ~> (outgoingCompositionAliasPorts.getOrElse(sysName, Map.empty[String, AadlPort]) + pa.name ~> port)
                      }
                    }
                    // an event port carries no payload: its alias has no type for the rewriter
                    val aliasTypeOpt: Option[AadlType] = port match {
                      case afd: AadlFeatureData => Some(afd.aadlType)
                      case _ => None()
                    }
                    val fieldAadlType: AadlType = aliasTypeOpt match {
                      case Some(t) => t
                      case _ => TypeUtil.EmptyType
                    }

                    val fieldResInfoOpt = Some[AST.ResolvedInfo](
                      AST.ResolvedInfo.Var(isInObject = T, isSpec = F, isVal = F, owner = sysName, id = pa.name, defPosOpt = None()))

                    val fieldType = resolveTypeH(fieldAadlType, pa.posOpt)

                    val infoVar = Info.Var(
                      owner = sysName,
                      isInObject = T,
                      scope = scope(
                        packageName = sysPackageName,
                        imports = globalImports(sysPackageName),
                        enclosingName = sysName),
                      ast = AST.Stmt.Var(
                        isSpec = F,
                        isVal = F,
                        id = AST.Id(value = pa.name, attr = AST.Attr(pa.posOpt)),
                        tipeOpt = Some(fieldType),
                        initOpt = None(),
                        annotations = ISZ(),
                        attr = ResolvedAttr(posOpt = pa.posOpt, resOpt = fieldResInfoOpt,
                          typedOpt = Some(fieldType.attr.typedOpt.get))
                      )
                    )

                    // identical aliases may be shared by several compositions
                    declareSystemAlias(name = pa.name, compId = comp.id, info = infoVar, aliasTypeOpt = aliasTypeOpt, aliasPosOpt = pa.posOpt)

                  case _ =>
                    reportError(pa.posOpt, s"Could not resolve port alias '${pa.name}' to a port at path ${pathInSystem(fullFeaturePath)}", reporter)
                }
              } else {
                reportError(pa.posOpt, s"Port alias '${pa.name}' path must have at least two segments (component.port)", reporter)
              }
            }

            for (sva <- comp.stateVarAliases) {
              val pathSegments = sva.stateVarPath.name
              if (pathSegments.size >= 2) {
                val componentRef = pathSegments(0)
                val stateVarName = pathSegments(pathSegments.size - 1)
                val middleSegments: ISZ[String] = if (pathSegments.size > 2) ops.ISZOps(pathSegments).slice(1, pathSegments.size - 1) else ISZ()

                val fullComponentPath: ISZ[String] = componentAliasPaths.get(componentRef) match {
                  case Some(fullPath) => fullPath ++ middleSegments
                  case _ => sysInstancePath ++ ISZ(componentRef) ++ middleSegments
                }
                checkCrossCompositionAlias(sva.name, comp.id, fullComponentPath :+ stateVarName, sva.posOpt)
                symbolTable.componentMap.get(fullComponentPath) match {
                  case Some(targetComponent) =>
                    val gclSubclauses = targetComponent.component.annexes
                      .filter((ann: Annex) => ann.clause.isInstanceOf[GclSubclause])
                      .map((ann: Annex) => ann.clause.asInstanceOf[GclSubclause])

                    val stateVarOpt: Option[GclStateVar] = {
                      var found: Option[GclStateVar] = None()
                      for (gs <- gclSubclauses if found.isEmpty) {
                        for (sv <- gs.state if sv.name == stateVarName && found.isEmpty) {
                          found = Some(sv)
                        }
                      }
                      found
                    }

                    stateVarOpt match {
                      case Some(sv) =>
                        val fieldAadlType = getAadlType(sv.classifier, aadlTypes, sva.posOpt, reporter)

                        val fieldResInfoOpt = Some[AST.ResolvedInfo](
                          AST.ResolvedInfo.Var(isInObject = T, isSpec = F, isVal = F, owner = sysName, id = sva.name, defPosOpt = None()))

                        val fieldType = resolveTypeH(fieldAadlType, sva.posOpt)

                        val infoVar = Info.Var(
                          owner = sysName,
                          isInObject = T,
                          scope = scope(
                            packageName = sysPackageName,
                            imports = globalImports(sysPackageName),
                            enclosingName = sysName),
                          ast = AST.Stmt.Var(
                            isSpec = F,
                            isVal = F,
                            id = AST.Id(value = sva.name, attr = AST.Attr(sva.posOpt)),
                            tipeOpt = Some(fieldType),
                            initOpt = None(),
                            annotations = ISZ(),
                            attr = ResolvedAttr(posOpt = sva.posOpt, resOpt = fieldResInfoOpt,
                              typedOpt = Some(fieldType.attr.typedOpt.get))
                          )
                        )

                        // identical aliases may be shared by several compositions
                        declareSystemAlias(name = sva.name, compId = comp.id, info = infoVar, aliasTypeOpt = Some(fieldAadlType),
                          aliasPosOpt = sva.posOpt)

                      case _ =>
                        reportError(sva.posOpt, s"Could not find state variable '${stateVarName}' on component at path ${pathInSystem(fullComponentPath)}", reporter)
                    }

                  case _ =>
                    reportError(sva.posOpt, s"Could not resolve state var alias '${sva.name}' to a component at path ${pathInSystem(fullComponentPath)}", reporter)
                }
              } else {
                reportError(sva.posOpt, s"State var alias '${sva.name}' path must have at least two segments (component.statevar)", reporter)
              }
            }
        }
      }
      if (a.path == symbolTable.rootSystem.path) {
        resolvedComponentAliasMap = componentAliasPaths
      }

      val infoObject = Info.Object(
        owner = sysOwner,
        isSynthetic = F,
        scope = sysScope,
        outlined = T,
        contractOutlined = T,
        typeChecked = T,
        ast = AST.Stmt.Object(
          isApp = F,
          extNameOpt = None(),
          id = sysId,
          stmts = ISZ(),
          annotations = ISZ(),
          attr = AST.Attr(component.identifier.pos)),
        typedOpt = Some(AST.Typed.Object(sysOwner, sysSimpleName)),
        resOpt = Some(AST.ResolvedInfo.Object(sysName, None())),
        constructorRes = AST.ResolvedInfo.Method(F, AST.MethodMode.ObjectConstructor, ISZ(), sysName, sysSimpleName, ISZ(), None(), ISZ(), ISZ(), None())
      )

      declareName(
        entity = "object",
        name = sysName,
        info = infoObject,
        posOpt = infoObject.posOpt,
        reporter = reporter)

      return infoObject
    }

    def buildAdtTypeInfo(a: AadlData): TypeInfo.Adt = {

      val adtQualifiedName = a.classifier

      if (globalTypeMap.contains(adtQualifiedName)) {
        return globalTypeMap.get(adtQualifiedName).get.asInstanceOf[TypeInfo.Adt]
      }

      val simpleName = a.classifier(a.classifier.lastIndex)
      val packageName = ops.ISZOps(adtQualifiedName).dropRight(1)
      assert(packageName.nonEmpty)

      val posOpt = a.component.identifier.pos

      // enclosingName is the same as the packageName
      val adtScope = scope(packageName, globalImports(packageName), packageName)

      var paramVars = HashSMap.empty[String, Info.Var]
      var constructorParamVars = ISZ[String]()
      val extractParamVars = ISZ[String]() // always empty as there are no @hidden params in AADL

      val gclAnnexes = a.component.annexes.filter((a: Annex) => a.clause.isInstanceOf[GclSubclause]).map((a: Annex) => a.clause.asInstanceOf[GclSubclause])

      if (gclAnnexes.size > 1) {
        reportError(a.component.identifier.pos, "Only a single GCL subclause is allowed per component type/implementation", reporter)
      } else if (gclAnnexes.nonEmpty) {
        if (gclAnnexes(0).state.nonEmpty) {
          reportError(a.component.identifier.pos, s"Not expecting a data component to have state vars", reporter)
        }
        if (gclAnnexes(0).methods.nonEmpty) {
          reportError(a.component.identifier.pos, s"Not expecting a data component to have GUMBO methods", reporter)
        }
        if (gclAnnexes(0).initializes.nonEmpty) {
          reportError(a.component.identifier.pos, s"Not expecting a data component to have initialize clauses", reporter)
        }
        if (gclAnnexes(0).integration.nonEmpty) {
          reportError(a.component.identifier.pos, s"Not expecting a data component to have integration clauses", reporter)
        }
        if (gclAnnexes(0).compute.nonEmpty) {
          reportError(a.component.identifier.pos, s"Not expecting a data component to have compute clauses", reporter)
        }
        if (gclAnnexes(0).invariants.isEmpty) {
          reportError(a.component.identifier.pos, s"Expected a datatype invariant", reporter)
        }
      }

      val features: ISZ[AadlPort] = {
        // treat aadl data subcomponents as if they were features for Tipe
        a.subComponents.map((sc: AadlComponent) => {
          val aadlType = aadlTypes.typeMap.get(sc.component.classifier.get.name).get
          AadlDataPort(feature = FeatureEnd(
            identifier = Name(sc.path, sc.component.identifier.pos),
            direction = Direction.Out,
            category = FeatureCategory.DataPort,
            classifier = sc.component.classifier,
            properties = ISZ(),
            uriFrag = ""),
            featureGroupIds = ISZ(),
            direction = Direction.Out,
            aadlType = aadlType)
        })
      }

      var adtParams: ISZ[AST.AdtParam] = ISZ()
      for (param <- features) {
        val paramId: String = param.identifier
        val paramType: AadlType = param match {
          case afd: AadlFeatureData => afd.aadlType
          case _ =>
            TypeUtil.EmptyType
        }

        constructorParamVars = constructorParamVars :+ paramId

        if (paramVars.contains(paramId)) {
          val prev: String = paramVars.get(paramId).get.posOpt match {
            case Some(p) => s". Previously declared at [${p.beginLine},${p.beginColumn}]"
            case _ => ""
          }
          val msg = s"Cannot redeclare feature '$paramId'${prev}"
          reportError(param.feature.identifier.pos, msg, reporter)
        }

        val paramResInfoOpt = Some[AST.ResolvedInfo](
          AST.ResolvedInfo.Var(isInObject = F, isSpec = F, isVal = T, owner = adtQualifiedName, id = paramId, defPosOpt = None()))

        val typedOpt: Option[AST.Typed] = resolveTypeH(paramType, None()).attr.typedOpt

        val varTypeId = AST.Id(value = paramType.name, attr = AST.Attr(None()))
        val varTypeName = AST.Type.Named(
          name = AST.Name(ids = ISZ(varTypeId), attr = AST.Attr(None())),
          rTypeOpt = None(),
          typeArgs = ISZ(),
          attr = AST.TypedAttr(posOpt = None(), typedOpt = None())
        )

        paramVars = paramVars + paramId ~> Info.Var(
          owner = adtQualifiedName,
          isInObject = F,
          scope = adtScope,
          ast = AST.Stmt.Var(
            isSpec = F,
            isVal = T,
            id = AST.Id(value = paramId, attr = AST.Attr(None())),
            tipeOpt = Some(varTypeName),
            initOpt = None(),
            annotations = ISZ(),
            attr = ResolvedAttr(posOpt = param.feature.identifier.pos, resOpt = paramResInfoOpt, typedOpt = typedOpt)
          )
        )

        { // build adt param
          val paramResolvedType: TypeInfo = buildTypeInfo(paramType, param.feature.identifier.pos)

          val tipeName: AST.Name = AST.Name(
            ids = paramResolvedType.name.map((m: String) => AST.Id(m, AST.Attr(None()))),
            attr = AST.Attr(None()))

          val typedAttr = AST.TypedAttr(
            posOpt = None(),
            typedOpt = Some(AST.Typed.Name(
              ids = paramResolvedType.name,
              rTypeOpt = AST.Typed.noRType,
              args = ISZ()
            )))

          adtParams = adtParams :+ AST.AdtParam(
            isHidden = F,
            isVal = F,
            id = AST.Id(value = paramId, attr = AST.Attr(None())),
            tipe = AST.Type.Named(
              name = tipeName,
              rTypeOpt = None(),
              typeArgs = ISZ(),
              attr = typedAttr
            )
          )
        }
      }

      val methods: HashSMap[String, Info.Method] = HashSMap.empty

      val constructorInfo: (Option[AST.Typed], Option[AST.ResolvedInfo]) = {

        val tpeFun = AST.Typed.Fun(
          purity = AST.Purity.Pure,
          isByName = F,
          args = a.subComponents.map((sc: AadlComponent) => {
            val aadlType = aadlTypes.typeMap.get(sc.component.classifier.get.name).get
            resolveTypeH(aadlType, None()).attr.typedOpt.get
          }),
          ret = AST.Typed.Name(ids = adtQualifiedName, rTypeOpt = AST.Typed.noRType, args = ISZ())
        )
        val constructorTypeOpt: Option[AST.Typed] = Some(
          AST.Typed.Method(
            isInObject = T,
            mode = AST.MethodMode.Constructor,
            typeParams = ISZ(),
            owner = packageName,
            name = simpleName,
            paramNames = a.subComponents.map((s: AadlComponent) => s.identifier),
            tpe = tpeFun)
        )
        val constructorResOpt: Option[AST.ResolvedInfo] = Some(
          AST.ResolvedInfo.Method(
            isInObject = T,
            mode = AST.MethodMode.Constructor,
            typeParams = ISZ(),
            owner = packageName,
            id = simpleName,
            paramNames = a.subComponents.map((s: AadlComponent) => s.identifier),
            tpeOpt = Some(tpeFun),
            reads = ISZ(),
            writes = ISZ(),
            defPosOpt = None())
        )
        (constructorTypeOpt, constructorResOpt)
      }

      val extractorTypeMap: Map[String, AST.Typed] = Map.empty
      val extractorResOpt: Option[AST.ResolvedInfo] = None()
      val ancestors: ISZ[AST.Typed.Name] = ISZ()
      val specVars: HashSMap[String, Info.SpecVar] = HashSMap.empty

      val specMethods: HashSMap[String, Info.SpecMethod] = HashSMap.empty
      val refinements: HashSMap[String, TypeInfo.Name] = HashSMap.empty
      val invariants: HashSMap[String, Info.Inv] = HashSMap.empty
      val dataRefinements: ISZ[AST.Stmt.DataRefinement] = ISZ()

      val tpe: AST.Typed.Name = {
        val ids: ISZ[String] = adtQualifiedName
        val args: ISZ[AST.Typed] = ISZ()
        AST.Typed.Name(ids, AST.Typed.noRType, args)
      }

      val adtAst: AST.Stmt.Adt =
        AST.Stmt.Adt(
          isRoot = F,
          isDatatype = T,
          isUnclonable = F,
          id = AST.Id(simpleName, AST.Attr(None())),
          typeParams = ISZ(),
          params = adtParams,
          parents = ISZ(),
          stmts = ISZ(),
          annotations = ISZ(),
          attr = AST.Attr(None()))

      val typeInfoAdt = TypeInfo.Adt(
        owner = packageName,
        outlined = F,
        contractOutlined = F,
        typeChecked = F,
        tpe = tpe,
        constructorTypeOpt = constructorInfo._1,
        constructorResOpt = constructorInfo._2,
        extractorTypeMap = extractorTypeMap,
        extractorResOpt = extractorResOpt,
        ancestors = ancestors,
        specVars = specVars,
        vars = paramVars,
        specMethods = specMethods,
        methods = methods,
        refinements = refinements,
        invariants = invariants,
        dataRefinements = dataRefinements,
        scope = adtScope,
        ast = adtAst)

      slangTypeToAadlType = slangTypeToAadlType + typeInfoAdt.tpe ~> adtQualifiedName
      globalTypeMap = globalTypeMap + (adtQualifiedName ~> typeInfoAdt)

      // build companion object for data type def
      val constructorRes = AST.ResolvedInfo.Method(
        isInObject = T,
        mode = AST.MethodMode.ObjectConstructor,
        typeParams = ISZ(),
        owner = packageName,
        id = simpleName,
        paramNames = ISZ(),
        tpeOpt = None(),
        reads = ISZ(),
        writes = ISZ(),
        defPosOpt = None()
      )
      declareName(adtQualifiedName(adtQualifiedName.lastIndex), adtQualifiedName,
        Info.Object(
          owner = packageName,
          isSynthetic = F,
          scope = adtScope,
          outlined = F,
          contractOutlined = F,
          typeChecked = F,
          ast = AST.Stmt.Object(
            isApp = F,
            extNameOpt = None(),
            id = AST.Id(value = simpleName, attr = AST.Attr(None())),
            stmts = ISZ(),
            annotations = ISZ(),
            attr = AST.Attr(posOpt = None())
          ),
          typedOpt = Some(
            AST.Typed.Object(owner = packageName, id = simpleName)
          ),
          resOpt = Some(
            AST.ResolvedInfo.Object(name = adtQualifiedName, defPosOpt = None())
          ),
          constructorRes = constructorRes), None(), reporter)

      return typeInfoAdt

    } // end buildAdtTypeInfo

    { // build type info aadl types
      for (aadlType <- aadlTypes.typeMap.values) {
        val posOpt: Option[Position] =
          if(aadlType.container.nonEmpty) aadlType.container.get.identifier.pos
          else posOptT

        buildTypeInfo(aadlType, posOpt)
      }
    }

    { // build type info for the GCL Libraries
      for (gclLib <- gclLibs) {
        buildGumboLibrary(gclLib)
      }
    }

    { // build type info for aadl threads
      val threadComponents = symbolTable.componentMap.values.filter((m: AadlComponent) => m.isInstanceOf[AadlThread]).map((m: AadlComponent) => m.asInstanceOf[AadlThread])

      for (component <- threadComponents) {
        buildInfoObject(component)
      }
    }

    { // build type info for system implementations with GUMBO annexes
      val systemComponents = symbolTable.componentMap.values.filter((m: AadlComponent) => m.isInstanceOf[AadlSystem]).map((m: AadlComponent) => m.asInstanceOf[AadlSystem])

      for (sys <- systemComponents) {
        val gclAnnexes = sys.component.annexes.filter((a: Annex) => a.clause.isInstanceOf[GclSubclause])
        if (gclAnnexes.nonEmpty) {
          buildInfoObjectForSystem(sys)
        }
      }
    }
  }

  def offer(component: AadlComponent, annex: Annex, annexLibs: ISZ[AnnexLibInfo], symbolTable: SymbolTable, aadlTypes: AadlTypes, store: Store, reporter: Reporter): (Option[AnnexClauseInfo], Store) = {
    val result: Option[AnnexClauseInfo] = annex.clause match {
      case gclSubclause: GclSubclause =>
        val gclLibs: ISZ[GclAnnexLibInfo] = annexLibs.filter((a: AnnexLibInfo) => a.isInstanceOf[GclAnnexLibInfo]).map((a: AnnexLibInfo) => a.asInstanceOf[GclAnnexLibInfo])
        buildTypeMap(gclLibs.map((g: GclAnnexLibInfo) => g.annex), aadlTypes, symbolTable, component.component.identifier.pos, reporter)

        val qualifiedName: IdPath = component.classifier
        if (reporter.hasError) {
          return (None(), store)
        }

        val scope: Scope.Local = component match {
          case ad: AadlData =>
            globalTypeMap.get(qualifiedName) match {
              case Some(o) =>
                o match {
                  case info: TypeInfo.Adt =>
                    val typeParams = Resolver.typeParamMap(info.ast.typeParams, reporter)
                    var scope = Scope.Local.create(typeParams.map, info.scope)
                    scope = scope(localThisOpt = Some(info.tpe))
                    scope
                  case x =>
                    reportError(None(), s"Expecting ${qualifiedName} to resolve to an ADT but found ${x}", reporter)
                    return (None(), store)
                }
              case _ =>
                reportError(None(), s"Could not resolve type info for GCl Subclause: ${qualifiedName}", reporter)
                return (None(), store)
            }
          case ac: AadlThread =>
            globalNameMap.get(qualifiedName) match {
              case Some(o: Info.Object) => Scope.Local.create(HashMap.empty, o.scope)
              case _ =>
                reportError(None(), s"Could not resolve name for GCL Subclause: ${qualifiedName}", reporter)
                return (None(), store)
            }
          case as: AadlSystem =>
            globalNameMap.get(qualifiedName) match {
              case Some(o: Info.Object) => Scope.Local.create(HashMap.empty, o.scope)
              case _ =>
                reportError(None(), s"Could not resolve name for GCL Subclause: ${qualifiedName}", reporter)
                return (None(), store)
            }
          case c =>
            reportError(c.component.identifier.pos, s"GUMBO subclause contracts can only be attached to threads, data, and system implementation components", reporter)
            return (None(), store)
        }

        // see the note at the other TypeHierarchy.build call: the poset has to be
        // built, or nothing in these clauses type checks against the hierarchy.
        val typeHierarchy: TypeHierarchy = TypeHierarchy.build(F, TypeHierarchy(
          nameMap = globalNameMap,
          typeMap = globalTypeMap,
          poset = GclResolver.libraryReporter.typeHierarchy.poset,
          aliases = HashSMap.empty), reporter)

        processGclSubclause(component, gclSubclause, gclLibs, symbolTable, aadlTypes, typeHierarchy, scope, reporter) match {
          case Some((resolvedGclSubclause, gclSymbolTable)) =>
            Some(GclAnnexClauseInfo(resolvedGclSubclause, gclSymbolTable))
          case _ => None()
        }
      case _ => None()
    }

    val s1 = GclResolver.putIndexingTypeFingerprints(indexingTypeFingerprints, store)
    val s2 = GclResolver.putSlangTypeToAadlType(slangTypeToAadlType, s1)
    val s3 = GclResolver.putResolvedComponentAliasMap(resolvedComponentAliasMap, s2)
    return (result, s3)
  }

  def offerLibraries(annexLibs: ISZ[AnnexLib], symbolTable: SymbolTable, aadlTypes: AadlTypes, store:Store, reporter: Reporter): (ISZ[AnnexLibInfo], Store) = {
    var ret: ISZ[AnnexLibInfo] = ISZ()
    val gclLibs: ISZ[GclLib] = annexLibs.filter((al: AnnexLib) => al.isInstanceOf[GclLib]).map((al: AnnexLib) => al.asInstanceOf[GclLib])

    if (gclLibs.nonEmpty) {
      buildTypeMap(gclLibs, aadlTypes, symbolTable, gclLibs(0).posOpt, reporter)

      for (gclLib <- gclLibs) {
        val qualifiedName = gclLib.containingPackage.name :+ GUMBO__Library
        globalNameMap.get(qualifiedName) match {
          case Some(o: Info.Object) =>

            val localScope = Scope.Local.create(HashMap.empty, o.scope)

            val typeHierarchy: TypeHierarchy = TypeHierarchy.build(F, TypeHierarchy(
              nameMap = globalNameMap,
              typeMap = globalTypeMap,
              poset = GclResolver.libraryReporter.typeHierarchy.poset,
              aliases = HashSMap.empty), reporter)

            processGclLib(qualifiedName, gclLib, symbolTable, aadlTypes, typeHierarchy, localScope, reporter) match {
              case Some((resolvedGclLib, gclSymbolTable)) =>
                val gali = GclAnnexLibInfo(
                  annex = resolvedGclLib,
                  name = qualifiedName,
                  gclSymbolTable = gclSymbolTable)

                ret = ret :+ gali
              case _ =>
            }

          case _ =>
            reportError(None(), st"Could not resolve GCL Library: ${(qualifiedName, "::")}".render, reporter)
        }
      }
    }

    val s1 = GclResolver.putIndexingTypeFingerprints(indexingTypeFingerprints, store)
    val s2 = GclResolver.putSlangTypeToAadlType(slangTypeToAadlType, s1)
    return (ret, s2)
  }

}
