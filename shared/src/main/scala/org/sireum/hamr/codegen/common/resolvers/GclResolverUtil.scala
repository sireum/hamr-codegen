// #Sireum
package org.sireum.hamr.codegen.common.resolvers

import org.sireum._
import org.sireum.hamr.codegen.common.symbols.{AadlComponent, AadlData, AadlDataPort, AadlEventDataPort, SymbolTable}
import org.sireum.hamr.codegen.common.types.{AadlType, AadlTypes, ArrayType, BaseType, EnumType, RecordType, TypeUtil}
import org.sireum.hamr.ir.{GclMethod, GclStateVar, MTransformer, MTransformer => irMTransformer}
import org.sireum.message.Reporter
import org.sireum.lang.{ast => AST}
import org.sireum.lang.ast.Exp
import org.sireum.lang.symbol.{Info, Scope, TypeInfo}
import org.sireum.lang.tipe.TypeHierarchy

object GclResolverUtil {

  def getSlangName(aadlType: AadlType, reporter: Reporter): ISZ[String] = {
    val qualifiedName = aadlType.classifier
    val simpleName = qualifiedName(qualifiedName.lastIndex)
    aadlType match {
      case b: BaseType =>
        val simpleSireumName: String = simpleName match {
          case "Integer_8" => "S8"
          case "Integer_16" => "S16"
          case "Integer_32" => "S32"
          case "Integer_64" => "S64"
          case "Integer" => "Z"

          case "Unsigned_8" => "U8"
          case "Unsigned_16" => "U16"
          case "Unsigned_32" => "U32"
          case "Unsigned_64" => "U64"

          case "Float_32" => "F32"
          case "Float_64" => "F64"
          case "Float" => "R"

          case "Boolean" => "B"
          case "Character" => "C"
          case "String" => "String"


          // the 2025.11 omg library adds prefixes to the following
          case "Data_Float_32" => "F32"
          case "Data_Float_64" => "F64"
          case "Data_Float" => "R"
          case "Data_Boolean" => "B"

          case x =>
            GclResolver.reportError(b.container.get.identifier.pos, s"Wasn't expecting $simpleName while trying to get Slang type name", reporter)
            "String"
        }
        return ISZ("org", "sireum", simpleSireumName)
      case e: EnumType =>
        return qualifiedName :+ "Type"
      case _ =>
        return qualifiedName
    }
  }

  val baseTypeConvertersMap: Map[String, ISZ[String]] = {
    @strictpure def s(dest: String): ISZ[String] =
      ISZ(s"to$dest")

    @strictpure def m(dest: String): ISZ[String] =
      for (i <- ISZ[Z](8, 16, 32, 64)) yield s"to$dest$i"

    @pure def p(includeR: B): ISZ[String] = {
      var ret: ISZ[String] = ISZ()
      ret = ret ++ s("B")

      ret = ret ++ s("Z")

      //ret = ret ++ s("N")
      //ret = ret ++ m("N")

      ret = ret ++ m("S")

      ret = ret ++ m("U")

      if (includeR) {
        ret = ret ++ s("R")
      }
      return ret
    }

    var ret: Map[String, ISZ[String]] = Map.empty

    @pure def add(origin: String, dests: ISZ[String]): Unit = {
      ret = ret + (origin ~> (ret.getOrElse(origin, ISZ()) ++ dests))
    }

    add("B", p(T))
    add("B", s("F32"))
    add("B", s("F64"))

    add("C", s("U32"))

    add("Z", p(T))

    /*
    add("N", p(T))
    add("N8", p(T))
    add("N16", p(T))
    add("N32", p(T))
    add("N64", p(T))
    */

    add("S8", p(F))
    add("S16", p(F))
    add("S32", p(F))
    add("S64", p(F))
    add("U8", p(F))
    add("U16", p(F))

    add("U32", p(F))
    add("U32", s("F32"))
    add("U32", s("C"))

    add("U64", p(F))
    add("U64", s("F64"))

    add("F32", s("B"))
    add("F32", s("F32"))
    add("F32", s("F64"))
    add("F32", s("R"))

    add("F64", s("B"))
    add("F64", s("F64"))
    add("F64", s("R"))

    add("R", s("B"))
    add("R", s("Z"))
    //add("R", s("N"))
    add("R", s("R"))

    ret
  }


  @pure def isBaseTypeConverter(baseType: BaseType, s: String, reporter: Reporter): B = {
    val slangName = getSlangName(baseType, reporter)
    // a base type without conversions (e.g. String, whose size is a member) converts to nothing
    baseTypeConvertersMap.get(slangName(slangName.lastIndex)) match {
      case Some(cs) => return ops.ISZOps(cs).contains(s)
      case _ => return F
    }
  }
}


/** Rewrites a GUMBO expression before the type checker sees it (GclResolver.rewriteIndicesAndConversions), in
  * every model: an index of a bounded array is wrapped in the array's Z-to-index helper (`x(0)` becomes
  * `x(I(0))`), and a conversion of a typed operand is written as a call (`x.toS64` becomes
  * `conversions.S32.toS64(x)`), since Slang's Z and machine integers have no widening or narrowing members (only
  * `toZ` is native; a typed operand's `toZ` is rewritten too). To tell which
  * conversion, it tracks the AADL type of the subexpression just visited (`currType`): a port's, a state
  * variable's, a parameter's, a quantifier binder's, a composition alias's (aliasTypes: a composition property's
  * aliases, by name; empty elsewhere, plan step 30), a field's, an array element's or a function result's. */
@record class ArrayIndexRewriter(val context: Option[AadlComponent],
                                 val params: ISZ[AST.Param],
                                 val stateVars: ISZ[GclStateVar],
                                 val aliasTypes: Map[String, AadlType],
                                 val specFuncs: Map[ISZ[String], GclMethod],
                                 val scope: Scope,
                                 val typeHierarchy: TypeHierarchy,
                                 val symbolTable: SymbolTable,
                                 val aadlTypes: AadlTypes) extends org.sireum.hamr.ir.MTransformer {
  var currType: Option[AadlType] = None()
  val emptyAttr: AST.Attr = AST.Attr(None())
  val emptyRAttr: AST.ResolvedAttr = AST.ResolvedAttr(None(), None(), None())

  // the quantifier binders in scope (innermost last), each with its type (None: unknown, see binderType)
  var quantifierParams: ISZ[Exp.Fun.Param] = ISZ()
  var quantifierTypes: ISZ[Option[AadlType]] = ISZ()

  val reporter: Reporter = Reporter.create

  def popType: AadlType = {
    val ret: AadlType = currType.get
    currType = None()
    return ret
  }

  def pushType(a: AadlType): Unit = {
    assert(currType.isEmpty, s"${currType.get.name}")
    currType = Some(a)
  }


  override def pre_langastExpInvoke(o: Exp.Invoke): irMTransformer.PreResult[Exp] = {
    if (GclResolver.uifs.contains(o.ident.id.value)) {
      // the port argument is a name; a further argument (MustSend's value) is an ordinary
      // expression, whose indices need the helper too
      var uifArgs = ISZ[Exp]()
      var uifChanged = F
      for (i <- o.args.indices) {
        if (i == 0) {
          uifArgs = uifArgs :+ o.args(i)
        } else {
          transform_langastExp(o.args(i)) match {
            case MSome(e) =>
              uifArgs = uifArgs :+ e
              uifChanged = T
            case _ => uifArgs = uifArgs :+ o.args(i)
          }
        }
        currType = None()
      }
      if (uifChanged) {
        return irMTransformer.PreResult(F, MSome(o(args = uifArgs)))
      }
      return irMTransformer.PreResult(F, MNone())
    }

    var constructingArray = F
    var isFunctionCall = F
    var arrayType: Option[ArrayType] = None()
    var receiverOpt: MOption[Option[Exp]] = MNone()
    var ident: MOption[Exp.Ident] = MNone()

    if (o.ident.id.value == "apply") {
      o.receiverOpt match {
        case Some(i: Exp.Invoke) =>
          //assert(i.receiverOpt.isEmpty, "Need to handle non-empty receivers")
          //assert(i.args.isEmpty, "Need to rewrite invoke args for apply")
          val identv = i.ident.id.value
          scope.resolveName(typeHierarchy.nameMap, ISZ(identv)) match {
            case Some(info: Info.Method) =>
              // e.g. gumboMethodInvocation()(0)
              val retType: ISZ[String] = for (i <- info.ast.sig.returnType.asInstanceOf[AST.Type.Named].name.ids) yield i.value
              aadlTypes.getTypeByPathOpt(retType) match {
                case Some(a: ArrayType) =>
                  arrayType = Some(a)
                  isFunctionCall = T
                case _ =>
                  GclResolver.reportError(o.posOpt, s"'$identv' does not return an array, so its result cannot be indexed", reporter)
                  return irMTransformer.PreResult(F, MNone())
              }
              // the call's own arguments are ordinary expressions (e.g. getRow(g(1))(2))
              currType = None()
              receiverOpt = irMTransformer.transformOption(o.receiverOpt, transform_langastExp _)
              currType = None()
            case x =>
              // e.g. g(1)(2): an element of an indexed array is itself an array (the inner
              // indexing leaves its element type in currType)
              currType = None()
              receiverOpt = irMTransformer.transformOption(o.receiverOpt, transform_langastExp _)
              currType match {
                case Some(a: ArrayType) =>
                  arrayType = Some(a)
                  currType = None()
                case _ =>
                  currType = None()
                  GclResolver.reportError(o.posOpt, s"Could not resolve '$identv'", reporter)
              }
          }
        case Some(Exp.Input(AST.Exp.Ident(id))) =>
          // only state vars can be wrapped in In
          stateVars.filter(p => p.id == id.value) match {
            case ISZ(sv)=>
              aadlTypes.typeMap.get(sv.classifier) match {
                case Some(a: ArrayType) =>
                  arrayType = Some(a)
                case _ =>
                  GclResolver.reportError(o.posOpt, s"'${id.value}' is not an array, so In(${id.value}) cannot be indexed", reporter)
                  return irMTransformer.PreResult(F, MNone())
              }
            case _ =>
              GclResolver.reportError(o.posOpt, s"In(${id.value}) can only be indexed when ${id.value} is a state variable of this component", reporter)
              return irMTransformer.PreResult(F, MNone())
          }
        case _ =>
          GclResolver.reportError(o.posOpt, s"Unsupported indexing: ${o.prettyST.render}", reporter)
          return irMTransformer.PreResult(F, MNone())
      }
    }
    else {
      val receiver: ISZ[String] =
        if (o.receiverOpt.nonEmpty) ops.StringOps(o.receiverOpt.get.prettyST.render).split(c => c == '.')
        else ISZ()

      val potentialTypeName = st"${(receiver :+ o.ident.id.value, "::")}".render
      aadlTypes.typeMap.get(potentialTypeName) match {
        case Some(t: ArrayType) =>
          arrayType = Some(t)
          constructingArray = T
        case Some(r: RecordType) =>

        case Some(x) =>
          GclResolver.reportError(o.posOpt, s"'$potentialTypeName' is a ${x.name}, which cannot be constructed or indexed this way", reporter)
          return irMTransformer.PreResult(F, MNone())
        case _ =>
          currType = None()
          receiverOpt = irMTransformer.transformOption(o.receiverOpt, transform_langastExp _)
          currType match {
            case Some(r: RecordType) =>
              r.fields.get(o.ident.id.value) match {
                case Some(field) =>
                  field match {
                    case a: ArrayType =>
                      arrayType = Some(a)
                    case _ =>
                  }
                case _ =>
                  GclResolver.reportError(o.posOpt, s"'${o.ident.id.value}' is not a field of ${r.name}", reporter)
              }

            case x =>
              val n = receiver :+ o.ident.id.value
              scope.resolveName(typeHierarchy.nameMap, n) match {
                case Some(info: Info.Method) =>
                  // a GUMBO function call. Its arguments are not indices (no fingerprint), but
                  // ordinary expressions: rewrite them here, then leave the function's result
                  // type (not the last argument's) for a following field or index
                  var fargs = ISZ[Exp]()
                  var fchanged = F
                  for (a <- o.args) {
                    currType = None()
                    transform_langastExp(a) match {
                      case MSome(e) =>
                        fargs = fargs :+ e
                        fchanged = T
                      case _ => fargs = fargs :+ a
                    }
                  }
                  currType = None()
                  info.ast.sig.returnType match {
                    case t: AST.Type.Named =>
                      // any result type: a record's field, an array's index, a scalar's conversion follow
                      aadlTypes.getTypeByPathOpt(for (i <- t.name.ids) yield i.value) match {
                        case Some(rt) => currType = Some(rt)
                        case _ =>
                      }
                    case _ =>
                  }
                  if (fchanged || receiverOpt.nonEmpty) {
                    return irMTransformer.PreResult(F, MSome(o(receiverOpt = receiverOpt.getOrElse(o.receiverOpt), args = fargs)))
                  }
                  return irMTransformer.PreResult(F, MNone())
                case _ if o.receiverOpt.nonEmpty =>
                  // a member of a receiver of unknown type: never a port or state variable
                case _ =>
                  ident = transform_langastExpIdent(o.ident)
                  if (currType.nonEmpty) {
                    popType match {
                      case a: ArrayType =>
                        arrayType = Some(a)
                      case _ =>
                    }
                  }
              }
          }
          currType = None()
      }
    }

    arrayType match {
      case Some(a) if a.dimensions.nonEmpty =>
        val qualifiedName = a.classifier
        val indexingTypeFingerprint = TypeUtil.getIndexingTypeFingerprintMethodName(qualifiedName :+ "I")

        val typeAlias = typeHierarchy.typeMap.get(a.classifier).get.asInstanceOf[TypeInfo.TypeAlias].ast.tipe.asInstanceOf[AST.Type.Named]

        var args: ISZ[Exp] = ISZ()
        for (arg <- o.args) {
          val e = transform_langastExp(arg)
          if (currType.nonEmpty) {
            //println(s"No one consumed '${currType.get.name}' at arg '${arg.prettyST.render}' in '${o.prettyST.render}''")
            currType = None()
          }
          if (constructingArray) {
            args = args :+ e.getOrElse(arg)
          } else {
            // need to wrap indices in call to the indexing type's Z->I helper method
            val arg_ = e.getOrElse(arg)
            args = args :+ Exp.Invoke(
              receiverOpt = None(),
              ident = Exp.Ident(AST.Id(indexingTypeFingerprint, emptyAttr), emptyRAttr(posOpt = arg_.posOpt)),
              rTypes = ISZ(),
              targs = ISZ(),
              args = ISZ(e.getOrElse(arg)),
              attr = emptyRAttr(posOpt = arg_.posOpt))
          }
        }

        val mod: Exp.Invoke =
          if (constructingArray)
            o(
              receiverOpt = None(),
              ident = AST.Exp.Ident(AST.Id("IS", emptyAttr(posOpt = o.posOpt)), emptyRAttr(posOpt = o.posOpt)),
              args = args,
              targs = typeAlias.typeArgs)
          else if (isFunctionCall)
            o(receiverOpt = receiverOpt.getOrElse(o.receiverOpt), args = args)
          else
            o(
              receiverOpt = receiverOpt.getOrElse(o.receiverOpt),
              ident = ident.getOrElse(o.ident),
              args = args)

        // an element that is an array or a record can be indexed or selected further:
        // x(i)(j), x(i).f(j), x(i).f; a scalar element keeps its type for a conversion,
        // x(i).toS16 --> conversions.S8.toS16(x(i))
        currType = None()
        if (!constructingArray) {
          a.baseType match {
            case e: ArrayType => currType = Some(e)
            case e: RecordType => currType = Some(e)
            case e: BaseType => currType = Some(e)
            case _ =>
          }
        }

        return irMTransformer.PreResult(F, MSome(mod))
      case _ =>
        return irMTransformer.PreResult(T, MNone())
    }
  }

  /** A binder's type: its range's, which is its lower bound's where the rewriting can tell it. `lo` is the
    * rewritten lower bound and `loType` the type its rewriting left. An identifier (a port, state variable,
    * parameter, datatype field or enclosing quantified variable) of a base type has that type (`lo .. hi` over S32
    * ports binds an S32); a conversion, its target (`v.toS64 .. hi.toS64` binds an S64); a typed literal, its
    * prefix's (`0 [i8] .. 3 [i8]` binds an S8); anything else a Z, since the type a compound bound leaves need not
    * be the bound's (`size(nm)` leaves the String nm's). None when the model has no Base_Types::Integer: then no
    * conversion of the binder is rewritten, and the type checker reports it. (The binder has no resolved type yet:
    * the type checker runs after this rewriting.) */
  def binderType(lo: Exp, loType: Option[AadlType]): Option[AadlType] = {
    // a machine integer type from its Slang name's suffix or a literal's prefix: S64 or s64 -> Integer_64, U8 or u8
    // -> Unsigned_8, anything else (Z) -> Integer, which also stands in for a type the model does not have
    def named(suffix: String): Option[AadlType] = {
      val n: String =
        if (ops.StringOps(suffix).startsWith("s") || ops.StringOps(suffix).startsWith("S"))
          s"Base_Types::Integer_${ops.StringOps(suffix).substring(1, suffix.size)}"
        else if (ops.StringOps(suffix).startsWith("u") || ops.StringOps(suffix).startsWith("U"))
          s"Base_Types::Unsigned_${ops.StringOps(suffix).substring(1, suffix.size)}"
        else "Base_Types::Integer"
      aadlTypes.typeMap.get(n) match {
        case Some(t) => return Some(t)
        case _ => return aadlTypes.typeMap.get("Base_Types::Integer")
      }
    }
    lo match {
      case _: Exp.Ident =>
        loType match {
          case Some(b: BaseType) => return Some(b)
          case _ => return named("Z")
        }
      case inv: Exp.Invoke if inv.receiverOpt.nonEmpty &&
        ops.StringOps(inv.receiverOpt.get.prettyST.render).startsWith("conversions.") =>
        // a rewritten conversion, conversions.S32.toS64(..): its target
        val to: String = inv.ident.id.value
        return named(ops.StringOps(to).substring(2, to.size))
      case s: Exp.StringInterpolate => return named(s.prefix)
      case _ => return named("Z")
    }
  }

  override def pre_langastExpQuantRange(o: Exp.QuantRange): MTransformer.PreResult[Exp.Quant] = {
    // the bounds are outside the binders' scope: rewrite them first, then the body with the binders
    currType = None()
    val lo = transform_langastExp(o.lo)
    val loType = currType
    currType = None()
    val hi = transform_langastExp(o.hi)
    currType = None()
    val t = binderType(lo.getOrElse(o.lo), loType)
    quantifierParams = quantifierParams ++ o.fun.params
    quantifierTypes = quantifierTypes ++ (for (_ <- o.fun.params) yield t)
    val fun = transform_langastExpFun(o.fun)
    currType = None()
    quantifierParams = ops.ISZOps(quantifierParams).dropRight(o.fun.params.size)
    quantifierTypes = ops.ISZOps(quantifierTypes).dropRight(o.fun.params.size)
    if (lo.isEmpty && hi.isEmpty && fun.isEmpty) {
      return irMTransformer.PreResult(F, MNone())
    }
    return irMTransformer.PreResult(F, MSome(o(lo = lo.getOrElse(o.lo), hi = hi.getOrElse(o.hi), fun = fun.getOrElse(o.fun))))
  }

  override def pre_langastExpSelect(o: Exp.Select): irMTransformer.PreResult[Exp] = {
    assert(o.receiverOpt.nonEmpty)

    // the selection is on its receiver's type only: an earlier operand's type must not reach it, e.g.
    // in (x(0) >= s8"0") && (u8"0".toZ >= 0) the S8 left by x(0) would make the literal's toZ a conversion
    // from S8 (a literal's selection keeps no type and stays as it is)
    currType = None()
    val receiver = irMTransformer.transformOption(o.receiverOpt, transform_langastExp _)

    currType match {
      case Some(a: ArrayType) if o.id.value == "size" =>
        currType = None()
        return org.sireum.hamr.ir.MTransformer.PreResult(F, MSome(o(receiverOpt = receiver.getOrElse(o.receiverOpt))))

      case Some(b: BaseType) if GclResolverUtil.isBaseTypeConverter(b, o.id.value, reporter) =>
        val fromType: ISZ[String] = GclResolverUtil.getSlangName(b, Reporter.create)

        // e.g. u8"0".toU16 --> conversions.U8.toU16(u8"0")
        val invoke = AST.Exp.Invoke(
          receiverOpt = Some(
            Exp.Select(
              receiverOpt = Some(Exp.Select(receiverOpt = None(), id = AST.Id("conversions", o.id.attr), targs = ISZ(), attr = o.attr)),
              id = AST.Id(fromType(fromType.lastIndex), o.id.attr), targs = ISZ(), attr = o.attr)
          ),
          ident = Exp.Ident(id = o.id, attr = o.attr),
          rTypes = ISZ(),
          targs = ISZ(),
          args = ISZ(receiver.getOrElse(o.receiverOpt).get),
          attr = o.attr)

        currType = None()

        return org.sireum.hamr.ir.MTransformer.PreResult(F, MSome(invoke))
      case Some(r: RecordType) =>
        r.fields.get(o.id.value) match {
          case Some(field) =>
            val fieldType = r.fields.get(o.id.value).get
            currType = None()
            pushType(fieldType)
          case _ =>
            GclResolver.reportError(o.posOpt, s"'${o.id.value}' is a not a field of ${r.name}", reporter)
        }
        // keep the rewritten receiver (e.g. an indexed record element x(i).f)
        receiver match {
          case MSome(newReceiver) => return org.sireum.hamr.ir.MTransformer.PreResult(F, MSome(o(receiverOpt = newReceiver)))
          case _ => return org.sireum.hamr.ir.MTransformer.PreResult(F, MNone())
        }
      case _ =>
        currType = None()
        //halt(
        //  st"""TODO: ${o.prettyST.render}
        //      |      $x""".render)
        return org.sireum.hamr.ir.MTransformer.PreResult(T, MNone())
    }
  }

  override def pre_langastExpIdent(o: Exp.Ident): irMTransformer.PreResult[Exp] = {
    if (currType.nonEmpty) {
      //println(s"No one consumed '${currType.get.name}' at '${o.prettyST.render}'")
      currType = None()
    }

    // TODO: should use resolveName when possible (currently quantifier params are not resolved)

    /*
    scope.resolveName(typeHierarchy.nameMap, ISZ(o.id.value)) match {
      case Some(n) => println(s"Resolved ${o.prettyST.render}")
      case _ => println(s"Unable to resolve ${o.prettyST.render}")
    }
    */

    // parameters and quantifier binders shadow ports, state variables and composition aliases of the same name,
    // also when their type is unknown (then they leave no type: no conversion of them is rewritten)
    // is it a param
    ops.ISZOps(params).filter(p => p.id.value == o.id.value) match {
      case ISZ(p) =>
        p.tipe match {
          case n: AST.Type.Named =>
            val typeName: ISZ[String] = for (id <- n.name.ids) yield id.value
            aadlTypes.getTypeByPathOpt(typeName) match {
              case Some(t) => pushType(t)
              case _ =>
            }
            return irMTransformer.PreResult(F, MNone())
          case _ =>
        }
      case ISZ() =>
      case _ => halt("Infeasible")
    }

    // is it a quantifier param
    // (the innermost binder of that name, with its type: quantifiers in one clause may reuse a name)
    var bi = quantifierParams.size - 1
    while (bi >= 0) {
      if (quantifierParams(bi).idOpt.get.value == o.id.value) {
        quantifierTypes(bi) match {
          case Some(t) => pushType(t)
          case _ =>
        }
        return irMTransformer.PreResult(F, MNone())
      }
      bi = bi - 1
    }

    // is it a composition alias (in a property binding, whose context is the system): its port's payload type
    // or its state variable's type. After parameters and binders, which shadow it as in the type checker
    aliasTypes.get(o.id.value) match {
      case Some(t) =>
        pushType(t)
        return irMTransformer.PreResult(F, MNone())
      case _ =>
    }

    context match {
      case Some(d: AadlData) =>
        // a datatype's invariant: a bare identifier may be one of the datatype's fields
        d.typ match {
          case r: RecordType =>
            r.fields.get(o.id.value) match {
              case Some(f) =>
                pushType(f)
                return irMTransformer.PreResult(F, MNone())
              case _ =>
            }
          case _ =>
        }
      case Some(component) =>
        // is it a port
        component.getPorts().filter(p => p.identifier == o.id.value) match {
          case ISZ(port) =>
            port match {
              case port: AadlDataPort =>
                pushType(port.aadlType)
                return irMTransformer.PreResult(F, MNone())
              case port: AadlEventDataPort =>
                pushType(port.aadlType)
                return irMTransformer.PreResult(F, MNone())
              case _ =>
                // an event port has no payload to index; the type checker reports misuse
                return irMTransformer.PreResult(F, MNone())
            }
          case ISZ() =>
          case _ => halt("Infeasible")
        }

        // is it a state var
        stateVars.filter(s => s.name == o.id.value) match {
          case ISZ(a) =>
            aadlTypes.typeMap.get(a.classifier) match {
              case Some(t) =>
                pushType(t)
                return irMTransformer.PreResult(F, MNone())
              case _ =>
                GclResolver.reportError(o.posOpt, s"Couldn't resolve the type ${a.classifier} of state variable ${o.id.value}", reporter)
                return irMTransformer.PreResult(F, MNone())
            }
          case ISZ() =>
          case _ => halt("Infeasible")
        }

        // is it a gumbo method invocation
        specFuncs.get(component.classifier :+ o.id.value) match {
          case Some(m) =>
            m.sig.returnType match {
              case t: AST.Type.Named =>
                val name = st"${(for (i <- t.name.ids) yield i.value, "::")}".render
                aadlTypes.typeMap.get(name) match {
                  case Some(tpe) =>
                    pushType(tpe)
                    return irMTransformer.PreResult(F, MNone())
                  case _ =>
                    GclResolver.reportError(o.posOpt, s"Couldn't resolve the return type $name of ${o.id.value}", reporter)
                    return irMTransformer.PreResult(F, MNone())
                }
              case _ =>
            }
          case _ =>
        }
      case _ =>
    }

    scope.resolveName(typeHierarchy.nameMap, ISZ(o.id.value)) match {
      case Some(e: Info.Method) =>
        val n: ISZ[String] = for (id <- e.ast.sig.returnType.asInstanceOf[AST.Type.Named].name.ids) yield id.value
        // a result type the model does not have leaves no type
        aadlTypes.getTypeByPathOpt(n) match {
          case Some(t) => pushType(t)
          case _ =>
        }
        return irMTransformer.PreResult(F, MNone())
      case Some(e) =>
        return irMTransformer.PreResult(F, MNone())
      case _ =>
        return irMTransformer.PreResult(F, MNone())
    }
  }
}