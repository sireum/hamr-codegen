// #Sireum
package org.sireum.hamr.codegen.microkit.plugins.gumbo

import org.sireum._
import org.sireum.hamr.codegen.common.CommonUtil.Store
import org.sireum.hamr.codegen.common.containers.Resource
import org.sireum.hamr.codegen.common.resolvers.GclResolver
import org.sireum.hamr.codegen.common.symbols._
import org.sireum.hamr.codegen.common.templates.CommentTemplate
import org.sireum.hamr.codegen.common.types._
import org.sireum.hamr.codegen.common.util.{HamrCli, ResourceUtil}
import org.sireum.hamr.codegen.microkit.MicrokitCodegen
import org.sireum.hamr.codegen.microkit.plugins.gumbo.GumboRustDataInv.TypeInv
import org.sireum.hamr.codegen.microkit.plugins.rust.types.CRustTypeProvider
import org.sireum.hamr.codegen.microkit.util.RustUtil
import org.sireum.lang.{ast => SAST}
import org.sireum.message.{Position, Reporter}

// The executable data-invariant checkers (GumboVerusInvariants-design.md §4.1, §4.4, O6, O10;
// plan step 5), in a generated `data_inv_exec` crate next to `data_inv`:
//
//   pub fn <T>_<clause>(value: T) -> (r: bool) ensures r == data_inv::<Pkg>::<T>_<clause>_spec(value)
//   pub fn D_Inv_<T>(value: T) -> (r: bool) ensures r == data_inv::<Pkg>::D_Inv_<T>_spec(value)
//   pub fn D_Inv_Guard_<T>(value: Option<T>) -> (r: bool) ensures r == data_inv::<Pkg>::D_Inv_Guard_<T>_spec(value)
//   pub fn D_Inv_Failure_<T>(value: T) -> Option<DInvFailure>
//
// D_Inv_Failure_<T> (plan step 7, O7) names the first clause `value` breaks, for test messages:
// the clause (`<Pkg>::<T>::<id>`), the field it applies to (a static path, `[]` per array
// level) and the indices of the first 4 array levels.  It is the D-Inv checker flattened at
// codegen through the nested types, so it composes no strings at run time (no_std, no alloc).
// Verus verifies it safe; that it fails exactly when D_Inv_<T> does is tested, not proved.
//
// Each checker is verified against its spec, so it is safe on any value, valid or not: Verus
// rejects an overflow, a division by zero or an out-of-bounds index on some path (O6).  The
// clauses are rendered by this file's own translation, not the general exec one: `&` / `|` /
// implications short-circuit (a guard protects what follows it), integer arithmetic is evaluated
// in i128 with each subexpression's range computed here, and a product of two non-literals gets a
// generated nonlinear_arith bound.  A call of a GUMBO library function is inlined: its body with
// its parameters bound to the arguments' values, so the guards that dominate the call stay in
// force, and an argument or result must fit its machine type, where the spec's cast is the
// identity (plan step 8c, R11).  A call of a library spec method calls the developer's checker
// realization, a preserved file under src/libraries/<Lib>/ (R12).  What can't be rendered as a
// checker that is equal to the spec and safe is a positioned codegen error: signed division and
// remainder (Verus specs divide Euclidean, Rust and Slang truncate), a subexpression that may
// exceed i128, quantifiers (also inside an inlined body), equality of records or arrays,
// integer-valued conditionals (whose spec rendering is ill-typed), recursive library functions,
// calls of anything else, and anything else this translation doesn't know.
object GumboRustDataInvExec {

  // whether the variable `v` occurs in what it scans
  @record class MentionScan(val v: String) extends org.sireum.hamr.ir.MTransformer {
    var found: B = F

    override def pre_langastExpIdent(o: SAST.Exp.Ident): org.sireum.hamr.ir.MTransformer.PreResult[SAST.Exp] = {
      if (o.id.value == v) {
        found = T
      }
      return org.sireum.hamr.ir.MTransformer.PreResult(T, MNone())
    }
  }

  // Whether a quantifier's variable `v` gives Verus a trigger at the quantifier's own level: it
  // occurs in an array index or a library call's argument outside the quantifiers nested in the
  // body it scans (plan step 9d, implementation-plan review V12: trigger inference is per
  // quantifier, so an index inside a nested quantifier doesn't count)
  @record class TriggerScan(val v: String) extends org.sireum.hamr.ir.MTransformer {
    var found: B = F

    override def pre_langastExpQuantRange(o: SAST.Exp.QuantRange): org.sireum.hamr.ir.MTransformer.PreResult[SAST.Exp.Quant] = {
      return org.sireum.hamr.ir.MTransformer.PreResult(F, MNone())
    }

    override def pre_langastExpInvoke(o: SAST.Exp.Invoke): org.sireum.hamr.ir.MTransformer.PreResult[SAST.Exp] = {
      val isIndexOrCall: B = o.attr.resOpt match {
        case Some(m: SAST.ResolvedInfo.Method) =>
          (m.owner == ISZ[String]("org", "sireum") && m.id == "IS") || (m.owner.size == 2 && m.owner(1) == "GUMBO__Library")
        case _ => F
      }
      if (isIndexOrCall) {
        for (a <- o.args) {
          val ms = MentionScan(v)
          ms.transform_langastExp(a)
          if (ms.found) {
            found = T
          }
        }
      }
      return org.sireum.hamr.ir.MTransformer.PreResult(T, MNone())
    }
  }

  val crateName: String = "data_inv_exec"

  val i128Min: Z = z"-170141183460469231731687303715884105728"
  val i128Max: Z = z"170141183460469231731687303715884105727"

  @strictpure def checkerName(simpleTypeName: String): String = s"D_Inv_$simpleTypeName"

  @strictpure def guardCheckerName(simpleTypeName: String): String = s"D_Inv_Guard_$simpleTypeName"

  // the exec name of a clause predicate <T>_<clause>_spec
  @pure def clauseCheckerName(specName: String): String = {
    return ops.StringOps(specName).substring(0, specName.size - 5)
  }

  @pure def simpleName(info: TypeInv): String = {
    val segs = ops.StringOps(info.rustTypeName).split((c: C) => c == ':')
    return segs(segs.lastIndex)
  }

  // the checker of a type with a D-Inv, from outside the crate
  @strictpure def checkerPath(info: TypeInv): String = s"$crateName::${info.module}::${checkerName(simpleName(info))}"

  @strictpure def guardCheckerPath(info: TypeInv): String = s"$crateName::${info.module}::${guardCheckerName(simpleName(info))}"

  @strictpure def failureName(simpleTypeName: String): String = s"D_Inv_Failure_$simpleTypeName"

  @strictpure def failurePath(info: TypeInv): String = s"$crateName::${info.module}::${failureName(simpleName(info))}"

  // the failure types data_inv_exec's root declares, next to the package modules
  val failureTypeName: String = "DInvFailure"
  val failureKindTypeName: String = "DInvFailureKind"

  // the array levels whose indices a DInvFailure records
  val failureIndices: Z = 4

  // a rendered subexpression: its text and what it is
  @datatype class RV(val text: ST,
                     // "bool", "int", "enum", or "other" (records, arrays, anything else)
                     val kind: String,
                     // for an int: its range
                     val lo: Z,
                     val hi: Z,
                     // an integer literal
                     val isLit: B,
                     // for an enum: its type; for "other" (a record or an array): its type, when known
                     // (plan step 8c: a library function's parameter's fields are selected through it)
                     val enumType: Option[AadlType])

  // Generates data_inv_exec for the types data_inv covers (`infos`, in dependency order).
  // Returns the crate's resources, empty when no type has a D-Inv.
  @pure def generate(infos: HashSMap[String, TypeInv],
                     types: AadlTypes,
                     symbolTable: SymbolTable,
                     tp: CRustTypeProvider,
                     options: HamrCli.CodegenOption,
                     store: Store,
                     reporter: Reporter): ISZ[Resource] = {

    var moduleItems: HashSMap[String, ISZ[ST]] = HashSMap.empty

    // the GUMBO library functions, keyed <Lib>::<f>, which a checker inlines (plan step 8c, R11)
    var libraryMethods: HashSMap[String, org.sireum.hamr.ir.GclMethod] = HashSMap.empty
    for (lib <- GumboRustPlugin.getGclLibraryAnnexes(symbolTable)) {
      for (m <- lib.annex.methods) {
        libraryMethods = libraryMethods + s"${lib.name(0)}::${m.id}" ~> m
      }
    }
    // the library spec methods a checker calls, through the developer's checker realization (R12)
    var reachedSpecMethods: HashSMap[String, org.sireum.hamr.ir.GclSpecMethod] = HashSMap.empty
    // the quantifier helpers of the clause renderClause last rendered (plan step 9d)
    var clauseHelpers: ISZ[ST] = ISZ()
    // the function names of each module: the checkers' (data_inv claims their `_spec` names, so
    // they are distinct), then the quantifier helpers', which are made to avoid them and each
    // other (e.g. a clause `X__q0` beside a quantified clause `X`; Codex's review of step 9)
    var moduleNames: HashSMap[String, HashSSet[String]] = HashSMap.empty
    for (info <- infos.values) {
      val simple = simpleName(info)
      val existing: HashSSet[String] = moduleNames.get(info.module) match {
        case Some(e) => e
        case _ => HashSSet.empty
      }
      moduleNames = moduleNames + info.module ~> (existing ++
        ISZ(checkerName(simple), guardCheckerName(simple), failureName(simple)) ++
        (for (p <- info.clausePredicates) yield clauseCheckerName(p)))
    }

    @pure def addItems(module: String, items: ISZ[ST]): Unit = {
      val existing: ISZ[ST] = moduleItems.get(module) match {
        case Some(e) => e
        case _ => ISZ()
      }
      moduleItems = moduleItems + module ~> (existing ++ items)
    }

    @pure def rep(t: AadlType): AadlType = {
      return tp.getRepresentativeType(t)
    }

    @pure def typeOfPath(root: AadlType, path: ISZ[String]): Option[AadlType] = {
      var cur = rep(root)
      for (seg <- path) {
        cur match {
          case r: RecordType =>
            r.fields.get(seg) match {
              case Some(ft) => cur = rep(ft)
              case _ => return None()
            }
          case _ => return None()
        }
      }
      return Some(cur)
    }

    // a field path of the invariant's receiver
    @pure def pathOf(root: AadlType, e: SAST.Exp): Option[ISZ[String]] = {
      e match {
        case id: SAST.Exp.Ident =>
          rep(root) match {
            case r: RecordType if r.fields.contains(id.id.value) => return Some(ISZ(id.id.value))
            case _ => return None()
          }
        case sel: SAST.Exp.Select =>
          sel.attr.resOpt match {
            case Some(_: SAST.ResolvedInfo.EnumElement) => return None()
            case _ =>
          }
          sel.receiverOpt match {
            case Some(_: SAST.Exp.This) =>
              rep(root) match {
                case r: RecordType if r.fields.contains(sel.id.value) => return Some(ISZ(sel.id.value))
                case _ => return None()
              }
            case Some(recv) =>
              pathOf(root, recv) match {
                case Some(p) =>
                  val q = p :+ sel.id.value
                  if (typeOfPath(root, q).nonEmpty) {
                    return Some(q)
                  }
                  return None()
                case _ => return None()
              }
            case _ => return None()
          }
        case _ => return None()
      }
    }

    // A clause's checker body.  `errors` collects why it can't be rendered (positioned), and
    // `proofs` the nonlinear_arith bounds of its products, in the order they are needed.
    // `checker` is the clause checker's name, which its quantifier helpers extend, in `module`
    // (whose names they avoid, see moduleNames); `comp` the data component whose invariant it is
    // (for the helpers' spec text)
    @pure def renderClause(root: AadlType, exp: SAST.Exp, label: String, checker: String, module: String,
                           comp: AadlComponent): (ST, ISZ[ST], B) = {
      var proofs: ISZ[ST] = ISZ()
      var failed: B = F
      clauseHelpers = ISZ()
      // plan step 9d: the quantified variables in scope, with their exec text (the loop variable
      // inside their own helper, a parameter in a nested one) and range, outermost first
      var qvars: ISZ[(String, RV)] = ISZ()
      // the guards that dominate the expression being rendered: (guard, whether it is negated)
      var guards: ISZ[(SAST.Exp, B)] = ISZ()
      // the ranges of the quantified variables in scope, as spec text
      var rangeFacts: ISZ[ST] = ISZ()
      var helperCount: Z = 0
      // while inlining a library function's body (plan step 8c, R11): its parameters' values,
      // and the functions being inlined, innermost last
      var bindings: Map[String, RV] = Map.empty
      var inlining: ISZ[String] = ISZ()
      // the locals that hold inlined calls' arguments, numbered across the clause
      var argLocals: Z = 0

      @pure def fail(posOpt: Option[Position], why: String): RV = {
        if (!failed) {
          reporter.error(if (posOpt.nonEmpty) posOpt else exp.fullPosOpt, MicrokitCodegen.toolName,
            s"$label can't be checked at run time yet: $why (GumboVerusInvariants-design.md, plan step 5)")
        }
        failed = T
        return RV(text = st"false", kind = "bool", lo = 0, hi = 0, isLit = F, enumType = None())
      }

      @pure def intRV(text: ST, lo: Z, hi: Z, isLit: B, posOpt: Option[Position]): RV = {
        if (lo < i128Min || hi > i128Max) {
          return fail(posOpt, "a subexpression may exceed the 128-bit range the checker computes in")
        }
        return RV(text = text, kind = "int", lo = lo, hi = hi, isLit = isLit, enumType = None())
      }

      // a value of AADL type `t`, rendered as `text`
      @pure def typedRV(text: ST, t: AadlType, posOpt: Option[Position]): RV = {
        t match {
          case bt: BaseType =>
            if (bt.name == "Base_Types::Boolean") {
              return RV(text = text, kind = "bool", lo = 0, hi = 0, isLit = F, enumType = None())
            }
            GumboRustWitness.intRange(bt.name) match {
              case Some((lo, hi)) => return intRV(st"($text as i128)", lo, hi, F, posOpt)
              case _ => return fail(posOpt, s"a value of type ${bt.name}")
            }
          case et: EnumType =>
            return RV(text = text, kind = "enum", lo = 0, hi = 0, isLit = F, enumType = Some(et))
          case ot =>
            return RV(text = text, kind = "other", lo = 0, hi = 0, isLit = F, enumType = Some(ot))
        }
      }

      @strictpure def minOf(xs: ISZ[Z]): Z = ops.ISZOps(xs).foldLeft((m: Z, x: Z) => if (x < m) x else m, xs(0))

      @strictpure def maxOf(xs: ISZ[Z]): Z = ops.ISZOps(xs).foldLeft((m: Z, x: Z) => if (x > m) x else m, xs(0))

      @pure def render(e: SAST.Exp): RV = {
        if (failed) {
          return fail(None(), "")
        }
        GumboXRustUtil.evalIntLit(e) match {
          case Some(v) => return intRV(st"${v}i128", v, v, T, e.posOpt)
          case _ =>
        }
        e match {
          case l: SAST.Exp.LitB =>
            return RV(text = st"${if (l.value) "true" else "false"}", kind = "bool", lo = 0, hi = 0, isLit = F, enumType = None())
          case _: SAST.Exp.This if inlining.isEmpty =>
            // the invariant's whole value, e.g. an argument of a library function (implementation review)
            return typedRV(st"value", root, e.posOpt)
          case id: SAST.Exp.Ident if inlining.nonEmpty =>
            // a parameter of the library function being inlined
            id.attr.resOpt match {
              case Some(_: SAST.ResolvedInfo.LocalVar) if bindings.contains(id.id.value) => return bindings.get(id.id.value).get
              case _ => return fail(e.posOpt, s"the reference ${e.prettyST.render}")
            }
          case id: SAST.Exp.Ident if qvarOpt(id.id.value).nonEmpty =>
            // a quantified variable (plan step 9d)
            id.attr.resOpt match {
              case Some(_: SAST.ResolvedInfo.LocalVar) => return qvarOpt(id.id.value).get
              case _ =>
            }
          case _ =>
        }
        // the invariant's own fields (a library function's body sees only its parameters)
        if (inlining.isEmpty) {
          pathOf(root, e) match {
            case Some(p) => return typedRV(st"value.${(p, ".")}", typeOfPath(root, p).get, e.posOpt)
            case _ =>
          }
        }
        e match {
          case sel: SAST.Exp.Select =>
            sel.attr.resOpt match {
              case Some(ee: SAST.ResolvedInfo.EnumElement) =>
                // rendered against the enum type of the other side of the comparison
                return RV(text = st"${ee.name}", kind = "enumLit", lo = 0, hi = 0, isLit = F, enumType = None())
              case Some(_: SAST.ResolvedInfo.Var) if sel.receiverOpt.nonEmpty =>
                // a field of a rendered record: a parameter of a library function being inlined,
                // or an indexed array's element (plan step 9d, implementation-plan review V13)
                val r = render(sel.receiverOpt.get)
                r.enumType match {
                  case Some(rt: RecordType) if r.kind == "other" =>
                    rt.fields.get(sel.id.value) match {
                      case Some(ft) => return typedRV(st"${r.text}.${sel.id.value}", rep(ft), e.posOpt)
                      case _ =>
                    }
                  case _ =>
                }
              case _ =>
            }
            if (sel.id.value == "size" && sel.receiverOpt.nonEmpty) {
              // a fixed-size array's dimension (the spec's .len() equals it; plan step 9d)
              val r = render(sel.receiverOpt.get)
              r.enumType match {
                case Some(at: ArrayType) if r.kind == "other" && at.dimensions.size == 1 =>
                  val n = at.dimensions(0)
                  return intRV(st"${n}i128", n, n, T, e.posOpt)
                case _ =>
              }
            }
            return fail(e.posOpt, s"the expression ${e.prettyST.render}")
          case u: SAST.Exp.Unary =>
            val x = render(u.exp)
            if (u.op == SAST.Exp.UnaryOp.Not && x.kind == "bool") {
              return x(text = st"(!${x.text})")
            } else if (u.op == SAST.Exp.UnaryOp.Minus && x.kind == "int") {
              return intRV(st"(-${x.text})", -x.hi, -x.lo, F, e.posOpt)
            } else if (u.op == SAST.Exp.UnaryOp.Plus && x.kind == "int") {
              return x
            }
            return fail(e.posOpt, s"the operator ${u.opString}")
          case i: SAST.Exp.If =>
            val c = render(i.cond)
            val t = withGuard(i.cond, F, i.thenExp)
            val el = withGuard(i.cond, T, i.elseExp)
            if (c.kind == "bool" && t.kind == el.kind && t.kind == "int") {
              // the spec (data_inv, step 1) renders such a conditional with branches of different
              // types (int and a machine integer), which Verus rejects (implementation review)
              return fail(e.posOpt, "an integer-valued conditional expression")
            } else if (c.kind == "bool" && t.kind == el.kind && t.kind == "bool") {
              return t(text = st"(if ${c.text} { ${t.text} } else { ${el.text} })")
            }
            return fail(e.posOpt, "a conditional expression of this type")
          case b: SAST.Exp.Binary => return binary(b)
          case q: SAST.Exp.QuantRange => return quantRange(q)
          case _: SAST.Exp.QuantEach => return fail(e.posOpt, "a quantifier")
          case _: SAST.Exp.QuantType => return fail(e.posOpt, "a quantifier")
          case inv: SAST.Exp.Invoke => return invoke(inv)
          case _: SAST.Exp.InvokeNamed => return fail(e.posOpt, "a call")
          case _ => return fail(e.posOpt, s"the expression ${e.prettyST.render}")
        }
      }

      // the AADL type of a library function's parameter or result
      @pure def libType(t: SAST.Type): Option[AadlType] = {
        t match {
          case tn: SAST.Type.Named =>
            // normalized as elsewhere (an enum may be spelled <Pkg>.<Enum>.Type; implementation review)
            val ids: ISZ[String] = for (id <- tn.name.ids) yield id.value
            types.getTypeByPathOpt(ids) match {
              case Some(at) => return Some(rep(at))
              case _ => return None()
            }
          case _ => return None()
        }
      }

      // `v` as a value of type `t`, which the spec casts it to (a call's argument or result): an
      // integer must fit `t`, where the spec's cast is the identity and the checker's i128 value
      // the spec's.  Also its text in `t`'s machine type, for a call of an executable function
      @pure def fit(v: RV, t: AadlType, what: String, posOpt: Option[Position]): (RV, ST) = {
        t match {
          case bt: BaseType if bt.name == "Base_Types::Boolean" =>
            if (v.kind != "bool") {
              return (fail(posOpt, s"$what is not a boolean"), st"")
            }
            return (v, v.text)
          case bt: BaseType =>
            GumboRustWitness.intRange(bt.name) match {
              case Some((lo, hi)) =>
                if (v.kind != "int") {
                  return (fail(posOpt, s"$what is not an integer"), st"")
                }
                if (v.lo < lo || v.hi > hi) {
                  return (fail(posOpt, s"$what may not fit its type ${bt.name} (the spec would cast it)"), st"")
                }
                return (v, st"((${v.text}) as ${tp.getTypeNameProvider(bt).qualifiedRustName})")
              case _ => return (fail(posOpt, s"$what is of type ${bt.name}"), st"")
            }
          case et: EnumType =>
            if (v.kind == "enumLit") {
              val lit = st"data::${tp.getTypeNameProvider(et).qualifiedRustName}::${v.text}"
              return (v(text = lit, kind = "enum", enumType = Some(et)), lit)
            }
            if (v.kind != "enum") {
              return (fail(posOpt, s"$what is not an enum value"), st"")
            }
            return (v, v.text)
          case _ =>
            if (v.kind != "other") {
              return (fail(posOpt, s"$what is not a record or an array"), st"")
            }
            return (v(enumType = Some(t)), v.text)
        }
      }

      // a variable, `this` or a field of one: substituted as it is (it holds no computation)
      @pure def isPlace(e: SAST.Exp): B = {
        e match {
          case _: SAST.Exp.Ident => return T
          case _: SAST.Exp.This => return T
          case sel: SAST.Exp.Select =>
            sel.receiverOpt match {
              case Some(r) => return isPlace(r)
              case _ => return T
            }
          case _ => return F
        }
      }

      // A call of a GUMBO library function (plan step 8c): a function with a body is inlined, its
      // parameters bound to the arguments' values, so the guards that dominate the call stay in
      // force (R11); a spec method calls the developer's checker realization (R12)
      @pure def invoke(inv: SAST.Exp.Invoke): RV = {
        val pos = inv.posOpt
        if (GclResolver.getIndexingTypeFingerprints(store).get(inv.ident.id.value).nonEmpty && inv.args.size == 1) {
          // an array index, wrapped in its indexing type (plan step 9d)
          return render(inv.args(0))
        }
        inv.attr.resOpt match {
          case Some(mi: SAST.ResolvedInfo.Method) if mi.owner == ISZ[String]("org", "sireum") && mi.id == "IS" =>
            // an array index (plan step 9d).  Verus checks that it is in bounds on every path, from
            // the guards and the quantifiers' ranges (O6); a literal one outside is reported here
            // (rustc would reject the checker before Verus runs)
            if (inv.ident.id.value == "IS" || inv.args.size != 1) {
              return fail(pos, s"the array construction ${inv.prettyST.render}")
            }
            val arr: RV =
              if (inv.ident.id.value == "apply") {
                render(inv.receiverOpt.get)
              } else if (inv.receiverOpt.nonEmpty) {
                val recv = render(inv.receiverOpt.get)
                val fieldOpt: Option[AadlType] = recv.enumType match {
                  case Some(rt: RecordType) if recv.kind == "other" => rt.fields.get(inv.ident.id.value)
                  case _ => None()
                }
                if (fieldOpt.nonEmpty) typedRV(st"${recv.text}.${inv.ident.id.value}", rep(fieldOpt.get), pos)
                else fail(pos, s"the index expression ${inv.prettyST.render}")
              } else {
                render(inv.ident)
              }
            if (failed) {
              return fail(None(), "")
            }
            val at: ArrayType = arr.enumType match {
              case Some(a: ArrayType) if arr.kind == "other" && a.dimensions.size == 1 => a
              case _ => return fail(pos, s"the index expression ${inv.prettyST.render}")
            }
            val idx = render(inv.args(0))
            if (failed) {
              return fail(None(), "")
            }
            if (idx.kind != "int") {
              return fail(pos, s"the index of ${inv.prettyST.render}")
            }
            val n = at.dimensions(0)
            if (idx.isLit && (idx.lo < 0 || idx.lo >= n)) {
              return fail(inv.args(0).posOpt, s"the index ${idx.lo}, outside the array's 0 .. ${n - 1}")
            }
            return typedRV(st"${arr.text}[(${idx.text}) as usize]", rep(at.baseType), pos)
          case _ =>
        }
        inv.attr.resOpt match {
          case Some(mi: SAST.ResolvedInfo.Method) if mi.owner.size == 2 && mi.owner(1) == "GUMBO__Library" =>
            val lib = mi.owner(0)
            val k = s"$lib::${mi.id}"
            if (libraryMethods.get(k).isEmpty) {
              return fail(pos, s"a call of $k, which is not a GUMBO library function of the model")
            }
            val m = libraryMethods.get(k).get
            if (ops.ISZOps(inlining).contains(k)) {
              return fail(pos, s"a call of the recursive library function $k")
            }
            if (m.sig.params.size != inv.args.size) {
              return fail(pos, s"the call ${inv.prettyST.render}")
            }
            // each argument is evaluated once, into a local at the call site, inside the guards that
            // dominate the call: substituting its text could copy a product's proof block into a
            // spec position, which Verus rejects (implementation review)
            var bound: Map[String, RV] = Map.empty
            var execArgs: ISZ[ST] = ISZ()
            var lets: ISZ[ST] = ISZ()
            for (i <- 0 until m.sig.params.size) {
              val prm = m.sig.params(i)
              val a = render(inv.args(i))
              libType(prm.tipe) match {
                case Some(t) =>
                  val (b0, _) = fit(a, t, s"the argument ${prm.id.value} of $k", inv.args(i).posOpt)
                  val dataTypeOpt: Option[String] = b0.enumType match {
                    case Some(bt) => Some(s"data::${tp.getTypeNameProvider(bt).qualifiedRustName}")
                    case _ => None()
                  }
                  val localTypeOpt: Option[String] =
                    if (b0.isLit || failed || isPlace(inv.args(i))) None()
                    else if (b0.kind == "int") Some("i128")
                    else if (b0.kind == "bool") Some("bool")
                    else if (b0.kind == "enum" || b0.kind == "other") dataTypeOpt
                    else None()
                  val b: RV = localTypeOpt match {
                    case Some(lt) =>
                      // fresh against the quantified variables in scope, which a later argument may
                      // read (name audit F2: a quantified variable `arg__0` read as this local)
                      var local = s"arg__$argLocals"
                      while (ops.ISZOps(for (q <- qvars) yield q._1).contains(local)) {
                        local = s"${local}_"
                      }
                      argLocals = argLocals + 1
                      lets = lets :+ st"let $local: $lt = ${b0.text};"
                      b0(text = st"$local")
                    case _ => b0
                  }
                  val (_, text) = fit(b, t, s"the argument ${prm.id.value} of $k", inv.args(i).posOpt)
                  bound = bound + prm.id.value ~> b
                  execArgs = execArgs :+ text
                case _ => return fail(pos, s"the type of the parameter ${prm.id.value} of $k")
              }
            }
            @pure def withLets(v: RV): RV = {
              if (lets.isEmpty) {
                return v
              }
              return v(text = st"({ ${(lets, " ")} ${v.text} })")
            }
            if (failed) {
              return fail(None(), "")
            }
            val rt: AadlType = libType(m.sig.returnType) match {
              case Some(t) => t
              case _ => return fail(pos, s"the result type of $k")
            }
            m match {
              case bm: org.sireum.hamr.ir.GclBodyMethod =>
                val body: SAST.Exp = bm.method.bodyOpt match {
                  case Some(b) if b.stmts.size == 1 =>
                    b.stmts(0) match {
                      case r: SAST.Stmt.Return if r.expOpt.nonEmpty => r.expOpt.get
                      case _ => return fail(pos, s"the body of $k")
                    }
                  case _ => return fail(pos, s"the body of $k")
                }
                val (savedBindings, savedInlining) = (bindings, inlining)
                bindings = bound
                inlining = inlining :+ k
                val v = render(body)
                bindings = savedBindings
                inlining = savedInlining
                if (failed) {
                  return fail(None(), "")
                }
                return withLets(fit(v, rt, s"the result of $k", pos)._1)
              case sm: org.sireum.hamr.ir.GclSpecMethod =>
                rt match {
                  case bt: BaseType if bt.name == "Base_Types::Boolean" =>
                  case _ => return fail(pos, s"a call of the spec function $k, whose result is not a boolean")
                }
                reachedSpecMethods = reachedSpecMethods + k ~> sm
                return withLets(RV(text = st"crate::libraries::$lib::${mi.id}__developer_checker(${(execArgs, ", ")})",
                  kind = "bool", lo = 0, hi = 0, isLit = F, enumType = None()))
              case _ => return fail(pos, s"the call ${inv.prettyST.render}")
            }
          case _ => return fail(pos, "a call of anything but a GUMBO library function")
        }
      }

      @pure def enumSide(x: RV, other: RV): ST = {
        if (x.kind == "enumLit") {
          other.enumType match {
            case Some(et) => return st"data::${tp.getTypeNameProvider(et).qualifiedRustName}::${x.text}"
            case _ => return x.text
          }
        }
        return x.text
      }

      @pure def qvarOpt(name: String): Option[RV] = {
        for (q <- qvars if q._1 == name) {
          return Some(q._2)
        }
        return None()
      }

      @pure def withGuard(g: SAST.Exp, negated: B, e: SAST.Exp): RV = {
        val saved = guards
        guards = guards :+ ((g, negated))
        val r = render(e)
        guards = saved
        return r
      }

      // The spec text of `e`, as data_inv's predicate states it, for a quantifier's helper: the
      // invariant's fields on `value`, library calls through data_inv (another crate here), and the
      // quantified variables in scope, i128 parameters or loop variables there, as ints
      @pure def spec(e: SAST.Exp): ST = {
        var substitutions: Map[String, String] = Map.empty[String, String] + "this" ~> "value"
        rep(root) match {
          case rt: RecordType =>
            for (f <- rt.fields.keys) {
              substitutions = substitutions + f ~> s"value.$f"
            }
          case _ =>
        }
        val e2: SAST.Exp =
          if (qvars.isEmpty) e
          else GumboRustLibraryExec.AsInt(for (q <- qvars) yield q._1).transform_langastExp(e).getOrElse(e)
        return SlangExpUtil.rewriteExpH(
          rexp = e2, owner = comp.classifier, optComponent = Some(comp), context = SlangExpUtil.Context.datatype_invariant,
          substitutions = substitutions, inRequires = F, inEnsures = F, target = SlangExpUtil.TargetLanguage.verus,
          tp = tp, aadlTypes = types,
          store = SlangExpUtil.withLibraryPaths(SlangExpUtil.sysProofLibraryPaths, store),
          reporter = Reporter.create)
      }

      // the facts a quantifier's helper requires: the guards and ranges that dominate it
      @pure def facts(): ISZ[ST] = {
        var ret: ISZ[ST] = ISZ()
        for (g <- guards) {
          ret = ret :+ (if (g._2) st"!(${spec(g._1)})" else spec(g._1))
        }
        return ret ++ rangeFacts
      }

      // A quantifier over a range of Z (plan step 9d): a call of a generated helper that loops
      // over the range, verified equal to the quantifier as data_inv states it.  It takes `value`
      // and the enclosing quantified variables, and requires (and keeps as loop invariants) the
      // guards and ranges that dominate the quantifier, which the body's safety may need.  Its
      // name extends the clause checker's, made unique in the module.
      @pure def quantRange(q: SAST.Exp.QuantRange): RV = {
        val pos = q.posOpt
        if (inlining.nonEmpty) {
          return fail(pos, "a quantifier in a GUMBO library function an invariant calls")
        }
        if (q.fun.params.size != 1 || q.fun.params(0).idOpt.isEmpty) {
          return fail(pos, "a quantifier without a single named variable")
        }
        val bodyExp: SAST.Exp = q.fun.exp match {
          case se: SAST.Stmt.Expr => se.exp
          case _ => return fail(pos, "a quantifier whose body is not an expression")
        }
        // the variable is a spec `int` in data_inv, and a machine integer elsewhere in its body
        // (e.g. a library call's argument) would be ill-typed there (Codex's review of step 9)
        @strictpure def isZ(e: SAST.Exp): B = e.typedOpt match {
          case Some(t: SAST.Typed.Name) => t.ids == SAST.Typed.zName
          case _ => F
        }
        if (!isZ(q.lo) || !isZ(q.hi)) {
          return fail(pos, "a quantifier whose range is not over Z (e.g. over a machine integer type)")
        }
        val v = q.fun.params(0).idOpt.get.value
        if (v == "value") {
          return fail(pos, "a quantified variable named value (the checker's parameter)")
        }
        if (qvarOpt(v).nonEmpty) {
          // its range would be rendered inside its own binder's scope (implementation-plan review V10)
          return fail(pos, s"a quantified variable $v that has the name of an enclosing one")
        }
        val scan = TriggerScan(v)
        scan.transform_langastExp(bodyExp)
        if (!scan.found) {
          return fail(pos, s"a quantifier whose variable $v is not an index nor a library call's argument outside the quantifiers nested in it (Verus needs a trigger)")
        }
        val enclosing = qvars
        val (savedQvars, savedGuards, savedRanges) = (qvars, guards, rangeFacts)
        // inside the helper, the enclosing quantified variables are parameters (its bounds too are
        // computed there)
        qvars = for (x <- enclosing) yield (x._1, x._2(text = st"${x._1}"))
        val lo = render(q.lo)
        val hi = render(q.hi)
        qvars = savedQvars
        if (failed) {
          return fail(None(), "")
        }
        if (lo.kind != "int" || hi.kind != "int") {
          return fail(pos, "a quantifier whose bounds are not integers")
        }
        val taken: ISZ[String] = (for (x <- qvars) yield x._1) :+ v :+ "value"
        @pure def fresh(base: String, others: ISZ[String]): String = {
          var n = base
          while (ops.ISZOps(taken ++ others).contains(n)) {
            n = s"${n}_"
          }
          return n
        }
        val loopVar = fresh(s"q__$v", ISZ())
        val loName = fresh("q__lo", ISZ(loopVar))
        val hiName = fresh("q__hi", ISZ(loopVar, loName))
        val rName = fresh("r", ISZ(loopVar, loName, hiName))
        // a module-level name no other function has, nor a quantified variable in scope where
        // the helper is called (a parameter of an enclosing helper would shadow it)
        val inModule: HashSSet[String] = moduleNames.get(module).get
        var name = s"${checker}__q$helperCount"
        while (inModule.contains(name) || ops.ISZOps(taken).contains(name)) {
          name = s"${name}_"
        }
        moduleNames = moduleNames + module ~> (inModule + name)
        helperCount = helperCount + 1
        val entryFacts = facts()
        val loS = spec(q.lo)
        val hiS = spec(q.hi)
        val whole = spec(q)
        val sofar = SAST.Exp.Ident(
          id = SAST.Id(value = loopVar, attr = SAST.Attr(posOpt = None())),
          attr = SAST.ResolvedAttr(posOpt = None(), resOpt = None(), typedOpt = q.hi.typedOpt))
        val partial = spec(q(hi = sofar, hiExact = F))
        val cmp: String = if (q.hiExact) "<=" else "<"
        val qHi: Z = if (q.hiExact) hi.hi else hi.hi - 1
        val qv = RV(text = st"$loopVar", kind = "int", lo = lo.lo, hi = if (qHi < lo.lo) lo.lo else qHi, isLit = F, enumType = None())
        qvars = (for (x <- enclosing) yield (x._1, x._2(text = st"${x._1}"))) :+ ((v, qv))
        guards = ISZ()
        rangeFacts = entryFacts :+ st"$loS <= $v && $v $cmp $hiS"
        val body = render(bodyExp)
        qvars = savedQvars
        guards = savedGuards
        rangeFacts = savedRanges
        if (failed) {
          return fail(None(), "")
        }
        if (body.kind != "bool") {
          return fail(pos, "a quantifier whose body is not a boolean expression")
        }
        val params: ISZ[ST] = ISZ[ST](st"value: data::${tp.getTypeNameProvider(rep(root)).qualifiedRustName}") ++
          (for (x <- enclosing) yield st"${x._1}: i128")
        val req: Option[ST] =
          if (entryFacts.isEmpty) None()
          else Some(
            st"""
                |  requires
                |    ${(entryFacts, ",\n")},""")
        val factInvs: Option[ST] = if (entryFacts.isEmpty) None() else Some(st"${(entryFacts, ",\n")},")
        val bodyCheck: ST = if (q.isForall) st"!${body.text}" else body.text
        val found: String = if (q.isForall) "false" else "true"
        val notFound: String = if (q.isForall) "true" else "false"
        val partialInv: ST = if (q.isForall) partial else st"!($partial)"
        val sig: ST = st"fn $name(${(params, ", ")}) -> ($rName: bool)$req"
        clauseHelpers = clauseHelpers :+ (
          if (q.hiExact)
            st"""// ${if (q.isForall) "forall" else "exists"} in invariant clause $checker, over its range
                |$sig
                |  ensures
                |    $rName == ($whole),
                |{
                |  let $loName: i128 = ${lo.text};
                |  let $hiName: i128 = ${hi.text};
                |  if $loName > $hiName {
                |    return $notFound;
                |  }
                |  let mut $loopVar: i128 = $loName;
                |  loop
                |    invariant
                |      $factInvs
                |      $loName == $loS,
                |      $hiName == $hiS,
                |      $loName <= $loopVar,
                |      $loopVar <= $hiName,
                |      $partialInv,
                |    decreases $hiName - $loopVar,
                |  {
                |    if $bodyCheck {
                |      return $found;
                |    }
                |    if $loopVar == $hiName {
                |      return $notFound;
                |    }
                |    $loopVar = $loopVar + 1i128;
                |  }
                |}"""
          else
            st"""// ${if (q.isForall) "forall" else "exists"} in invariant clause $checker, over its range
                |$sig
                |  ensures
                |    $rName == ($whole),
                |{
                |  let $loName: i128 = ${lo.text};
                |  let $hiName: i128 = ${hi.text};
                |  let mut $loopVar: i128 = $loName;
                |  while $loopVar < $hiName
                |    invariant
                |      $factInvs
                |      $loName == $loS,
                |      $hiName == $hiS,
                |      $loName <= $loopVar,
                |      $loopVar <= $hiName || $loopVar == $loName,
                |      $partialInv,
                |    decreases $hiName - $loopVar,
                |  {
                |    if $bodyCheck {
                |      return $found;
                |    }
                |    $loopVar = $loopVar + 1i128;
                |  }
                |  $notFound
                |}""")
        val args: ISZ[ST] = ISZ[ST](st"value") ++ (for (x <- enclosing) yield x._2.text)
        return RV(text = st"$name(${(args, ", ")})", kind = "bool", lo = 0, hi = 0, isLit = F, enumType = None())
      }

      @pure def binary(b: SAST.Exp.Binary): RV = {
        val op = b.op
        val pos = b.posOpt
        if (op == SAST.Exp.BinaryOp.And || op == SAST.Exp.BinaryOp.CondAnd ||
          op == SAST.Exp.BinaryOp.Or || op == SAST.Exp.BinaryOp.CondOr ||
          op == SAST.Exp.BinaryOp.Imply || op == SAST.Exp.BinaryOp.CondImply) {
          val l = render(b.left)
          // the right operand is evaluated only where the left one allows it (plan step 9d: a
          // quantifier's helper there requires it)
          val isOr: B = op == SAST.Exp.BinaryOp.Or || op == SAST.Exp.BinaryOp.CondOr
          val r = withGuard(b.left, isOr, b.right)
          if (l.kind != "bool" || r.kind != "bool") {
            return fail(pos, s"the operator $op on non-boolean operands")
          }
          // short-circuit, so a guard protects what follows it (O6)
          val text: ST =
            if (op == SAST.Exp.BinaryOp.And || op == SAST.Exp.BinaryOp.CondAnd) st"(${l.text} && ${r.text})"
            else if (op == SAST.Exp.BinaryOp.Or || op == SAST.Exp.BinaryOp.CondOr) st"(${l.text} || ${r.text})"
            else st"(!${l.text} || ${r.text})"
          return l(text = text)
        }
        if (op == SAST.Exp.BinaryOp.Eq || op == SAST.Exp.BinaryOp.Ne || op == SAST.Exp.BinaryOp.Lt ||
          op == SAST.Exp.BinaryOp.Le || op == SAST.Exp.BinaryOp.Gt || op == SAST.Exp.BinaryOp.Ge) {
          val l = render(b.left)
          val r = render(b.right)
          val boolRes = RV(text = st"", kind = "bool", lo = 0, hi = 0, isLit = F, enumType = None())
          if (l.kind == "int" && r.kind == "int") {
            return boolRes(text = st"(${l.text} $op ${r.text})")
          }
          if (op == SAST.Exp.BinaryOp.Eq || op == SAST.Exp.BinaryOp.Ne) {
            if (l.kind == "bool" && r.kind == "bool") {
              return boolRes(text = st"(${l.text} $op ${r.text})")
            }
            val lEnum = l.kind == "enum" || l.kind == "enumLit"
            val rEnum = r.kind == "enum" || r.kind == "enumLit"
            if (lEnum && rEnum && !(l.kind == "enumLit" && r.kind == "enumLit")) {
              return boolRes(text = st"(${enumSide(l, r)} $op ${enumSide(r, l)})")
            }
            if (l.kind == "other" || r.kind == "other") {
              return fail(pos, "equality of records or arrays")
            }
          }
          return fail(pos, s"the comparison $op on these operands")
        }
        if (op == SAST.Exp.BinaryOp.Add || op == SAST.Exp.BinaryOp.Sub || op == SAST.Exp.BinaryOp.Mul ||
          op == SAST.Exp.BinaryOp.Div || op == SAST.Exp.BinaryOp.Rem) {
          val l = render(b.left)
          val r = render(b.right)
          if (l.kind != "int" || r.kind != "int") {
            return fail(pos, s"the operator $op on non-integer operands")
          }
          if (op == SAST.Exp.BinaryOp.Add) {
            return intRV(st"(${l.text} + ${r.text})", l.lo + r.lo, l.hi + r.hi, F, pos)
          } else if (op == SAST.Exp.BinaryOp.Sub) {
            return intRV(st"(${l.text} - ${r.text})", l.lo - r.hi, l.hi - r.lo, F, pos)
          } else if (op == SAST.Exp.BinaryOp.Mul) {
            val cs: ISZ[Z] = ISZ(l.lo * r.lo, l.lo * r.hi, l.hi * r.lo, l.hi * r.hi)
            val lo = minOf(cs)
            val hi = maxOf(cs)
            val res = intRV(st"(${l.text} * ${r.text})", lo, hi, F, pos)
            if (!l.isLit && !r.isLit && res.kind == "int") {
              // Z3 doesn't bound a product of two unknowns by itself.  The bound is proved where
              // the product is evaluated, under the guards that dominate it (an operand may need
              // one, e.g. a divisor that is nonzero only there; implementation review)
              return res(text =
                st"""({ proof { assert($lo <= ${l.text} * ${r.text} <= $hi) by (nonlinear_arith)
                    |  requires ${l.lo} <= ${l.text} <= ${l.hi}, ${r.lo} <= ${r.text} <= ${r.hi}; } (${l.text} * ${r.text}) })""")
            }
            return res
          } else {
            // Verus specs divide Euclidean, Rust and Slang truncate: equal only when neither
            // operand can be negative
            if (l.lo < 0 || r.lo < 0) {
              return fail(pos, s"signed ${if (op == SAST.Exp.BinaryOp.Div) "division" else "remainder"} (Verus specs round it differently from Rust and Slang for negative operands)")
            }
            if (op == SAST.Exp.BinaryOp.Div) {
              return intRV(st"(${l.text} / ${r.text})", 0, l.hi, F, pos)
            }
            return intRV(st"(${l.text} % ${r.text})", 0, if (r.hi > 0) r.hi - 1 else 0, F, pos)
          }
        }
        return fail(pos, s"the operator $op")
      }

      val v = render(exp)
      if (!failed && v.kind != "bool") {
        fail(exp.fullPosOpt, "it is not a boolean expression")
      }
      return (v.text, proofs, !failed)
    }

    // The checks of D_Inv_Failure_<T> for the value at `valueExpr` of the type keyed `key`: its own
    // clauses, then its fields' (records) or elements' (arrays, a loop per level; `idx` are the
    // enclosing loops' index variables and bounds).  Mirrors the D_Inv_<T> checker.
    @pure def failureChecks(key: String, valueExpr: String, path: String, idx: ISZ[(String, Z)]): ISZ[ST] = {
      val info = infos.get(key).get
      var r: ISZ[ST] = ISZ()
      val indexArgs: ISZ[String] = for (k <- 0 until failureIndices) yield if (k < idx.size) idx(k)._1 else "0"
      val depth: Z = if (idx.size < failureIndices) idx.size else failureIndices
      var i: Z = 0
      while (i < info.clausePredicates.size && i < info.clauseIds.size) {
        r = r :+
          st"""if !crate::${info.module}::${clauseCheckerName(info.clausePredicates(i))}($valueExpr) {
              |  return Some(crate::DInvFailure { clause: "${info.aadlTypeName}::${info.clauseIds(i)}", field: "$path", index: [${(indexArgs, ", ")}], depth: $depth });
              |}"""
        i = i + 1
      }
      types.typeMap.get(info.aadlTypeName) match {
        case Some(t0) =>
          rep(t0) match {
            case at: ArrayType =>
              val ek = rep(at.baseType).name
              if (infos.get(ek).nonEmpty && infos.get(ek).get.hasDInv) {
                val n = at.dimensions(0)
                val iv = s"i${idx.size}"
                val outer: ISZ[ST] = for (o <- idx) yield st"0 <= ${o._1} < ${o._2},"
                r = r :+
                  st"""let mut $iv: usize = 0;
                      |while $iv < $n
                      |  invariant
                      |    ${(outer, "\n")}
                      |    0 <= $iv <= $n,
                      |  decreases $n - $iv,
                      |{
                      |  ${(failureChecks(key = ek, valueExpr = s"$valueExpr[$iv]", path = s"$path[]", idx = idx :+ ((iv, n))), "\n")}
                      |  $iv = $iv + 1;
                      |}"""
              }
            case _ =>
              for (f <- info.dInvFields) {
                val fieldPath: String = if (path == "") f._1 else s"$path.${f._1}"
                r = r ++ failureChecks(key = f._2, valueExpr = s"$valueExpr.${f._1}", path = fieldPath, idx = idx)
              }
          }
        case _ =>
      }
      return r
    }

    for (entry <- infos.entries if entry._2.hasDInv) {
      val info = entry._2
      types.typeMap.get(info.aadlTypeName) match {
        case Some(t0) =>
          val t = rep(t0)
          val simple = simpleName(info)
          val qualifiedType = s"data::${info.rustTypeName}"
          val specMod = s"${GumboRustDataInv.crateName}::${info.module}"
          var items: ISZ[ST] = ISZ()
          var conjuncts: ISZ[ST] = ISZ()

          // one checker per own clause
          GumboRustDataInv.gclInfo(t, symbolTable) match {
            case Some(gcl) =>
              var i: Z = 0
              for (inv <- gcl.annex.invariants if i < info.clausePredicates.size) {
                val specName = info.clausePredicates(i)
                val name = clauseCheckerName(specName)
                val (body, proofs, ok) = renderClause(root = t, exp = inv.exp,
                  label = s"Data invariant ${inv.id} of ${t.name}", checker = name, module = info.module,
                  comp = symbolTable.componentMap.get(ISZ(t.name)).get)
                if (ok) {
                  items = items ++ clauseHelpers
                  val proofBlock: Option[ST] =
                    if (proofs.isEmpty) None()
                    else Some(
                      st"""proof {
                          |  ${(proofs, "\n")}
                          |}""")
                  items = items :+
                    st"""// invariant ${inv.id}
                        |pub fn $name(value: $qualifiedType) -> (r: bool)
                        |  ensures r == $specMod::$specName(value),
                        |{
                        |  $proofBlock
                        |  $body
                        |}"""
                }
                conjuncts = conjuncts :+ st"$name(value)"
                i = i + 1
              }
            case _ =>
          }

          val dInvBody: ST = t match {
            case at: ArrayType =>
              val ei = infos.get(rep(at.baseType).name).get
              val n = at.dimensions(0)
              // The proof needs the elements' D-Inv only as a whole, so its definition is hidden: an
              // element clause whose trigger's instances make new ones (a[i] <= a[i + 1]) would
              // otherwise send Z3 into a matching loop (plan step 9d).  A loop-prone element is
              // stated through its opaque wrapper, as the array's D-Inv states it, related to the
              // element checker's result by the eq lemma before each check, for both the early
              // return and the invariant (plan step 26)
              val eiMod = s"${GumboRustDataInv.crateName}::${ei.module}"
              val check =
                st"""if !crate::${ei.module}::${checkerName(simpleName(ei))}(value[i]) {
                    |  return false;
                    |}"""
              val step: ST =
                if (ei.loopProne)
                  st"""proof { $eiMod::${GumboRustDataInv.nestedEqName(simpleName(ei))}(value[i as int]); }
                      |$check"""
                else check
              val loop =
                st"""hide($eiMod::${GumboRustDataInv.dInvName(simpleName(ei))});
                    |let mut i: usize = 0;
                    |while i < $n
                    |  invariant
                    |    0 <= i <= $n,
                    |    forall|j: int| 0 <= j < i ==> $eiMod::${GumboRustDataInv.containedDInvName(ei, simpleName(ei))}(#[trigger] value[j]),
                    |  decreases $n - i,
                    |{
                    |  $step
                    |  i = i + 1;
                    |}"""
              if (conjuncts.isEmpty)
                st"""$loop
                    |true"""
              else
                st"""$loop
                    |${(conjuncts, " && ")}"""
            case _ =>
              var cs = conjuncts
              // a field of a loop-prone type: T's D-Inv states its opaque wrapper, which the eq lemma
              // relates to the field checker's result, both ways, before the (short-circuit)
              // conjunction (plan step 26)
              var eqs: ISZ[ST] = ISZ()
              for (f <- info.dInvFields) {
                val fi = infos.get(f._2).get
                cs = cs :+ st"crate::${fi.module}::${checkerName(simpleName(fi))}(value.${f._1})"
                if (fi.loopProne) {
                  eqs = eqs :+ st"${GumboRustDataInv.crateName}::${fi.module}::${GumboRustDataInv.nestedEqName(simpleName(fi))}(value.${f._1});"
                }
              }
              val conj: ST = if (cs.isEmpty) st"true" else st"${(cs, " &&\n")}"
              if (eqs.isEmpty) conj
              else
                st"""proof {
                    |  ${(eqs, "\n")}
                    |}
                    |$conj"""
          }

          items = items :+
            st"""// D-Inv of ${info.aadlTypeName}: its own clauses and those of the types it contains
                |pub fn ${checkerName(simple)}(value: $qualifiedType) -> (r: bool)
                |  ensures r == $specMod::${GumboRustDataInv.dInvName(simple)}(value),
                |{
                |  $dInvBody
                |}
                |
                |// for an event data port: no value, or a value that satisfies D-Inv
                |pub fn ${guardCheckerName(simple)}(value: Option<$qualifiedType>) -> (r: bool)
                |  ensures r == $specMod::${GumboRustDataInv.dInvGuardName(simple)}(value),
                |{
                |  match value {
                |    Some(v) => ${checkerName(simple)}(v),
                |    None => true,
                |  }
                |}
                |
                |// the first clause of D-Inv of ${info.aadlTypeName} that `value` breaks, or None (for test
                |// messages; safe, but not proved to agree with ${checkerName(simple)}: the tests check that)
                |pub fn ${failureName(simple)}(value: $qualifiedType) -> (r: Option<crate::DInvFailure>)
                |{
                |  ${(failureChecks(key = entry._1, valueExpr = "value", path = "", idx = ISZ()), "\n")}
                |  None
                |}"""
          addItems(info.module, items)
        case _ =>
      }
    }

    if (moduleItems.isEmpty) {
      return ISZ()
    }

    val rootDir = s"${options.sel4OutputDir.get}/crates/$crateName"
    var resources: ISZ[Resource] = ISZ()

    for (m <- moduleItems.entries) {
      val content =
        st"""${CommentTemplate.doNotEditComment_slash}
            |
            |use vstd::prelude::*;
            |use data::*;
            |
            |verus! {
            |
            |  ${(m._2, "\n\n")}
            |
            |}
            |"""
      resources = resources :+ ResourceUtil.createResource(s"$rootDir/src/${m._1}.rs", content, T)
    }

    // The developer's checker realizations of the library spec methods a checker calls (plan step
    // 8c, R12): preserved files, included by an overwritten module per library
    var libsReached: HashSMap[String, ISZ[String]] = HashSMap.empty // library -> its methods' files
    for (e <- reachedSpecMethods.entries) {
      val lib = ops.StringOps(e._1).substring(0, ops.StringOps(e._1).indexOf(':'))
      val sm = e._2
      val f = sm.id
      var params: ISZ[ST] = ISZ()
      var args: ISZ[String] = ISZ()
      for (prm <- sm.sig.params) {
        val ids: ISZ[String] = for (id <- prm.tipe.asInstanceOf[SAST.Type.Named].name.ids) yield id.value
        val t = rep(types.getTypeByPathOpt(ids).get)
        params = params :+ st"${prm.id.value}: ${tp.getTypeNameProvider(t).qualifiedRustName}"
        args = args :+ prm.id.value
      }
      var resName: String = "res"
      while (ops.ISZOps(args).contains(resName)) {
        resName = s"${resName}_"
      }
      val file = s"${f}.developer_checker.rs"
      resources = resources :+ ResourceUtil.createResourceH(
        path = s"$rootDir/src/${GumboRustDataInv.librariesModule}/$lib/$file",
        content =
          st"""${CommentTemplate.safeToEditComment_slash}
              |
              |// The developer's executable realization of the GUMBO spec function $lib::$f for the
              |// data-invariant checkers, which call it where an invariant calls $f.  Verus checks that
              |// it equals the spec (data_inv's ${f}__developer_verus) and is safe on any value.
              |// Written once, never overwritten.
              |
              |verus! {
              |
              |  pub fn ${f}__developer_checker(${(params, ", ")}) -> ($resName: bool)
              |    ensures
              |      $resName == ${GumboRustDataInv.libraryModulePath(lib)}::${f}_spec(${(args, ", ")}),
              |  {
              |    // This default is right only while ${f}__developer_verus is the default `true`:
              |    // realize the spec you wrote there here too
              |    true
              |  }
              |
              |}
              |""",
        overwrite = F, isDatatype = T)
      val sofar: ISZ[String] = libsReached.get(lib) match {
        case Some(fs) => fs
        case _ => ISZ[String]()
      }
      libsReached = libsReached + lib ~> (sofar :+ file)
    }
    for (e <- libsReached.entries) {
      resources = resources :+ ResourceUtil.createResource(s"$rootDir/src/${GumboRustDataInv.librariesModule}/${e._1}.rs",
        st"""${CommentTemplate.doNotEditComment_slash}
            |
            |// The developer's checker realizations of the GUMBO library ${e._1}'s spec functions
            |
            |use vstd::prelude::*;
            |use data::*;
            |
            |${(for (f <- e._2) yield st"""include!("${e._1}/$f");""", "\n")}
            |""", T)
    }
    if (libsReached.nonEmpty) {
      resources = resources :+ ResourceUtil.createResource(s"$rootDir/src/${GumboRustDataInv.librariesModule}.rs",
        st"""${CommentTemplate.doNotEditComment_slash}
            |
            |${(for (l <- libsReached.keys) yield st"pub mod $l;", "\n")}
            |""", T)
    }
    val rootMods: ISZ[ST] = (for (m <- moduleItems.keys) yield st"pub mod $m;") ++
      (if (libsReached.isEmpty) ISZ[ST]() else ISZ[ST](st"pub mod ${GumboRustDataInv.librariesModule};"))

    // the crate root declares the failure types next to the package modules
    for (m <- moduleItems.keys if m == failureTypeName || m == failureKindTypeName) {
      reporter.error(None(), MicrokitCodegen.toolName,
        s"The AADL package $m has data invariants, and data_inv_exec declares a type $m of its own next to the package's module; rename the package")
    }

    { // src/lib.rs
      val content =
        st"""#![cfg_attr(not(test), no_std)]
            |
            |${RustUtil.defaultCrateLevelAttributes}
            |
            |${CommentTemplate.doNotEditComment_slash}
            |
            |// The executable data-invariant checkers of the GUMBO data types, each verified equal to
            |// its spec predicate in data_inv (and so safe on any value), one module per AADL package
            |
            |use vstd::prelude::*;
            |
            |${(rootMods, "\n")}
            |
            |verus! {
            |
            |/// Where a value breaks its type's data invariant (D_Inv_Failure_<T>): the clause
            |/// (`<Pkg>::<T>::<id>`), the field it applies to (empty for the value itself, `[]` per array
            |/// level) and the indices of the first $failureIndices array levels (`depth` of them are set).
            |#[derive(Clone, Copy, Debug, PartialEq, Eq)]
            |pub struct DInvFailure {
            |  pub clause: &'static str,
            |  pub field: &'static str,
            |  pub index: [usize; $failureIndices],
            |  pub depth: usize,
            |}
            |
            |}
            |
            |impl DInvFailure {
            |  /// the field path with the recorded indices filled in, written to `f`
            |  fn write_field(&self, f: &mut core::fmt::Formatter<'_>, with_indices: bool) -> core::fmt::Result {
            |    let mut rest = self.field;
            |    let mut k: usize = 0;
            |    while let Some(p) = rest.find("[]") {
            |      write!(f, "{}", &rest[..p])?;
            |      if with_indices && k < self.depth {
            |        write!(f, "[{}]", self.index[k])?;
            |      } else {
            |        write!(f, "[]")?;
            |      }
            |      k = k + 1;
            |      rest = &rest[p + 2..];
            |    }
            |    write!(f, "{}", rest)
            |  }
            |
            |  /// the clause and field without the indices, so that proptest counts rejections by kind
            |  pub fn without_indices(&self) -> DInvFailureKind {
            |    DInvFailureKind(*self)
            |  }
            |}
            |
            |/// `the data invariant <clause> (field <path with indices>)`
            |impl core::fmt::Display for DInvFailure {
            |  fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
            |    write!(f, "the data invariant {}", self.clause)?;
            |    if !self.field.is_empty() {
            |      write!(f, " (field ")?;
            |      self.write_field(f, true)?;
            |      write!(f, ")")?;
            |    }
            |    Ok(())
            |  }
            |}
            |
            |/// A DInvFailure displayed without its indices
            |pub struct DInvFailureKind(pub DInvFailure);
            |
            |impl core::fmt::Display for DInvFailureKind {
            |  fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
            |    write!(f, "the data invariant {}", self.0.clause)?;
            |    if !self.0.field.is_empty() {
            |      write!(f, " (field ")?;
            |      self.0.write_field(f, false)?;
            |      write!(f, ")")?;
            |    }
            |    Ok(())
            |  }
            |}
            |"""
      resources = resources :+ ResourceUtil.createResource(s"$rootDir/src/lib.rs", content, T)
    }

    { // Cargo.toml
      val content =
        st"""${CommentTemplate.safeToEditComment_hash}
            |
            |[package]
            |name = "$crateName"
            |version = "0.1.0"
            |edition = "2021"
            |
            |[dependencies]
            |data = { path="../data" }
            |${GumboRustDataInv.crateName} = { path="../${GumboRustDataInv.crateName}" }
            |
            |${RustUtil.verusCargoDependencies(store)}
            |
            |${RustUtil.commonCargoTomlEntries}
            |"""
      resources = resources :+ ResourceUtil.createResourceH(path = s"$rootDir/Cargo.toml", content = content, overwrite = F, isDatatype = T)
    }

    { // rust-toolchain.toml
      resources = resources :+ ResourceUtil.createResourceH(path = s"$rootDir/rust-toolchain.toml",
        content = RustUtil.defaultRustToolChainToml(store), overwrite = F, isDatatype = T)
    }

    { // Makefile: the system `verus` target runs `make -C crates/data_inv_exec verus`
      resources = resources :+ ResourceUtil.createResource(s"$rootDir/Makefile",
        GumboRustDataInv.verusCrateMakefile(crateName, "the executable data-invariant checkers against their specs"), T)
    }

    return resources
  }
}
