// #Sireum
package org.sireum.hamr.codegen.microkit.plugins.gumbo

import org.sireum._
import org.sireum.hamr.codegen.common.CommonUtil.Store
import org.sireum.hamr.codegen.common.resolvers.GclResolver
import org.sireum.hamr.codegen.common.symbols.GclAnnexLibInfo
import org.sireum.hamr.codegen.common.types._
import org.sireum.hamr.codegen.microkit.MicrokitCodegen
import org.sireum.hamr.codegen.microkit.plugins.gumbo.SlangExpUtil.{Context, TargetLanguage}
import org.sireum.hamr.codegen.microkit.plugins.rust.types.CRustTypeProvider
import org.sireum.hamr.codegen.microkit.types.MicrokitTypeUtil
import org.sireum.hamr.ir.{GclBodyMethod, GclMethod, GclSpecMethod}
import org.sireum.lang.{ast => SAST}
import org.sireum.message.{Position, Reporter}

// The verified executable GUMBO library functions (GumboVerusInvariants-design.md O10; plan step
// 8b).  Each function of a library crate is, inside the crate's `verus!` block,
//
//   pub fn f(a: A, ..) -> (res: R)
//     requires <D-Inv of each parameter whose type has one, combined>
//     ensures res == f_spec(a, ..), <D-Inv of res, split + summary, if R has one>
//   { <body> }
//
// and Verus proves it, so nothing about a library function is trusted.  `f_spec` is the spec
// function in data_inv, which the crate re-exports (plan step 8a).
//
// A body is the GUMBO expression rendered by this file's own translation, in the machine types:
// every arithmetic operation of the model is one in the program, so Verus reports an overflow,
// a division by zero or an out-of-range index the parameters' invariants don't rule out (plan
// §5 R8).  `&`/`|`/implications short-circuit, so a guard protects what follows it (O6).  The
// spec casts back to a machine type where the exec value already is one, so the two agree
// wherever the exec code is safe.  A quantifier over an integer range becomes a call of a
// generated helper that loops over the range; the helper takes every variable in scope, and
// requires (and keeps as a loop invariant) the function's `requires` plus the guards and
// enclosing ranges that dominate the quantifier (R9).  Unbounded integers (sizes, indices,
// quantified variables) are computed in i128.  The function and its helpers reveal the opaque
// wrappers its parameters' and result's D-Invs reach (plan step 26), so a nested part's D-Inv is
// there as before.
//
// A GUMBO spec method's function delegates to the developer's `f__developer_gumbox`, which
// ensures `res == f__developer_verus(..)`, the definition of `f_spec`.
//
// A function this translation can't render keeps GUMBOX's plain-Rust rendering outside
// `verus!`, unverified and not callable from verified code, with a positioned warning (8b.4).
// So does a function that calls such a function, or that is recursive.  What it can't render:
// signed division and remainder (Verus specs divide Euclidean, Rust and Slang truncate),
// equality of records or arrays, quantifiers other than over an integer range, unbounded
// integer (Base_Types::Integer) parameters and results, floats, characters and strings, and
// calls of anything but GUMBO library functions and conversions.
object GumboRustLibraryExec {

  // a rendered subexpression
  @datatype class EV(val text: ST,
                     // "bool", "mach" (a machine integer), "z" (an unbounded integer, computed
                     // in i128), "enum", "enumLit" (an enum element, rendered against the other
                     // side of a comparison), "other" (records, arrays), or "unknown"
                     val kind: String,
                     // for "mach": its Rust type
                     val rustType: String,
                     // for "unknown": what it is
                     val what: String)

  // one library function
  @datatype class Rendered(val lib: String,
                           val name: String,
                           // rendered: the function and its helpers are in `item`
                           val ok: B,
                           // why not
                           val why: String,
                           val posOpt: Option[Position],
                           val item: ST,
                           // the library functions it calls: "<Lib>::<f>"
                           val callees: ISZ[String])

  // a library's functions: the verified ones' items, in the library's order, and the names
  // of those that keep GUMBOX's unverified rendering
  @datatype class LibraryExec(val items: ISZ[ST], val verified: ISZ[String], val unverified: ISZ[String])

  @strictpure def key(lib: String, f: String): String = s"$lib::$f"

  // Renders the variables `names` as `(<v> as int)`: inside a quantifier's helper, an enclosing
  // quantified variable is an i128 parameter, which a spec index (`a[i]`) doesn't take
  @record class AsInt(val names: ISZ[String]) extends org.sireum.hamr.ir.MTransformer {
    override def post_langastExpIdent(o: SAST.Exp.Ident): MOption[SAST.Exp] = {
      o.attr.resOpt match {
        case Some(_: SAST.ResolvedInfo.LocalVar) if ops.ISZOps(names).contains(o.id.value) =>
          return MSome(o(id = o.id(value = s"(${o.id.value} as int)"), attr = o.attr(resOpt = None())))
        case _ => return MNone()
      }
    }
  }

  @pure def baseKind(baseTypeName: String): EV = {
    val none = st""
    baseTypeName match {
      case "Base_Types::Boolean" => return EV(none, "bool", "", "")
      case "Base_Types::Integer_8" => return EV(none, "mach", "i8", "")
      case "Base_Types::Integer_16" => return EV(none, "mach", "i16", "")
      case "Base_Types::Integer_32" => return EV(none, "mach", "i32", "")
      case "Base_Types::Integer_64" => return EV(none, "mach", "i64", "")
      case "Base_Types::Unsigned_8" => return EV(none, "mach", "u8", "")
      case "Base_Types::Unsigned_16" => return EV(none, "mach", "u16", "")
      case "Base_Types::Unsigned_32" => return EV(none, "mach", "u32", "")
      case "Base_Types::Unsigned_64" => return EV(none, "mach", "u64", "")
      case "Base_Types::Integer" => return EV(none, "unknown", "", "an unbounded integer (Base_Types::Integer)")
      case x => return EV(none, "unknown", "", s"a value of type $x")
    }
  }

  // what a value of AADL type `t` is
  @pure def kindOfAadl(t: AadlType, tp: CRustTypeProvider): EV = {
    tp.getRepresentativeType(t) match {
      case bt: BaseType => return baseKind(bt.name)
      case _: EnumType => return EV(st"", "enum", "", "")
      case _: RecordType => return EV(st"", "other", "", "")
      case _: ArrayType => return EV(st"", "other", "", "")
      case x => return EV(st"", "unknown", "", s"a value of type ${x.name}")
    }
  }

  // what a value of Slang type `t` is
  @pure def kindOfTyped(t: Option[SAST.Typed], types: AadlTypes, tp: CRustTypeProvider): EV = {
    val none = st""
    t match {
      case Some(tn: SAST.Typed.Name) =>
        tn.ids match {
          case ISZ("org", "sireum", "B") => return EV(none, "bool", "", "")
          case ISZ("org", "sireum", "Z") => return EV(none, "z", "", "")
          case ISZ("org", "sireum", "S8") => return EV(none, "mach", "i8", "")
          case ISZ("org", "sireum", "S16") => return EV(none, "mach", "i16", "")
          case ISZ("org", "sireum", "S32") => return EV(none, "mach", "i32", "")
          case ISZ("org", "sireum", "S64") => return EV(none, "mach", "i64", "")
          case ISZ("org", "sireum", "U8") => return EV(none, "mach", "u8", "")
          case ISZ("org", "sireum", "U16") => return EV(none, "mach", "u16", "")
          case ISZ("org", "sireum", "U32") => return EV(none, "mach", "u32", "")
          case ISZ("org", "sireum", "U64") => return EV(none, "mach", "u64", "")
          // an array (bounded: AADL arrays have a fixed size)
          case ISZ("org", "sireum", "IS") => return EV(none, "other", "", "")
          case ISZ("org", "sireum", x) => return EV(none, "unknown", "", s"a value of type $x")
          case _ =>
            val n: String = if (tn.ids(tn.ids.lastIndex) == "Type") st"${(ops.ISZOps(tn.ids).dropRight(1), "::")}".render else st"${(tn.ids, "::")}".render
            if (types.typeMap.contains(n)) {
              return kindOfAadl(MicrokitTypeUtil.getAadlTypeFromSlangType(tn.ids, types), tp)
            }
            return EV(none, "unknown", "", s"a value of type $n")
        }
      case _ => return EV(none, "unknown", "", "an untyped expression")
    }
  }

  // The verified functions of every library (`libs`), and which functions keep GUMBOX's
  // rendering.  `developerGumbox` holds the spec methods ("<Lib>::<f>") whose
  // `f__developer_gumbox` GUMBOX generated: only those get a function (it delegates to it).
  @pure def generate(libs: ISZ[GclAnnexLibInfo],
                     developerGumbox: Set[String],
                     types: AadlTypes,
                     tp: CRustTypeProvider,
                     store: Store,
                     reporter: Reporter): Map[String, LibraryExec] = {
    var rendered: Map[String, Rendered] = Map.empty
    var order: ISZ[String] = ISZ()
    for (lib <- libs) {
      for (m <- lib.annex.methods) {
        val k = key(lib.name(0), m.id)
        rendered = rendered + k ~> renderMethod(lib, m, developerGumbox.contains(k), types, tp, store)
        order = order :+ k
      }
    }

    // a function that can reach itself through its calls is recursive, which this translation
    // doesn't verify (Verus needs a `decreases`)
    @pure def reaches(from: String, target: String): B = {
      var seen: Set[String] = Set.empty
      var work: ISZ[String] = rendered.get(from).get.callees
      while (work.nonEmpty) {
        val k = work(work.lastIndex)
        work = ops.ISZOps(work).dropRight(1)
        if (k == target) {
          return T
        }
        if (!seen.contains(k)) {
          seen = seen + k
          rendered.get(k) match {
            case Some(r) => work = work ++ r.callees
            case _ =>
          }
        }
      }
      return F
    }

    var why: Map[String, String] = Map.empty
    var whyPos: Map[String, Option[Position]] = Map.empty
    for (k <- order) {
      val r = rendered.get(k).get
      if (!r.ok) {
        if (r.why.size > 0) {
          why = why + k ~> r.why
          whyPos = whyPos + k ~> r.posOpt
        }
      } else if (reaches(k, k)) {
        why = why + k ~> "it is recursive"
        whyPos = whyPos + k ~> r.posOpt
      }
    }
    var ok: Set[String] = Set.empty
    for (k <- order if rendered.get(k).get.ok && !why.contains(k)) {
      ok = ok + k
    }
    // a function that calls an unverified one is not verified either (a fixpoint)
    var changed: B = T
    while (changed) {
      changed = F
      for (k <- order if ok.contains(k)) {
        for (c <- rendered.get(k).get.callees if !ok.contains(c) && ok.contains(k)) {
          ok = ok - k
          why = why + k ~> s"it calls $c, which is not verified"
          whyPos = whyPos + k ~> rendered.get(k).get.posOpt
          changed = T
        }
      }
    }

    var ret: Map[String, LibraryExec] = Map.empty
    for (lib <- libs) {
      val name = lib.name(0)
      var items: ISZ[ST] = ISZ()
      var verified: ISZ[String] = ISZ()
      var unverified: ISZ[String] = ISZ()
      for (m <- lib.annex.methods) {
        val k = key(name, m.id)
        if (ok.contains(k)) {
          items = items :+ rendered.get(k).get.item
          verified = verified :+ m.id
        } else {
          unverified = unverified :+ m.id
          why.get(k) match {
            case Some(w) =>
              reporter.warn(whyPos.get(k).get, MicrokitCodegen.toolName,
                s"GUMBO library function $k is not verified ($w), so verified code can't call it: it stays the unverified Rust that GUMBOX generates (GumboVerusInvariants-design.md O10, plan step 8b)")
            case _ =>
          }
        }
      }
      ret = ret + name ~> LibraryExec(items = items, verified = verified, unverified = unverified)
    }
    return ret
  }

  // The verified function of library method `m`, with its helpers, or why there is none
  @pure def renderMethod(lib: GclAnnexLibInfo,
                         m: GclMethod,
                         hasDeveloperGumbox: B,
                         types: AadlTypes,
                         tp: CRustTypeProvider,
                         store: Store): Rendered = {
    val libName = lib.name(0)
    val fnName = m.id
    val specStore = SlangExpUtil.withLibraryPaths(SlangExpUtil.externLibraryPaths, store)

    @pure def notRendered(why: String, posOpt: Option[Position]): Rendered = {
      return Rendered(lib = libName, name = fnName, ok = F, why = why,
        posOpt = if (posOpt.nonEmpty) posOpt else m.posOpt, item = st"", callees = ISZ())
    }

    @pure def aadlTypeOf(t: SAST.Type): Option[AadlType] = {
      t match {
        case tn: SAST.Type.Named =>
          // normalized as elsewhere (an enum may be spelled <Pkg>.<Enum>.Type)
          val ids: ISZ[String] = for (id <- tn.name.ids) yield id.value
          types.getTypeByPathOpt(ids) match {
            case Some(at) => return Some(tp.getRepresentativeType(at))
            case _ => return None()
          }
        case _ => return None()
      }
    }

    // the signature
    var params: ISZ[(String, String)] = ISZ() // (name, Rust type)
    var paramTypes: ISZ[AadlType] = ISZ()
    var requires: ISZ[ST] = ISZ()
    for (p <- m.sig.params) {
      aadlTypeOf(p.tipe) match {
        case Some(at) =>
          val k = kindOfAadl(at, tp)
          if (k.kind == "unknown") {
            return notRendered(s"its parameter ${p.id.value} is ${k.what}", p.id.attr.posOpt)
          }
          params = params :+ ((p.id.value, tp.getTypeNameProvider(at).qualifiedRustName))
          paramTypes = paramTypes :+ at
          GumboRustDInvContracts.dInvOf(at, tp, store) match {
            case Some(info) => requires = requires :+ GumboRustDInvContracts.combined(info, p.id.value, s"parameter ${p.id.value}").prettyST
            case _ =>
          }
        case _ => return notRendered(s"the type of its parameter ${p.id.value} is not a data type of the model", p.id.attr.posOpt)
      }
    }
    val retType: AadlType = aadlTypeOf(m.sig.returnType) match {
      case Some(at) =>
        val k = kindOfAadl(at, tp)
        if (k.kind == "unknown") {
          return notRendered(s"its result is ${k.what}", m.posOpt)
        }
        at
      case _ => return notRendered("its result type is not a data type of the model", m.posOpt)
    }
    val paramNames: ISZ[String] = for (p <- params) yield p._1
    // the result's name differs from every parameter's (Verus rejects a collision)
    var resName: String = "res"
    while (ops.ISZOps(paramNames).contains(resName)) {
      resName = s"${resName}_"
    }
    var ensures: ISZ[ST] = ISZ(st"$resName == ${fnName}_spec(${(paramNames, ", ")})")
    // The parameters' and the result's D-Invs state a loop-prone part through its opaque wrapper
    // (plan step 26); the function and its helpers reveal those wrappers, so their proofs (a
    // nested argument's D-Inv, an index or division a nested clause makes safe, the result's
    // D-Inv) see the D-Invs as before the wrappers
    val reveals: ISZ[ST] = GumboRustDInvContracts.revealNested(paramTypes :+ retType, tp, store)
    @pure def withReveals(first: ST): ST = {
      if (reveals.isEmpty) {
        return first
      }
      return (
        st"""proof {
            |  ${(reveals, "\n")}
            |}
            |$first""")
    }
    GumboRustDInvContracts.dInvOf(retType, tp, store) match {
      case Some(info) =>
        for (e <- GumboRustDInvContracts.split(info, resName, "result", T, store)) {
          ensures = ensures :+ e.prettyST
        }
      case _ =>
    }

    @pure def fnItem(helpers: ISZ[ST], body: ST): ST = {
      val req: Option[ST] =
        if (requires.isEmpty) None()
        else Some(
          st"""
              |  requires
              |    ${(requires, ",\n")},""")
      return st"""${(helpers, "\n\n")}${if (helpers.isEmpty) "" else "\n\n"}pub fn $fnName(${(for (p <- params) yield st"${p._1}: ${p._2}", ", ")}) -> ($resName: ${tp.getTypeNameProvider(retType).qualifiedRustName})$req
                 |  ensures
                 |    ${(ensures, ",\n")},
                 |{
                 |  ${withReveals(body)}
                 |}"""
    }

    m match {
      case _: GclSpecMethod =>
        if (!hasDeveloperGumbox) {
          // GUMBOX didn't generate the developer's realization, so there is nothing to delegate to
          return notRendered("", None())
        }
        return Rendered(lib = libName, name = fnName, ok = T, why = "", posOpt = m.posOpt,
          item = fnItem(ISZ(), st"${fnName}__developer_gumbox(${(paramNames, ", ")})"), callees = ISZ())
      case bm: GclBodyMethod =>
        val exp: SAST.Exp = bm.method.bodyOpt match {
          case Some(body) if body.stmts.size == 1 =>
            body.stmts(0) match {
              case r: SAST.Stmt.Return if r.expOpt.nonEmpty => r.expOpt.get
              case _ => return notRendered("its body is not a single expression", m.posOpt)
            }
          case _ => return notRendered("its body is not a single expression", m.posOpt)
        }

        var failed: B = F
        var why: String = ""
        val libFnNames: ISZ[String] = for (lm <- lib.annex.methods) yield lm.id

        // `base`, or `base` with underscores appended, whichever isn't in `taken`
        @pure def fresh(base: String, taken: ISZ[String]): String = {
          var n = base
          while (ops.ISZOps(taken).contains(n)) {
            n = s"${n}_"
          }
          return n
        }

        // whether the spec renders `e` as Verus `int` (arithmetic widens; SlangExpUtil's
        // yieldsVerusInt)
        @pure def widens(e: SAST.Exp): B = {
          e match {
            case b: SAST.Exp.Binary =>
              return b.op == SAST.Exp.BinaryOp.Add || b.op == SAST.Exp.BinaryOp.Sub ||
                b.op == SAST.Exp.BinaryOp.Mul || b.op == SAST.Exp.BinaryOp.Div || b.op == SAST.Exp.BinaryOp.Rem
            case u: SAST.Exp.Unary => return u.op != SAST.Exp.UnaryOp.Not
            case i: SAST.Exp.If => return widens(i.thenExp) || widens(i.elseExp)
            case _ => return F
          }
        }
        var whyPos: Option[Position] = None()
        var helpers: ISZ[ST] = ISZ()
        var callees: ISZ[String] = ISZ()
        var qCount: Z = 0
        // the exec name of each quantified variable in scope
        var qExec: Map[String, String] = Map.empty
        // the variables in scope, which a quantifier's helper takes as parameters
        var scope: ISZ[(String, String)] = params
        // the spec facts that hold here: the requires, and the dominating guards and ranges
        var facts: ISZ[ST] = requires

        @pure def fail(posOpt: Option[Position], w: String): EV = {
          if (!failed) {
            why = w
            whyPos = if (posOpt.nonEmpty) posOpt else exp.fullPosOpt
          }
          failed = T
          return EV(st"false", "bool", "", "")
        }

        // the spec text of `e` where it is used: in a helper's contract or loop invariant, where
        // every quantified variable in scope is an i128 parameter or loop variable
        @pure def spec(e: SAST.Exp): ST = {
          val e2: SAST.Exp =
            if (qExec.isEmpty) e
            else AsInt(qExec.keys).transform_langastExp(e).getOrElse(e)
          return SlangExpUtil.rewriteExp(
            rexp = e2, owner = lib.name, optComponent = None(), context = Context.library_function,
            inRequires = F, inEnsures = F, target = TargetLanguage.verus,
            tp = tp, aadlTypes = types, store = specStore, reporter = Reporter.create)
        }

        @pure def typedKind(e: SAST.Exp, text: ST): EV = {
          return kindOfTyped(e.typedOpt, types, tp)(text = text)
        }

        @pure def withFact(f: ST, e: SAST.Exp): EV = {
          val saved = facts
          facts = facts :+ f
          val r = render(e)
          facts = saved
          return r
        }

        @pure def render(e: SAST.Exp): EV = {
          if (failed) {
            return fail(None(), "")
          }
          GumboXRustUtil.evalIntLit(e) match {
            case Some(v) =>
              val k = kindOfTyped(e.typedOpt, types, tp)
              if (k.kind == "mach") {
                return k(text = if (v < 0) st"(${v}${k.rustType})" else st"${v}${k.rustType}")
              } else if (k.kind == "z") {
                if (v < GumboRustDataInvExec.i128Min || v > GumboRustDataInvExec.i128Max) {
                  return fail(e.posOpt, "an integer literal beyond the 128-bit range")
                }
                return k(text = if (v < 0) st"(${v}i128)" else st"${v}i128")
              }
              return fail(e.posOpt, s"the literal ${e.prettyST.render}")
            case _ =>
          }
          e match {
            case l: SAST.Exp.LitB => return EV(st"${if (l.value) "true" else "false"}", "bool", "", "")
            case id: SAST.Exp.Ident =>
              id.attr.resOpt match {
                case Some(_: SAST.ResolvedInfo.LocalVar) =>
                  qExec.get(id.id.value) match {
                    case Some(t) => return EV(st"$t", "z", "", "")
                    case _ =>
                  }
                  if (ops.ISZOps(paramNames).contains(id.id.value)) {
                    val k = typedKind(e, st"${id.id.value}")
                    if (k.kind == "unknown" || k.kind == "z") {
                      return fail(e.posOpt, k.what)
                    }
                    return k
                  }
                  return fail(e.posOpt, s"the variable ${id.id.value}")
                case _ => return fail(e.posOpt, s"the reference ${e.prettyST.render}")
              }
            case sel: SAST.Exp.Select =>
              sel.attr.resOpt match {
                case Some(ee: SAST.ResolvedInfo.EnumElement) =>
                  return EV(st"${(ee.owner, "::")}::${ee.name}", "enumLit", "", "")
                case Some(_: SAST.ResolvedInfo.Var) if sel.receiverOpt.nonEmpty =>
                  // a record field
                  val r = render(sel.receiverOpt.get)
                  if (r.kind != "other") {
                    return fail(e.posOpt, s"the selection ${e.prettyST.render}")
                  }
                  val k = typedKind(e, st"${r.text}.${sel.id.value}")
                  if (k.kind == "unknown" || k.kind == "z") {
                    return fail(e.posOpt, k.what)
                  }
                  return k
                case _ =>
              }
              if (sel.id.value == "size" && sel.receiverOpt.nonEmpty) {
                val r = render(sel.receiverOpt.get)
                if (r.kind == "other") {
                  return EV(st"(${r.text}.len() as i128)", "z", "", "")
                }
              }
              return fail(e.posOpt, s"the expression ${e.prettyST.render}")
            case u: SAST.Exp.Unary =>
              val x = render(u.exp)
              if (u.op == SAST.Exp.UnaryOp.Not && x.kind == "bool") {
                return x(text = st"(!${x.text})")
              } else if (u.op == SAST.Exp.UnaryOp.Minus && (x.kind == "z" || (x.kind == "mach" && ops.StringOps(x.rustType).startsWith("i")))) {
                return x(text = st"(-${x.text})")
              } else if (u.op == SAST.Exp.UnaryOp.Plus && (x.kind == "z" || x.kind == "mach")) {
                return x
              }
              return fail(e.posOpt, s"the operator ${u.opString} on ${if (x.kind == "mach") x.rustType else x.kind}")
            case i: SAST.Exp.If =>
              val c = render(i.cond)
              val cs = spec(i.cond)
              val t = withFact(cs, i.thenExp)
              val el = withFact(st"!($cs)", i.elseExp)
              if ((t.kind == "mach" || t.kind == "z") && widens(i.thenExp) != widens(i.elseExp)) {
                // the spec renders one branch as int and the other in the machine type, which
                // Verus rejects except where a cast is pushed into the branches (implementation review)
                return fail(e.posOpt, "an integer-valued conditional whose branches the spec renders at different types")
              }
              if (c.kind == "bool" && t.kind == el.kind && t.rustType == el.rustType &&
                (t.kind == "bool" || t.kind == "mach" || t.kind == "z")) {
                return t(text =
                  st"""(if ${c.text} {
                      |  ${t.text}
                      |} else {
                      |  ${el.text}
                      |})""")
              }
              return fail(e.posOpt, "a conditional expression of this type")
            case b: SAST.Exp.Binary => return binary(b)
            case inv: SAST.Exp.Invoke => return invoke(inv)
            case q: SAST.Exp.QuantRange => return quantRange(q)
            case _: SAST.Exp.QuantEach => return fail(e.posOpt, "a quantifier over the elements of a collection")
            case _: SAST.Exp.QuantType => return fail(e.posOpt, "a quantifier over a type")
            case _ => return fail(e.posOpt, s"the expression ${e.prettyST.render}")
          }
        }

        @pure def enumSide(x: EV): ST = {
          return x.text
        }

        @pure def binary(b: SAST.Exp.Binary): EV = {
          val op = b.op
          val pos = b.posOpt
          if (op == SAST.Exp.BinaryOp.And || op == SAST.Exp.BinaryOp.CondAnd ||
            op == SAST.Exp.BinaryOp.Or || op == SAST.Exp.BinaryOp.CondOr ||
            op == SAST.Exp.BinaryOp.Imply || op == SAST.Exp.BinaryOp.CondImply) {
            val l = render(b.left)
            if (l.kind != "bool") {
              return fail(pos, s"the operator $op on non-boolean operands")
            }
            val ls = spec(b.left)
            val isOr = op == SAST.Exp.BinaryOp.Or || op == SAST.Exp.BinaryOp.CondOr
            // the right operand is evaluated only where the left one allows it
            val r = withFact(if (isOr) st"!($ls)" else ls, b.right)
            if (r.kind != "bool") {
              return fail(pos, s"the operator $op on non-boolean operands")
            }
            val text: ST =
              if (op == SAST.Exp.BinaryOp.And || op == SAST.Exp.BinaryOp.CondAnd) st"(${l.text} && ${r.text})"
              else if (isOr) st"(${l.text} || ${r.text})"
              else st"(!${l.text} || ${r.text})"
            return l(text = text)
          }
          val l = render(b.left)
          val r = render(b.right)
          val sameNumeric: B = (l.kind == "mach" && r.kind == "mach" && l.rustType == r.rustType) ||
            (l.kind == "z" && r.kind == "z")
          if (op == SAST.Exp.BinaryOp.Eq || op == SAST.Exp.BinaryOp.Ne || op == SAST.Exp.BinaryOp.Lt ||
            op == SAST.Exp.BinaryOp.Le || op == SAST.Exp.BinaryOp.Gt || op == SAST.Exp.BinaryOp.Ge) {
            val boolRes = EV(st"", "bool", "", "")
            if (sameNumeric) {
              return boolRes(text = st"(${l.text} $op ${r.text})")
            }
            if (op == SAST.Exp.BinaryOp.Eq || op == SAST.Exp.BinaryOp.Ne) {
              if (l.kind == "bool" && r.kind == "bool") {
                return boolRes(text = st"(${l.text} $op ${r.text})")
              }
              val lEnum = l.kind == "enum" || l.kind == "enumLit"
              val rEnum = r.kind == "enum" || r.kind == "enumLit"
              if (lEnum && rEnum) {
                return boolRes(text = st"(${enumSide(l)} $op ${enumSide(r)})")
              }
              if (l.kind == "other" || r.kind == "other") {
                return fail(pos, "equality of records or arrays")
              }
            }
            return fail(pos, s"the comparison $op on these operands")
          }
          if (op == SAST.Exp.BinaryOp.Add || op == SAST.Exp.BinaryOp.Sub || op == SAST.Exp.BinaryOp.Mul) {
            if (!sameNumeric) {
              return fail(pos, s"the operator $op on these operands")
            }
            // in the machine type (or i128 for an unbounded integer), so Verus checks the
            // operation for overflow
            return l(text = st"(${l.text} $op ${r.text})")
          }
          if (op == SAST.Exp.BinaryOp.Div || op == SAST.Exp.BinaryOp.Rem) {
            if (!sameNumeric) {
              return fail(pos, s"the operator $op on these operands")
            }
            if (l.kind == "z" || ops.StringOps(l.rustType).startsWith("i")) {
              // Verus specs divide Euclidean, Rust and Slang truncate
              return fail(pos, s"signed ${if (op == SAST.Exp.BinaryOp.Div) "division" else "remainder"} (Verus specs round it differently from Rust and Slang for negative operands)")
            }
            return l(text = st"(${l.text} $op ${r.text})")
          }
          return fail(pos, s"the operator $op")
        }

        @pure def invoke(inv: SAST.Exp.Invoke): EV = {
          val pos = inv.posOpt
          if (GclResolver.getIndexingTypeFingerprints(store).get(inv.ident.id.value).nonEmpty && inv.args.size == 1) {
            // an array index, wrapped in its indexing type
            return render(inv.args(0))
          }
          if (SlangExpUtil.isUnitConversionOperation(inv) && inv.args.size == 1) {
            val a = render(inv.args(0))
            val to = kindOfTyped(inv.typedOpt, types, tp)
            if (a.kind == "mach" && to.kind == "mach") {
              return to(text = st"((${a.text}) as ${to.rustType})")
            }
            return fail(pos, s"the conversion ${inv.prettyST.render}")
          }
          inv.attr.resOpt match {
            case Some(mi: SAST.ResolvedInfo.Method) if mi.owner == ISZ[String]("org", "sireum") && mi.id == "IS" =>
              if (inv.ident.id.value == "IS" || inv.args.size != 1) {
                return fail(pos, s"the array construction ${inv.prettyST.render}")
              }
              val arr: EV =
                if (inv.ident.id.value == "apply") {
                  render(inv.receiverOpt.get)
                } else if (inv.receiverOpt.nonEmpty) {
                  val recv = render(inv.receiverOpt.get)
                  if (recv.kind == "other") recv(text = st"${recv.text}.${inv.ident.id.value}") else fail(pos, s"the selection ${inv.prettyST.render}")
                } else {
                  render(inv.ident)
                }
              if (arr.kind != "other") {
                return fail(pos, s"the index expression ${inv.prettyST.render}")
              }
              val idx = render(inv.args(0))
              if (idx.kind != "z" && idx.kind != "mach") {
                return fail(pos, s"the index expression ${inv.prettyST.render}")
              }
              val k = typedKind(inv, st"${arr.text}[(${idx.text}) as usize]")
              if (k.kind == "unknown" || k.kind == "z") {
                return fail(pos, k.what)
              }
              return k
            case Some(mi: SAST.ResolvedInfo.Method) if mi.owner.size == 2 && mi.owner(1) == GclResolver.GUMBO__Library =>
              var args: ISZ[ST] = ISZ()
              for (a <- inv.args) {
                val r = render(a)
                if (r.kind == "unknown" || r.kind == "z" || r.kind == "enumLit") {
                  return fail(a.posOpt, s"the argument ${a.prettyST.render}")
                }
                args = args :+ r.text
              }
              val calleeLib = mi.owner(0)
              callees = callees :+ key(calleeLib, mi.id)
              val prefix: String = if (calleeLib == libName) "" else s"::$calleeLib::"
              val k = typedKind(inv, st"$prefix${mi.id}(${(args, ", ")})")
              if (k.kind == "unknown" || k.kind == "z") {
                return fail(pos, k.what)
              }
              return k
            case _ => return fail(pos, s"the call ${inv.prettyST.render}")
          }
        }

        @pure def quantRange(q: SAST.Exp.QuantRange): EV = {
          val pos = q.posOpt
          if (q.fun.params.size != 1 || q.fun.params(0).idOpt.isEmpty) {
            return fail(pos, "a quantifier without a single named variable")
          }
          val bodyExp: SAST.Exp = q.fun.exp match {
            case se: SAST.Stmt.Expr => se.exp
            case _ => return fail(pos, "a quantifier whose body is not an expression")
          }
          val v = q.fun.params(0).idOpt.get.value
          // the helper's own names differ from every name in scope and the quantified variable
          // (implementation review); its name from the library's functions and the parameters
          val taken: ISZ[String] = (for (s <- scope) yield s._1) :+ v
          val loopVar = fresh(s"q__$v", taken)
          val loName = fresh("q__lo", taken :+ loopVar)
          val hiName = fresh("q__hi", taken :+ loopVar :+ loName)
          val rName = fresh("r", taken :+ loopVar :+ loName :+ hiName)
          val name = fresh(s"${fnName}__q$qCount", libFnNames ++ taken)
          qCount = qCount + 1

          // the call: every variable in scope, a quantified one under its exec name
          val callArgs: ISZ[String] = for (s <- scope) yield qExec.get(s._1).getOrElse(s._1)

          val (savedQExec, savedScope, savedFacts) = (qExec, scope, facts)
          // inside the helper, the enclosing quantified variables are parameters
          var inner: Map[String, String] = Map.empty
          for (e <- qExec.entries) {
            inner = inner + e._1 ~> e._1
          }
          qExec = inner
          val entryFacts = facts
          val lo = render(q.lo)
          val hi = render(q.hi)
          if (lo.kind != "z" || hi.kind != "z") {
            qExec = savedQExec
            return fail(pos, "a quantifier whose bounds are not integers")
          }
          val loS = spec(q.lo)
          val hiS = spec(q.hi)
          val cmp: String = if (q.hiExact) "<=" else "<"
          qExec = qExec + v ~> loopVar
          scope = scope :+ ((v, "i128"))
          facts = facts :+ st"$loS <= $v && $v $cmp $hiS"
          val body = render(bodyExp)
          qExec = savedQExec
          scope = savedScope
          facts = savedFacts
          if (body.kind != "bool") {
            return fail(pos, "a quantifier whose body is not a boolean expression")
          }

          val whole = spec(q)
          val sofar = SAST.Exp.Ident(
            id = SAST.Id(value = loopVar, attr = SAST.Attr(posOpt = None())),
            attr = SAST.ResolvedAttr(posOpt = None(), resOpt = None(), typedOpt = q.hi.typedOpt))
          val partial = spec(q(hi = sofar, hiExact = F))
          val req: Option[ST] =
            if (entryFacts.isEmpty) None()
            else Some(
              st"""
                  |  requires
                  |    ${(entryFacts, ",\n")},""")
          val factInvs: Option[ST] =
            if (entryFacts.isEmpty) None()
            else Some(st"${(entryFacts, ",\n")},")
          val start: ST = withReveals(st"let $loName: i128 = ${lo.text};")
          val sig: ST = st"fn $name(${(for (s <- scope) yield st"${s._1}: ${s._2}", ", ")}) -> ($rName: bool)$req"
          val bodyCheck: ST = if (q.isForall) st"!${body.text}" else body.text
          val found: String = if (q.isForall) "false" else "true"
          val notFound: String = if (q.isForall) "true" else "false"
          val partialInv: ST = if (q.isForall) partial else st"!($partial)"
          // the loop body sees only its invariants, so it reveals the wrappers again
          val check: ST = withReveals(
            st"""if $bodyCheck {
                |  return $found;
                |}""")
          val helper: ST =
            if (q.hiExact)
              // an inclusive range ends at its last value, without incrementing past it (which
              // overflows when that is i128::MAX; implementation review)
              st"""// ${if (q.isForall) "forall" else "exists"} in ${fnName}_spec, over its range
                  |$sig
                  |  ensures
                  |    $rName == ($whole),
                  |{
                  |  $start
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
                  |    $check
                  |    if $loopVar == $hiName {
                  |      return $notFound;
                  |    }
                  |    $loopVar = $loopVar + 1i128;
                  |  }
                  |}"""
            else
              st"""// ${if (q.isForall) "forall" else "exists"} in ${fnName}_spec, over its range
                  |$sig
                  |  ensures
                  |    $rName == ($whole),
                  |{
                  |  $start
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
                  |    $check
                  |    $loopVar = $loopVar + 1i128;
                  |  }
                  |  $notFound
                  |}"""
          helpers = helpers :+ helper
          return EV(st"$name(${(callArgs, ", ")})", "bool", "", "")
        }

        val bodyEv = render(exp)
        if (failed) {
          return notRendered(why, whyPos)
        }
        val rk = kindOfAadl(retType, tp)
        val sameKind: B = bodyEv.kind == rk.kind || (bodyEv.kind == "enumLit" && rk.kind == "enum")
        if (!sameKind || bodyEv.rustType != rk.rustType) {
          return notRendered("its body's type is not its result type", exp.fullPosOpt)
        }
        return Rendered(lib = libName, name = fnName, ok = T, why = "", posOpt = m.posOpt,
          item = fnItem(helpers, bodyEv.text), callees = callees)
    }
  }
}
