// #Sireum
package org.sireum.hamr.codegen.microkit.plugins.gumbo

import org.sireum._
import org.sireum.hamr.codegen.common.CommonUtil.Store
import org.sireum.hamr.codegen.common.containers.Resource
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
// generated nonlinear_arith bound.  What can't be rendered as a checker that is equal to the
// spec and safe is a positioned codegen error: signed division and remainder (Verus specs
// divide Euclidean, Rust and Slang truncate), a subexpression that may exceed i128, quantifiers,
// equality of records or arrays, integer-valued conditionals (whose spec rendering is ill-typed),
// calls, and anything else this translation doesn't know.
object GumboRustDataInvExec {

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
                     // for an enum: its type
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
    @pure def renderClause(root: AadlType, exp: SAST.Exp, label: String): (ST, ISZ[ST], B) = {
      var proofs: ISZ[ST] = ISZ()
      var failed: B = F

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
          case _ =>
        }
        pathOf(root, e) match {
          case Some(p) =>
            val text = st"value.${(p, ".")}"
            typeOfPath(root, p).get match {
              case bt: BaseType =>
                if (bt.name == "Base_Types::Boolean") {
                  return RV(text = text, kind = "bool", lo = 0, hi = 0, isLit = F, enumType = None())
                }
                GumboRustWitness.intRange(bt.name) match {
                  case Some((lo, hi)) => return intRV(st"($text as i128)", lo, hi, F, e.posOpt)
                  case _ => return fail(e.posOpt, s"a field of type ${bt.name}")
                }
              case et: EnumType =>
                return RV(text = text, kind = "enum", lo = 0, hi = 0, isLit = F, enumType = Some(et))
              case _ =>
                return RV(text = text, kind = "other", lo = 0, hi = 0, isLit = F, enumType = None())
            }
          case _ =>
        }
        e match {
          case sel: SAST.Exp.Select =>
            sel.attr.resOpt match {
              case Some(ee: SAST.ResolvedInfo.EnumElement) =>
                // rendered against the enum type of the other side of the comparison
                return RV(text = st"${ee.name}", kind = "enumLit", lo = 0, hi = 0, isLit = F, enumType = None())
              case _ =>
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
            val t = render(i.thenExp)
            val el = render(i.elseExp)
            if (c.kind == "bool" && t.kind == el.kind && t.kind == "int") {
              // the spec (data_inv, step 1) renders such a conditional with branches of different
              // types (int and a machine integer), which Verus rejects (implementation review)
              return fail(e.posOpt, "an integer-valued conditional expression")
            } else if (c.kind == "bool" && t.kind == el.kind && t.kind == "bool") {
              return t(text = st"(if ${c.text} { ${t.text} } else { ${el.text} })")
            }
            return fail(e.posOpt, "a conditional expression of this type")
          case b: SAST.Exp.Binary => return binary(b)
          case _: SAST.Exp.QuantRange => return fail(e.posOpt, "a quantifier")
          case _: SAST.Exp.QuantEach => return fail(e.posOpt, "a quantifier")
          case _: SAST.Exp.QuantType => return fail(e.posOpt, "a quantifier")
          case _: SAST.Exp.Invoke => return fail(e.posOpt, "a call")
          case _: SAST.Exp.InvokeNamed => return fail(e.posOpt, "a call")
          case _ => return fail(e.posOpt, s"the expression ${e.prettyST.render}")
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

      @pure def binary(b: SAST.Exp.Binary): RV = {
        val op = b.op
        val pos = b.posOpt
        if (op == SAST.Exp.BinaryOp.And || op == SAST.Exp.BinaryOp.CondAnd ||
          op == SAST.Exp.BinaryOp.Or || op == SAST.Exp.BinaryOp.CondOr ||
          op == SAST.Exp.BinaryOp.Imply || op == SAST.Exp.BinaryOp.CondImply) {
          val l = render(b.left)
          val r = render(b.right)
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
                val (body, proofs, ok) = renderClause(t, inv.exp, s"Data invariant ${inv.id} of ${t.name}")
                if (ok) {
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
              val loop =
                st"""let mut i: usize = 0;
                    |while i < $n
                    |  invariant
                    |    0 <= i <= $n,
                    |    forall|j: int| 0 <= j < i ==> ${GumboRustDataInv.crateName}::${ei.module}::${GumboRustDataInv.dInvName(simpleName(ei))}(#[trigger] value[j]),
                    |  decreases $n - i,
                    |{
                    |  if !crate::${ei.module}::${checkerName(simpleName(ei))}(value[i]) {
                    |    return false;
                    |  }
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
              for (f <- info.dInvFields) {
                val fi = infos.get(f._2).get
                cs = cs :+ st"crate::${fi.module}::${checkerName(simpleName(fi))}(value.${f._1})"
              }
              if (cs.isEmpty) st"true" else st"${(cs, " &&\n")}"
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
            |${(for (m <- moduleItems.keys) yield st"pub mod $m;", "\n")}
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
